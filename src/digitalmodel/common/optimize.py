"""One small interface for design trade-offs: scipy by default, GEKKO optional (#5871).

A :class:`Problem` holds an objective, a start point, variable bounds and
constraints. :func:`solve` passes it to a backend and then checks the answer
itself: the objective and every constraint are evaluated again in numpy at the
returned point, so ``feasible`` and ``max_violation`` do not depend on what the
backend reports.

    minimise   f(x)
    subject to g_j(x) >= 0  (kind "ineq"),   h_k(x) = 0  (kind "eq"),
               lo_i <= x_i <= hi_i

Every function is called as ``fun(x, ops)``. ``x`` is the sequence of design
variables and ``ops`` supplies the elementary functions (``exp``, ``log``,
``sqrt``, ``sin``, ``cos``, ``tanh``): the ``numpy`` module for scipy and for
the check, the GEKKO model for GEKKO. A function written with ``+ - * / **``
and ``ops`` runs on both backends. A function that calls other Python code
(validators, branches, table lookups) runs on scipy only; GEKKO needs
algebraic expressions it can differentiate.

Backends:

- ``"scipy"`` (default): ``scipy.optimize.minimize`` with SLSQP when there
  are constraints, L-BFGS-B otherwise (bounded or not).
- ``"gekko"``: GEKKO with ``remote=False`` and IPOPT. GEKKO is an optional
  install (``pip install gekko``) and is not a project dependency; selecting
  it without the package raises ``ImportError`` naming the install.
"""

from __future__ import annotations

import math
import time
from collections import Counter
from collections.abc import Callable, Mapping, Sequence, Set
from dataclasses import dataclass, field
from numbers import Integral
from typing import Any

import numpy as np

from digitalmodel.common import validate

__all__ = [
    "BACKENDS",
    "Constraint",
    "Evaluation",
    "Problem",
    "Result",
    "evaluate",
    "solve",
]

BACKENDS = ("scipy", "gekko")
FEAS_TOL = 1e-6


@dataclass(frozen=True)
class Constraint:
    """``fun(x, ops) >= 0`` for ``kind="ineq"``; ``fun(x, ops) == 0`` for ``kind="eq"``."""

    fun: Callable[[Sequence[Any], Any], Any]
    kind: str = "ineq"
    name: str = ""

    def __post_init__(self) -> None:
        if not callable(self.fun):
            raise TypeError("constraint fun must be callable")
        if not isinstance(self.name, str):
            raise TypeError("constraint name must be a string")
        if self.kind not in ("ineq", "eq"):
            raise ValueError(f"kind must be 'ineq' or 'eq', got {self.kind!r}")


def _ordered(name: str, values: Sequence[Any]) -> Sequence[Any]:
    # Iteration can turn encoded text into byte codes or a mapping into keys.
    if isinstance(values, memoryview) and values.itemsize == 1:
        source = values.obj
    else:
        source = values
    if isinstance(source, (str, bytes, bytearray, Mapping, Set)):
        raise TypeError(f"{name} must be an ordered sequence of values")
    return values


@dataclass(frozen=True)
class Problem:
    """Objective, start point, bounds and constraints of a design problem.

    ``bounds`` is one ``(lo, hi)`` pair per variable; ``None`` leaves that
    side open. ``names`` labels the variables in :class:`Result`.
    """

    objective: Callable[[Sequence[Any], Any], Any]
    x0: Sequence[float]
    bounds: Sequence[tuple[float | None, float | None]] | None = None
    constraints: Sequence[Constraint] = ()
    names: Sequence[str] | None = None

    def __post_init__(self) -> None:
        # Validate, then keep immutable copies: the frozen dataclass would
        # otherwise hold references to the caller's lists, and a later change
        # to them would bypass these checks.
        if not callable(self.objective):
            raise TypeError("objective must be callable")
        x0 = tuple(validate.finite("x0", v) for v in _ordered("x0", self.x0))
        if not x0:
            raise ValueError("x0 must be a non-empty sequence of finite values")
        bounds = None
        if self.bounds is not None:
            pairs = [
                tuple(_ordered("bounds", b)) for b in _ordered("bounds", self.bounds)
            ]
            if len(pairs) != len(x0):
                raise ValueError("bounds must give one (lo, hi) pair per variable")
            bounds = []
            for i, pair in enumerate(pairs):
                if len(pair) != 2:
                    raise ValueError(f"bounds[{i}] must be a (lo, hi) pair: {pair}")
                lo, hi = (
                    None if s is None else validate.real(f"bounds[{i}]", s)
                    for s in pair
                )
                for side in (lo, hi):
                    if side is not None and math.isnan(side):
                        raise ValueError(f"bounds[{i}] has a NaN side: {pair}")
                if lo == math.inf or hi == -math.inf:
                    raise ValueError(f"bounds[{i}] admits no finite point")
                if lo is not None and hi is not None and lo > hi:
                    raise ValueError(f"bounds[{i}] has lo > hi: {pair}")
                bounds.append((lo, hi))
            bounds = tuple(bounds)
        constraints = tuple(_ordered("constraints", self.constraints))
        for c in constraints:
            if not isinstance(c, Constraint):
                raise TypeError(f"constraints must be Constraint objects, got {c!r}")
        names = None
        if self.names is not None:
            names = tuple(self.names)
            if any(not isinstance(a, str) or not a.strip() for a in names):
                raise ValueError("names must be nonempty strings")
            if len(names) != len(x0):
                raise ValueError("names must give one label per variable")
        object.__setattr__(self, "x0", x0)
        object.__setattr__(self, "bounds", bounds)
        object.__setattr__(self, "constraints", constraints)
        object.__setattr__(self, "names", names)
        _require_unique("variable names", _labels(self))
        _require_unique("constraint names", _constraint_labels(self))

    @property
    def n(self) -> int:
        return len(self.x0)

    def bound_arrays(self) -> tuple[np.ndarray, np.ndarray]:
        """Lower and upper bounds with ``-inf`` / ``+inf`` for open sides."""
        lo = np.full(self.n, -np.inf)
        hi = np.full(self.n, np.inf)
        for i, (a, b) in enumerate(self.bounds or ()):
            if a is not None:
                lo[i] = float(a)
            if b is not None:
                hi[i] = float(b)
        return lo, hi


@dataclass(frozen=True)
class Evaluation:
    """Objective and constraint values at a point, evaluated in numpy.

    ``max_violation`` is the largest of: the shortfall of any inequality below
    zero, the magnitude of any equality, and the distance outside any bound.
    """

    objective: float
    constraints: dict[str, float]
    max_violation: float


@dataclass(frozen=True)
class Result:
    """Answer of :func:`solve`.

    ``converged`` is the backend's own report. ``feasible`` is the independent
    check ``max_violation <= feas_tol``. ``success`` needs both.
    """

    x: list[float]
    objective: float
    converged: bool
    feasible: bool
    max_violation: float
    constraints: dict[str, float]
    backend: str
    message: str
    seconds: float
    names: list[str] = field(default_factory=list)

    @property
    def success(self) -> bool:
        return self.converged and self.feasible

    def as_dict(self) -> dict[str, float]:
        """Design variables by name (``x0``, ``x1``, ... when unnamed)."""
        return dict(zip(self.names, self.x))


def _labels(problem: Problem) -> list[str]:
    return (
        list(problem.names)
        if problem.names is not None
        else [f"x{i}" for i in range(problem.n)]
    )


def _constraint_labels(problem: Problem) -> list[str]:
    return [c.name or f"c{j}" for j, c in enumerate(problem.constraints)]


def _require_unique(what: str, labels: Sequence[str]) -> None:
    """Refuse repeated labels: results are keyed by label and would overwrite."""
    dup = sorted(a for a, k in Counter(labels).items() if k > 1)
    if dup:
        raise ValueError(
            f"{what} must be unique (default labels included); repeated: {dup}"
        )


def _require_feas_tol(feas_tol: float) -> float:
    return validate.positive("feas_tol", feas_tol)


def evaluate(problem: Problem, x: Sequence[float]) -> Evaluation:
    """Evaluate ``problem`` at ``x`` with numpy and measure the violation.

    A NaN or infinite coordinate fails closed: the functions are not called,
    the objective and constraints are NaN and ``max_violation`` is infinite.
    """
    # Keep all checks at the same point, even if a callback tries to clip x.
    xv = np.array([validate.real("x", v) for v in _ordered("x", x)], dtype=float)
    xv.flags.writeable = False
    if xv.size != problem.n:
        raise ValueError(
            f"x has {xv.size} values, the problem has {problem.n} variables"
        )
    if not np.all(np.isfinite(xv)):
        nan = {label: math.nan for label in _constraint_labels(problem)}
        return Evaluation(math.nan, nan, math.inf)
    f = validate.real("objective", problem.objective(xv, np))
    values: dict[str, float] = {}
    worst = 0.0
    for label, c in zip(_constraint_labels(problem), problem.constraints):
        v = validate.real(f"constraint {label}", c.fun(xv, np))
        values[label] = v
        miss = max(0.0, -v) if c.kind == "ineq" else abs(v)
        worst = max(worst, miss if math.isfinite(v) else math.inf)
    lo, hi = problem.bound_arrays()
    outside = np.maximum(lo - xv, 0.0) + np.maximum(xv - hi, 0.0)
    out = float(outside.max(initial=0.0))
    worst = max(worst, out if math.isfinite(out) else math.inf)
    if not math.isfinite(f):
        worst = math.inf
    return Evaluation(f, values, worst)


def _scipy(problem: Problem, tol: float, maxiter: int) -> tuple[np.ndarray, bool, str]:
    from scipy.optimize import minimize

    x0 = np.asarray(problem.x0, dtype=float).ravel()
    lo, hi = problem.bound_arrays()
    has_bounds = problem.bounds is not None
    bounds = (
        [
            (None if not math.isfinite(a) else a, None if not math.isfinite(b) else b)
            for a, b in zip(lo, hi)
        ]
        if has_bounds
        else None
    )
    if has_bounds:
        x0 = np.clip(x0, lo, hi)
    cons = [
        {
            "type": c.kind,
            "fun": (lambda x, _c=c: validate.real("constraint", _c.fun(x, np))),
        }
        for c in problem.constraints
    ]
    if cons and maxiter > np.iinfo(np.intc).max:
        raise ValueError("maxiter exceeds the SLSQP integer limit")
    method = "SLSQP" if cons else "L-BFGS-B"
    res = minimize(
        lambda x: validate.real("objective", problem.objective(x, np)),
        x0,
        method=method,
        bounds=bounds,
        constraints=cons,
        tol=tol,
        options={"maxiter": maxiter},
    )
    return np.asarray(res.x, dtype=float), bool(res.success), f"{method}: {res.message}"


def _gekko(problem: Problem, tol: float, maxiter: int) -> tuple[np.ndarray, bool, str]:
    try:
        from gekko import GEKKO
    except ImportError as exc:  # optional backend
        raise ImportError(
            "backend='gekko' needs the optional GEKKO package: pip install gekko"
        ) from exc

    x0 = np.asarray(problem.x0, dtype=float).ravel()
    lo, hi = problem.bound_arrays()
    x0 = np.clip(x0, lo, hi)
    m = GEKKO(remote=False)
    try:
        xs = []
        for i in range(problem.n):
            kw: dict[str, float] = {"value": float(x0[i])}
            if math.isfinite(lo[i]):
                kw["lb"] = float(lo[i])
            if math.isfinite(hi[i]):
                kw["ub"] = float(hi[i])
            xs.append(m.Var(**kw))
        for c in problem.constraints:
            expr = c.fun(xs, m)
            relation = expr >= 0 if c.kind == "ineq" else expr == 0
            # A constant comparison produces a Boolean, not a model equation.
            if isinstance(relation, (bool, np.bool_)):
                if not relation:
                    return x0, False, "GEKKO: infeasible constant constraint"
                continue
            m.Equation(relation)
        m.Minimize(problem.objective(xs, m))
        m.options.SOLVER = 3  # IPOPT
        m.options.OTOL = tol
        m.options.RTOL = tol
        m.options.MAX_ITER = maxiter
        m.solve(disp=False)
        x = np.array([v.value[0] for v in xs], dtype=float)
        ok = int(getattr(m.options, "APPSTATUS", 1)) == 1
        return x, ok, "IPOPT via GEKKO"
    except Exception as exc:  # GEKKO raises on solver failure  # noqa: BLE001
        return x0, False, f"GEKKO failed: {exc}"
    finally:
        m.cleanup()


def solve(
    problem: Problem,
    backend: str = "scipy",
    *,
    tol: float = 1e-10,
    feas_tol: float = FEAS_TOL,
    maxiter: int = 500,
) -> Result:
    """Minimise ``problem`` with ``backend`` and check the answer in numpy.

    ``tol`` must be finite and positive and ``maxiter`` a positive integer.
    For SLSQP, ``maxiter`` must fit in a signed C int.
    ``feas_tol`` is the absolute limit on :attr:`Evaluation.max_violation`
    (finite and positive), in the units of each constraint; scale constraints to order one when
    their units differ widely.
    """
    if backend not in BACKENDS:
        raise ValueError(f"backend must be one of {BACKENDS}, got {backend!r}")
    feas_tol = _require_feas_tol(feas_tol)
    tol = validate.positive("tol", tol)
    if (
        isinstance(maxiter, (bool, np.timedelta64))
        or not isinstance(maxiter, Integral)
        or maxiter <= 0
    ):
        raise ValueError("maxiter must be a positive integer")
    start = time.perf_counter()
    run = _scipy if backend == "scipy" else _gekko
    x, converged, message = run(problem, tol, int(maxiter))
    return _checked_result(
        problem,
        x,
        converged=converged,
        backend=backend,
        message=message,
        feas_tol=feas_tol,
        seconds=time.perf_counter() - start,
    )


def _checked_result(
    problem: Problem,
    x: Sequence[float],
    *,
    converged: bool,
    backend: str,
    message: str,
    feas_tol: float = FEAS_TOL,
    seconds: float = 0.0,
    evaluation: Evaluation | None = None,
) -> Result:
    """A :class:`Result` whose values and feasibility come from :func:`evaluate`.

    ``evaluation`` reuses an evaluation of ``problem`` at ``x`` already made,
    so that one call of the true functions decides every report at that point.
    """
    feas_tol = _require_feas_tol(feas_tol)
    xv = [validate.real("x", v) for v in x]
    if not np.all(np.isfinite(xv)):
        converged = False
        message += " (non-finite answer)"
    ev = evaluate(problem, xv) if evaluation is None else evaluation
    return Result(
        x=xv,
        objective=ev.objective,
        converged=bool(converged),
        feasible=ev.max_violation <= feas_tol,
        max_violation=ev.max_violation,
        constraints=ev.constraints,
        backend=backend,
        message=message,
        seconds=seconds,
        names=_labels(problem),
    )
