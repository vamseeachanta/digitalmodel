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
from collections.abc import Callable, Sequence
from dataclasses import dataclass, field
from typing import Any

import numpy as np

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


@dataclass(frozen=True)
class Constraint:
    """``fun(x, ops) >= 0`` for ``kind="ineq"``; ``fun(x, ops) == 0`` for ``kind="eq"``."""

    fun: Callable[[Sequence[Any], Any], Any]
    kind: str = "ineq"
    name: str = ""

    def __post_init__(self) -> None:
        if self.kind not in ("ineq", "eq"):
            raise ValueError(f"kind must be 'ineq' or 'eq', got {self.kind!r}")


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
        x0 = np.asarray(self.x0, dtype=float).ravel()
        if x0.size == 0 or not np.all(np.isfinite(x0)):
            raise ValueError("x0 must be a non-empty sequence of finite values")
        if self.bounds is not None:
            if len(self.bounds) != x0.size:
                raise ValueError("bounds must give one (lo, hi) pair per variable")
            for i, (lo, hi) in enumerate(self.bounds):
                if lo is not None and hi is not None and float(lo) > float(hi):
                    raise ValueError(f"bounds[{i}] has lo > hi: ({lo}, {hi})")
        if self.names is not None and len(self.names) != x0.size:
            raise ValueError("names must give one label per variable")

    @property
    def n(self) -> int:
        return int(np.asarray(self.x0, dtype=float).size)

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


def evaluate(problem: Problem, x: Sequence[float]) -> Evaluation:
    """Evaluate ``problem`` at ``x`` with numpy and measure the violation."""
    xv = np.asarray(x, dtype=float).ravel()
    if xv.size != problem.n:
        raise ValueError(
            f"x has {xv.size} values, the problem has {problem.n} variables"
        )
    f = float(problem.objective(xv, np))
    values: dict[str, float] = {}
    worst = 0.0
    for label, c in zip(_constraint_labels(problem), problem.constraints):
        v = float(c.fun(xv, np))
        values[label] = v
        miss = max(0.0, -v) if c.kind == "ineq" else abs(v)
        worst = max(worst, miss if math.isfinite(v) else math.inf)
    lo, hi = problem.bound_arrays()
    outside = np.maximum(lo - xv, 0.0) + np.maximum(xv - hi, 0.0)
    worst = max(worst, float(outside.max(initial=0.0)))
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
        {"type": c.kind, "fun": (lambda x, _c=c: float(_c.fun(x, np)))}
        for c in problem.constraints
    ]
    method = "SLSQP" if cons else "L-BFGS-B"
    res = minimize(
        lambda x: float(problem.objective(x, np)),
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
    m = GEKKO(remote=False)
    try:
        xs = []
        for i in range(problem.n):
            kw: dict[str, float] = {"value": float(np.clip(x0[i], lo[i], hi[i]))}
            if math.isfinite(lo[i]):
                kw["lb"] = float(lo[i])
            if math.isfinite(hi[i]):
                kw["ub"] = float(hi[i])
            xs.append(m.Var(**kw))
        for c in problem.constraints:
            expr = c.fun(xs, m)
            m.Equation(expr >= 0 if c.kind == "ineq" else expr == 0)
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
    feas_tol: float = 1e-6,
    maxiter: int = 500,
) -> Result:
    """Minimise ``problem`` with ``backend`` and check the answer in numpy.

    ``feas_tol`` is the absolute limit on :attr:`Evaluation.max_violation`,
    in the units of each constraint; scale constraints to order one when
    their units differ widely.
    """
    if backend not in BACKENDS:
        raise ValueError(f"backend must be one of {BACKENDS}, got {backend!r}")
    if not feas_tol > 0.0:
        raise ValueError(f"feas_tol must be positive, got {feas_tol}")
    start = time.perf_counter()
    run = _scipy if backend == "scipy" else _gekko
    x, converged, message = run(problem, tol, maxiter)
    if not np.all(np.isfinite(x)):
        converged = False
        message += " (non-finite answer)"
    ev = evaluate(problem, x)
    if not np.all(np.isfinite(x)):
        ev = Evaluation(ev.objective, ev.constraints, math.inf)
    return Result(
        x=[float(v) for v in x],
        objective=ev.objective,
        converged=converged,
        feasible=ev.max_violation <= feas_tol,
        max_violation=ev.max_violation,
        constraints=ev.constraints,
        backend=backend,
        message=message,
        seconds=time.perf_counter() - start,
        names=_labels(problem),
    )
