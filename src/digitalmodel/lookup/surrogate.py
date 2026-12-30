"""A lookup table as a surrogate inside :mod:`digitalmodel.common.optimize` (#5871).

A :class:`Surrogate` wraps one output column of a :class:`~digitalmodel.lookup.table.Table`
as a function ``fun(x, ops)`` of the swept inputs, so it can stand in for an
expensive calculation in an objective or a constraint. Values come from
:func:`~digitalmodel.lookup.table.lookup` (multilinear interpolation). A point
outside the grid is clamped to the edge before lookup. The surrogate counts
those calls in :attr:`Surrogate.clamped` so a result that relied on them can
be refused. Where the table cannot be trusted inside the grid (a ``flags``
column differs over the enclosing cell, so the interpolation mixes two
regimes, a table check fails, or the interpolated value is non-finite), the
surrogate calls the direct function at the same clamped point and counts it in
:attr:`Surrogate.direct_calls`. Without a direct function it raises ``ValueError``.

The surrogate is used for search, not for the answer. :func:`solve_with_surrogate`
runs the search on the surrogate problem, evaluates the direct (true)
problem at that point, and by default polishes it with the true problem
started from there. The report keeps all three, so the gap between the
surrogate optimum and the confirmed optimum stays visible.
:meth:`Surrogate.check` gives the interpolation error against direct calls at
chosen points (the robustness check of the table itself).
"""

from __future__ import annotations

import math
from collections.abc import Callable, Mapping, Sequence
from dataclasses import dataclass
from itertools import pairwise
from numbers import Integral
from typing import Any

import numpy as np

from digitalmodel.common import validate
from digitalmodel.common.optimize import (
    FEAS_TOL,
    Evaluation,
    Problem,
    Result,
    _checked_result,
    evaluate,
    solve,
)
from digitalmodel.lookup.table import Table, lookup, sweep

__all__ = ["Surrogate", "SurrogateSolve", "solve_with_surrogate"]


def _check_coordinates(name, values):
    # Iterating encoded text or a mapping can yield plausible numeric inputs.
    if isinstance(values, (str, bytes, bytearray, memoryview, Mapping)):
        raise ValueError(f"{name} must be a sequence of numeric coordinates")


class Surrogate:
    """One output column of a lookup table as ``fun(x, ops)``.

    ``x`` lists the swept inputs in ``table.inputs`` order. ``ops`` is
    accepted for the :mod:`~digitalmodel.common.optimize` call convention and
    ignored: a table lookup is not algebraic, so a surrogate runs on the scipy
    backend only.

    ``direct(**point)`` is the calculation the table was swept from (a number
    or a dict holding ``output``). It is called instead of the table where a
    flag changes, a table check fails or the interpolated value is non-finite.
    :meth:`build` supplies it; without it such a point raises ``ValueError``.
    """

    def __init__(
        self,
        table: Table,
        output: str,
        direct: Callable[..., Any] | None = None,
    ) -> None:
        if output not in table.outputs:
            raise KeyError(f"table has no output {output!r}; outputs: {table.outputs}")
        for axis, nodes in table.axes.items():
            if (
                not nodes
                or not all(map(math.isfinite, nodes))
                or any(not 0 < hi - lo < math.inf for lo, hi in pairwise(nodes))
            ):
                raise ValueError(
                    f"grid axis {axis!r} needs finite nodes and positive finite steps"
                )
        if direct is not None and not callable(direct):
            raise TypeError("direct must be callable")
        for row in table:
            if row.get(output) is not None:
                validate.real(output, row[output])
        self.table = table
        self.output = output
        self.inputs = list(table.inputs)
        self.direct = direct
        self.calls = 0
        self.clamped = 0
        self.direct_calls = 0

    @classmethod
    def build(
        cls,
        fun: Callable[..., Any],
        grid: Mapping[str, Sequence[float]],
        output: str = "value",
        **sweep_kw: Any,
    ) -> "Surrogate":
        """Sweep ``fun(**fixed, **point)`` over ``grid`` and wrap ``output``.

        ``sweep_kw`` is passed to :func:`~digitalmodel.lookup.table.sweep`
        (``fixed``, ``refine_tol``, ``max_cells`` and the rest).
        """
        if not isinstance(grid, Mapping):
            raise ValueError("grid must map axis names to coordinates")
        for axis, nodes in grid.items():
            _check_coordinates(f"grid[{axis!r}]", nodes)
        if isinstance(sweep_kw.get("flags"), (str, bytes, bytearray, memoryview)):
            raise ValueError("flags must be a sequence of column names")
        if not isinstance(sweep_kw.get("refine", True), (bool, np.bool_)):
            raise ValueError("refine must be boolean")
        for name, minimum in (("max_cells", 1), ("max_passes", 0)):
            count = sweep_kw.get(name, minimum)
            if isinstance(count, bool) or not isinstance(count, Integral) or count < minimum:
                raise ValueError(f"{name} must be an integer >= {minimum}")
        if "min_step" in sweep_kw:
            sweep_kw["min_step"] = validate.non_negative("min_step", sweep_kw["min_step"])
        if sweep_kw.get("refine_tol") is not None:
            if not isinstance(sweep_kw["refine_tol"], Mapping):
                raise ValueError("refine_tol must map output names to tolerances")
            sweep_kw["refine_tol"] = {
                col: validate.non_negative(f"refine_tol[{col!r}]", tol)
                for col, tol in sweep_kw["refine_tol"].items()
            }
        grid = {
            axis: [validate.finite(f"grid[{axis!r}]", v) for v in nodes]
            for axis, nodes in grid.items()
        }
        fixed = dict(sweep_kw.get("fixed") or {})
        return cls(sweep(fun, grid, **sweep_kw), output, lambda **p: fun(**fixed, **p))

    @property
    def bounds(self) -> list[tuple[float, float]]:
        """Grid range of each input, for :class:`~digitalmodel.common.optimize.Problem` bounds."""
        return [(self.table.axes[a][0], self.table.axes[a][-1]) for a in self.inputs]

    def point(self, x: Sequence[float]) -> dict[str, float]:
        _check_coordinates("x", x)
        if len(x) != len(self.inputs):
            raise ValueError(
                f"x has {len(x)} values, the table has inputs {self.inputs}"
            )
        return {a: validate.finite(a, v) for a, v in zip(self.inputs, x)}

    def _value(self, direct: Any) -> float:
        return validate.finite(
            self.output, direct[self.output] if isinstance(direct, Mapping) else direct
        )

    def __call__(self, x: Sequence[float], ops: Any = None) -> float:
        p = self.point(x)
        # lookup runs the table's safety checks only for in-grid points.
        edge = self._clamp(p)
        res = lookup(self.table, edge, [self.output])
        self.calls += 1
        if edge != p:
            self.clamped += 1
        value = float(res.values[self.output])
        if res.flag_boundary:
            why = f"flags {res.flag_boundary} change over the cell"
        elif res.checks_failed:
            why = "; ".join(res.checks_failed)
        elif not math.isfinite(value):
            why = "the interpolated value is NaN or infinite"
        else:
            return value
        if self.direct is None:
            raise ValueError(
                f"surrogate {self.output!r} at {p}: {why}; the table cannot be "
                "used there without a direct call (give Surrogate a direct function)"
            )
        self.direct_calls += 1
        # The direct call uses the same clamped point as the table, so a
        # point outside the grid never gets a value from beyond the edge.
        return self._value(self.direct(**edge))

    def _clamp(self, p: Mapping[str, float]) -> dict[str, float]:
        return {
            a: min(max(v, self.table.axes[a][0]), self.table.axes[a][-1])
            for a, v in p.items()
        }

    def check(
        self,
        truth: Callable[..., Any],
        points: Sequence[Sequence[float]],
        fixed: Mapping[str, Any] | None = None,
    ) -> dict[str, Any]:
        """Interpolation error against direct calls ``truth(**fixed, **point)``.

        ``truth`` returns a number or a dict holding ``output``. Returns the
        largest absolute error, where it occurs, the RMS error and the number
        of points. ``max_abs_error`` and ``rms_error`` are NaN when no points
        are given. A point outside the grid raises ``ValueError``, because
        clamped values are not interpolation; so does a NaN or infinite
        direct or interpolated value, because no error can be measured there
        and skipping it would understate the error.
        """
        fixed = dict(fixed or {})
        worst, at, sq = 0.0, None, 0.0
        for x in points:
            p = self.point(x)
            res = lookup(self.table, p, [self.output])
            if res.outside_grid:
                raise ValueError(
                    f"check point {p} is outside the grid on {res.outside_grid}"
                )
            value = self._value(truth(**fixed, **p))
            interp = float(res.values[self.output])
            if not math.isfinite(interp):
                raise ValueError(
                    f"check point {p}: direct value {value!r} and interpolated "
                    f"value {interp!r} must both be finite"
                )
            err = abs(interp - value)
            if not math.isfinite(err):
                raise ValueError(f"check point {p}: absolute error exceeds float range")
            # Scaled sum of squares (LAPACK DLASSQ), using the peak as scale.
            if err > worst:
                sq *= (worst / err) ** 2
                worst = err
                at = p
            elif at is None:
                at = p
            if worst:
                sq += (err / worst) ** 2
        n = len(points)
        return {
            "output": self.output,
            "max_abs_error": worst if n else math.nan,
            "at": at,
            "rms_error": worst * math.sqrt(sq / n) if n else math.nan,
            "points": n,
        }


@dataclass(frozen=True)
class SurrogateSolve:
    """Surrogate search, its confirmation on the true problem, and the polished answer.

    ``surrogate`` is the search on the surrogate problem, with the
    surrogate's own objective and constraint values. ``confirmed`` evaluates
    the true problem at ``surrogate.x``: its ``max_violation`` is how far the
    surrogate optimum misses the true constraints. ``direct`` is the same
    point as a :class:`Result` whose objective, constraints and feasibility
    come from the true problem. ``polished`` is ``None`` when ``polish=False``.
    ``clamped`` counts surrogate calls outside the grid during the search.
    """

    surrogate: Result
    confirmed: Evaluation
    polished: Result | None
    clamped: int
    direct: Result

    @property
    def answer(self) -> Result:
        """The polished result, else the surrogate point checked on the true problem.

        The answer never carries the surrogate's own values: without polishing
        it is :attr:`direct`, so ``answer.success`` fails when the true
        constraints are missed at the surrogate optimum.
        """
        return self.polished if self.polished is not None else self.direct


def solve_with_surrogate(
    surrogate_problem: Problem,
    true_problem: Problem,
    surrogates: Sequence[Surrogate] = (),
    *,
    polish: bool = True,
    **solve_kw: Any,
) -> SurrogateSolve:
    """Search on ``surrogate_problem``, confirm and polish on ``true_problem``.

    Both problems must have the same variables in the same order. When both
    supply names, the names must match. ``surrogates`` are the
    :class:`Surrogate` objects used inside ``surrogate_problem``; their
    out-of-grid calls during the search are reported. ``solve_kw`` goes to
    :func:`~digitalmodel.common.optimize.solve` for both runs.
    """
    if not isinstance(polish, (bool, np.bool_)):
        raise TypeError("polish must be boolean")
    if surrogate_problem.n != true_problem.n or (
        surrogate_problem.names is not None
        and true_problem.names is not None
        and surrogate_problem.names != true_problem.names
    ):
        raise ValueError("surrogate and true problems must have the same variables")
    before = sum(s.clamped for s in surrogates)
    first = solve(surrogate_problem, **solve_kw)
    clamped = sum(s.clamped for s in surrogates) - before
    # One evaluation of the true problem decides both reports, so a noisy or
    # stateful calculation cannot pass one and fail the other.
    confirmed = evaluate(true_problem, first.x)
    direct = _checked_result(
        true_problem,
        first.x,
        converged=first.converged,
        backend=first.backend,
        message=first.message
        + "; values from the true problem at the surrogate optimum",
        feas_tol=solve_kw.get("feas_tol", FEAS_TOL),
        seconds=first.seconds,
        evaluation=confirmed,
    )
    polished = None
    if polish:
        restart = Problem(
            objective=true_problem.objective,
            x0=first.x,
            bounds=true_problem.bounds,
            constraints=true_problem.constraints,
            names=true_problem.names,
        )
        polished = solve(restart, **solve_kw)
    return SurrogateSolve(first, confirmed, polished, clamped, direct)
