"""A lookup table as a surrogate inside :mod:`digitalmodel.common.optimize` (#5871).

A :class:`Surrogate` wraps one output column of a :class:`~digitalmodel.lookup.table.Table`
as a function ``fun(x, ops)`` of the swept inputs, so it can stand in for an
expensive calculation in an objective or a constraint. Values come from
:func:`~digitalmodel.lookup.table.lookup` (multilinear interpolation). A point
outside the grid is clamped to the edge by ``lookup``; the surrogate counts
those calls in :attr:`Surrogate.clamped` so a result that relied on them can
be refused.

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
from typing import Any

from digitalmodel.common.optimize import Evaluation, Problem, Result, evaluate, solve
from digitalmodel.lookup.table import Table, lookup, sweep

__all__ = ["Surrogate", "SurrogateSolve", "solve_with_surrogate"]


class Surrogate:
    """One output column of a lookup table as ``fun(x, ops)``.

    ``x`` lists the swept inputs in ``table.inputs`` order. ``ops`` is
    accepted for the :mod:`~digitalmodel.common.optimize` call convention and
    ignored: a table lookup is not algebraic, so a surrogate runs on the scipy
    backend only.
    """

    def __init__(self, table: Table, output: str) -> None:
        if output not in table.outputs:
            raise KeyError(f"table has no output {output!r}; outputs: {table.outputs}")
        self.table = table
        self.output = output
        self.inputs = list(table.inputs)
        self.calls = 0
        self.clamped = 0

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
        return cls(sweep(fun, grid, **sweep_kw), output)

    @property
    def bounds(self) -> list[tuple[float, float]]:
        """Grid range of each input, for :class:`~digitalmodel.common.optimize.Problem` bounds."""
        return [(self.table.axes[a][0], self.table.axes[a][-1]) for a in self.inputs]

    def point(self, x: Sequence[float]) -> dict[str, float]:
        if len(x) != len(self.inputs):
            raise ValueError(
                f"x has {len(x)} values, the table has inputs {self.inputs}"
            )
        return {a: float(v) for a, v in zip(self.inputs, x)}

    def __call__(self, x: Sequence[float], ops: Any = None) -> float:
        res = lookup(self.table, self.point(x), [self.output])
        self.calls += 1
        if res.outside_grid:
            self.clamped += 1
        return float(res.values[self.output])

    def check(
        self,
        truth: Callable[..., Any],
        points: Sequence[Sequence[float]],
        fixed: Mapping[str, Any] | None = None,
    ) -> dict[str, Any]:
        """Interpolation error against direct calls ``truth(**fixed, **point)``.

        ``truth`` returns a number or a dict holding ``output``. Returns the
        largest absolute error, where it occurs, the RMS error and the number
        of points; a point outside the grid raises ``ValueError``, because
        clamped values are not interpolation.
        """
        fixed = dict(fixed or {})
        worst, at, sq = -1.0, None, 0.0
        for x in points:
            p = self.point(x)
            res = lookup(self.table, p, [self.output])
            if res.outside_grid:
                raise ValueError(
                    f"check point {p} is outside the grid on {res.outside_grid}"
                )
            direct = truth(**fixed, **p)
            value = float(
                direct[self.output] if isinstance(direct, Mapping) else direct
            )
            err = abs(float(res.values[self.output]) - value)
            sq += err * err
            if err > worst:
                worst, at = err, p
        n = len(points)
        return {
            "output": self.output,
            "max_abs_error": worst if n else math.nan,
            "at": at,
            "rms_error": math.sqrt(sq / n) if n else math.nan,
            "points": n,
        }


@dataclass(frozen=True)
class SurrogateSolve:
    """Surrogate search, its confirmation on the true problem, and the polished answer.

    ``confirmed`` evaluates the true problem at ``surrogate.x``: its
    ``max_violation`` is how far the surrogate optimum misses the true
    constraints. ``polished`` is ``None`` when ``polish=False``.
    ``clamped`` counts surrogate calls outside the grid during the search.
    """

    surrogate: Result
    confirmed: Evaluation
    polished: Result | None
    clamped: int

    @property
    def answer(self) -> Result:
        """The polished result when there is one, else the surrogate result."""
        return self.polished if self.polished is not None else self.surrogate


def solve_with_surrogate(
    surrogate_problem: Problem,
    true_problem: Problem,
    surrogates: Sequence[Surrogate] = (),
    *,
    polish: bool = True,
    **solve_kw: Any,
) -> SurrogateSolve:
    """Search on ``surrogate_problem``, confirm and polish on ``true_problem``.

    Both problems must have the same variables. ``surrogates`` are the
    :class:`Surrogate` objects used inside ``surrogate_problem``; their
    out-of-grid calls during the search are reported. ``solve_kw`` goes to
    :func:`~digitalmodel.common.optimize.solve` for both runs.
    """
    if surrogate_problem.n != true_problem.n:
        raise ValueError("surrogate and true problems must have the same variables")
    before = sum(s.clamped for s in surrogates)
    first = solve(surrogate_problem, **solve_kw)
    clamped = sum(s.clamped for s in surrogates) - before
    confirmed = evaluate(true_problem, first.x)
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
    return SurrogateSolve(first, confirmed, polished, clamped)
