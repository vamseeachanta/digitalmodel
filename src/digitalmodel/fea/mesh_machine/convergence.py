"""Screen ordered scalar mesh results under the proposed policy in PR #5585.

The caller supplies comparable results at fixed physical locations, coarse to
fine. This adapter neither runs a solver nor establishes code compliance.
A three-mesh fit alone cannot confirm the asymptotic range independently.
"""

from collections.abc import Mapping, Sequence
from dataclasses import dataclass
from itertools import pairwise
from math import isfinite
from typing import Literal

import numpy as np

from digitalmodel.verification import GridConvergence, grid_convergence


@dataclass(frozen=True)
class Tolerance:
    """Use 5 for 5%. Scale and absolute limit share the quantity's unit.

    Divide the absolute change by the larger of the new magnitude and
    scale. At or below scale the absolute limit must also hold.
    """

    unit: str
    scale: float
    relative_pct: float
    absolute: float

    def __post_init__(self) -> None:
        if not self.unit.strip():
            raise ValueError("declare the quantity unit")
        for name in ("scale", "relative_pct", "absolute"):
            value = getattr(self, name)
            if not isfinite(value) or value <= 0:
                raise ValueError(f"{name} must be finite and positive")


@dataclass(frozen=True)
class MeshLevel:
    h_mm: float
    values: Mapping[str, float | None]


@dataclass(frozen=True)
class Observation:
    h_mm: float
    value: float | None
    absolute_change: float | None = None
    change_pct: float | None = None
    within_tolerance: bool | None = None


@dataclass(frozen=True)
class QuantityResult:
    tolerance: Tolerance
    history: tuple[Observation, ...]
    reason: str
    estimate: GridConvergence | None = None


@dataclass(frozen=True)
class ConvergenceResult:
    status: Literal["NUMERICALLY_CONVERGED", "NOT_ESTABLISHED"]
    stop_reason: str
    quantities: dict[str, QuantityResult]


def _assess_quantity(
    levels: Sequence[MeshLevel], name: str, tolerance: Tolerance
) -> QuantityResult:
    history: list[Observation] = []
    previous = None
    error = None
    for level in levels:
        value = level.values.get(name)
        if isinstance(value, (bool, np.bool_)):
            error = "boolean_result"
            value = None
        elif value is None or not isfinite(value):
            error = "missing_result" if value is None else "nonfinite_result"
            value = None
        if value is None or previous is None:
            observation = Observation(level.h_mm, value)
        else:
            delta = abs(value - previous)
            pct = delta / max(abs(value), tolerance.scale) * 100
            within = pct <= tolerance.relative_pct and (
                abs(value) > tolerance.scale or delta <= tolerance.absolute
            )
            observation = Observation(level.h_mm, value, delta, pct, within)
        history.append(observation)
        previous = value

    rows = tuple(history)
    if error or len(rows) < 3:
        return QuantityResult(tolerance, rows, error or "insufficient_levels")

    # Check every triplet so a monotone tail cannot conceal an earlier reversal.
    estimate = None
    for coarse, medium, fine in zip(rows[:-2], rows[1:-1], rows[2:], strict=True):
        a, b, c = coarse.value, medium.value, fine.value
        assert a is not None and b is not None and c is not None
        if a == b or b == c:
            return QuantityResult(tolerance, rows, "stagnation")
        if (b > a) != (c > b):
            return QuantityResult(tolerance, rows, "oscillation")
        try:
            fit = grid_convergence((fine.h_mm, medium.h_mm, coarse.h_mm), (c, b, a))
        except (ArithmeticError, ValueError) as exc:
            return QuantityResult(
                tolerance, rows, f"invalid refinement or divergence ({exc})"
            )

        # Relative GCI is undefined at zero. Retain the absolute screen.
        estimate = fit if b and c else None
        if estimate and not all(
            isfinite(x)
            for x in (
                fit.f_ext,
                fit.gci_fine_pct,
                fit.gci_medium_pct,
                fit.asymptotic_ratio,
            )
        ):
            return QuantityResult(tolerance, rows, "nonfinite_estimate")
    passed = all(row.within_tolerance for row in rows[-2:])
    return QuantityResult(
        tolerance, rows, "converged" if passed else "tolerance_exceeded", estimate
    )


def assess_convergence(
    levels: Sequence[MeshLevel],
    tolerances: Mapping[str, Tolerance],
    *,
    max_levels: int = 5,
    budget_exhausted: bool = False,
) -> ConvergenceResult:
    """Require two consecutive qualifying changes for every declared quantity.

    Pass all attempted meshes, including failed results (absent or None).
    Signal an external runtime or element budget stop with budget_exhausted.
    A study may converge on its final permitted mesh.
    """
    if not tolerances:
        raise ValueError("declare at least one quantity")
    if type(max_levels) is not int or max_levels < 3:
        raise ValueError("max_levels must be an integer of at least three")
    if any(not isfinite(level.h_mm) or level.h_mm <= 0 for level in levels):
        raise ValueError("mesh sizes must be finite and positive")
    if any(a.h_mm <= b.h_mm for a, b in pairwise(levels)):
        raise ValueError("supply strictly decreasing mesh sizes")

    results = {
        name: _assess_quantity(levels, name, tolerance)
        for name, tolerance in tolerances.items()
    }
    failures = [q.reason for q in results.values() if q.reason != "converged"]
    if budget_exhausted or len(levels) > max_levels:
        return ConvergenceResult("NOT_ESTABLISHED", "budget_exhausted", results)
    for reason in failures:
        if reason != "tolerance_exceeded":
            return ConvergenceResult("NOT_ESTABLISHED", reason, results)
    if failures:
        reason = (
            "budget_exhausted" if len(levels) == max_levels else "tolerance_exceeded"
        )
        return ConvergenceResult("NOT_ESTABLISHED", reason, results)
    return ConvergenceResult("NUMERICALLY_CONVERGED", "two_successive_changes", results)
