"""Pressure-test acceptance against caller-supplied hold criteria (#3831).

One recorded hold of a barrier pressure test is compared with three numbers
the caller supplies: the minimum pressure to hold, the hold duration and the
allowed pressure decline over that duration. No standard value is embedded;
the criteria ``basis`` names where the numbers come from. Pressures share one
unit of the caller's choice; times are minutes.

The hold starts at the first reading. The end pressure is linearly
interpolated at start + hold; readings after that are ignored. Decline is
start pressure minus end pressure (a rise gives a negative decline). The
minimum covers every reading in the hold and the interpolated end. Thermal
correction, volume pumped and bled back, and stabilisation trend are not
assessed.
"""

from __future__ import annotations

from dataclasses import dataclass
from typing import Sequence

import numpy as np

from digitalmodel.common.validate import finite_values, non_negative, non_negative_values, positive

__all__ = ["PressureTestCriteria", "PressureTestResult", "assess_pressure_test"]


@dataclass(frozen=True)
class PressureTestCriteria:
    """Hold pressure (> 0), hold minutes (> 0), allowed decline (>= 0), basis."""

    test_pressure: float
    hold_minutes: float
    allowed_decline: float
    basis: str

    def __post_init__(self) -> None:
        positive("test_pressure", self.test_pressure)
        positive("hold_minutes", self.hold_minutes)
        non_negative("allowed_decline", self.allowed_decline)
        if not isinstance(self.basis, str) or not self.basis.strip():
            raise ValueError("basis must be a nonempty string")


@dataclass(frozen=True)
class PressureTestResult:
    """Outcome; ``defects`` holds any of below_test_pressure, decline, short_record."""

    passes: bool
    start_pressure: float
    end_pressure: float
    decline: float
    minimum_pressure: float
    recorded_minutes: float
    defects: tuple[str, ...]
    criteria: PressureTestCriteria


def assess_pressure_test(
    times_min: Sequence[float], pressures: Sequence[float],
    criteria: PressureTestCriteria,
) -> PressureTestResult:
    """Accept the hold when no defect is found.

    Accepted input: two or more readings as 1-D real arrays of equal length;
    times finite and strictly increasing, pressures finite and >= 0.
    Defects: ``below_test_pressure`` when the start or the minimum is below
    the test pressure; ``decline`` when decline exceeds the allowance;
    ``short_record`` when the record ends before the hold does (end pressure
    is then the last reading).
    """
    if not isinstance(criteria, PressureTestCriteria):
        raise TypeError("criteria must be a PressureTestCriteria")
    t = finite_values("times_min", times_min)
    p = non_negative_values("pressures", pressures)
    if t.ndim != 1 or p.ndim != 1 or t.size != p.size or t.size < 2:
        raise ValueError("times_min and pressures must be 1-D, equal length, >= 2 readings")
    if not np.all(np.diff(t) > 0.0):
        raise ValueError("times_min must be strictly increasing")
    hold = float(criteria.hold_minutes)
    end_time = t[0] + hold
    recorded = float(t[-1] - t[0])
    short = bool(end_time > t[-1])
    if short:
        end = float(p[-1])
        window = p
    else:
        end = float(np.interp(end_time, t, p))
        window = np.append(p[t <= end_time], end)
    start = float(p[0])
    minimum = float(window.min())
    decline = start - end
    # The window holds the start reading, so a low start is a low minimum.
    defects = tuple(name for name, found in (
        ("below_test_pressure", minimum < float(criteria.test_pressure)),
        ("decline", decline > float(criteria.allowed_decline)),
        ("short_record", short),
    ) if found)
    return PressureTestResult(
        not defects, start, end, decline, minimum, recorded, defects, criteria,
    )
