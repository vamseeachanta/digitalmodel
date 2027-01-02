"""ABOUTME: Settled-cycle force statistics for the Re=100 cylinder case (#4274 item 44).

The method is that of the VS-01 run record
(docs/domains/cfd/runs/vs-01-cylinder-re100/reduce.py). A cycle runs between
upward zero crossings of the lift coefficient; a zero that returns below
zero is a touch, not a crossing. Only the last ``n_cycles`` whole cycles count, so the impulsive start and the growth of shedding stay
out of the mean. The frequency is one over the mean period. The window is
settled when its two halves differ in mean Cd and lift amplitude by less
than ``settled_limit`` (relative). The test is the shared ``relative_error``
operator of ``digitalmodel.infrastructure.analysis_criteria`` with the strict
``<`` comparator, the second half as reference and no denominator floor: a
zero second-half mean Cd or lift amplitude is not evaluated and the window
is not settled (#8262).
"""

from __future__ import annotations

import operator
from dataclasses import dataclass, field
from decimal import Decimal
from typing import Any, Dict, Tuple

import numpy as np

from digitalmodel.common.validate import finite_values, in_range
from digitalmodel.infrastructure.analysis_criteria import Criterion, Quantity

__all__ = ["SettledCycles", "settled_cycle_statistics"]


@dataclass(frozen=True)
class SettledCycles:
    """Statistics over the last whole lift cycles of a force history."""

    mean_cd: float
    frequency: float  # 1 / mean period, in the reciprocal of the time unit
    window: Tuple[float, float]
    n_cycles: int
    settled: bool
    # Shared-operator records for "mean_cd" and "lift_amplitude" (#8262).
    criteria: Dict[str, Any] = field(default_factory=dict, compare=False, hash=False)


def _up_crossings(t: np.ndarray, y: np.ndarray) -> np.ndarray:
    """Times where ``y`` goes from below zero to zero or above.

    A run of exact zeros counts only when the next nonzero sample is
    positive, so (-, 0, -) is a touch, not a crossing. Zeros that run to the
    end of the record count: the record ends on the crossing.
    """
    i = np.nonzero((y[:-1] < 0) & (y[1:] >= 0))[0]
    nz = np.flatnonzero(y)
    k = np.searchsorted(nz, i + 1)  # first nonzero sample at or after i + 1
    after = y[nz[np.minimum(k, nz.size - 1)]]
    i = i[~((y[i + 1] == 0) & (k < nz.size) & (after < 0))]
    return t[i] - y[i] * (t[i + 1] - t[i]) / (y[i + 1] - y[i])


def _window_stats(t, cd, cl, t0, t1) -> Tuple[float, float]:
    m = (t >= t0) & (t <= t1)
    w = np.gradient(t[m])
    return float(np.sum(w * cd[m]) / np.sum(w)), float(np.ptp(cl[m]) / 2)


_SETTLED_SOURCE = (
    "settled_limit supplied by the caller; half-window method of the VS-01 run "
    "record (docs/domains/cfd/runs/vs-01-cylinder-re100/reduce.py)"
)


def _half_window_check(first: float, second: float, limit: float) -> Dict[str, Any]:
    """|first - second| / |second| < limit with the shared relative_error operator.

    The computed half-window values enter exactly (``Decimal(float)``); the
    caller's limit enters as written (``repr``). No floor: a zero reference
    is NOT_EVALUATED.
    """
    criterion = Criterion(
        "relative_error", "<", "1", Quantity(Decimal(repr(float(limit))), "1"), _SETTLED_SOURCE
    )
    return criterion.evaluate(
        Quantity(Decimal(float(first)), "1"), Quantity(Decimal(float(second)), "1")
    ).to_record()


def settled_cycle_statistics(
    times: object, cd: object, cl: object, n_cycles: int = 20,
    settled_limit: float = 0.005,
) -> SettledCycles:
    """Mean Cd and shedding frequency over the last ``n_cycles`` lift cycles.

    Args:
        times: Strictly increasing sample times (finite).
        cd: Drag coefficient at each time (finite).
        cl: Lift coefficient at each time (finite).
        n_cycles: Whole cycles in the window; an integer of at least 2.
        settled_limit: Relative half-window difference limit, in (0, 1].

    Raises:
        TypeError: ``n_cycles`` is not an integer (booleans refused).
        ValueError: Non-finite or mismatched arrays, times not strictly
            increasing, or fewer than ``n_cycles`` whole lift cycles.
    """
    if isinstance(n_cycles, (bool, np.bool_)):
        raise TypeError("n_cycles must be an integer, got a boolean")
    n = operator.index(n_cycles)
    if n < 2:
        raise ValueError(f"n_cycles must be at least 2, got {n}")
    limit = in_range("settled_limit", settled_limit, 0.0, 1.0, low_inclusive=False)
    t = finite_values("times", times)
    d = finite_values("cd", cd)
    l = finite_values("cl", cl)  # noqa: E741
    if t.ndim != 1 or d.shape != t.shape or l.shape != t.shape:
        raise ValueError("times, cd and cl must be 1-D arrays of one length")
    if t.size < 2 or np.any(np.diff(t) <= 0):
        raise ValueError("times must be strictly increasing")
    tc = _up_crossings(t, l)
    if tc.size < n + 1:
        raise ValueError(
            f"insufficient settled history: {max(tc.size - 1, 0)} whole lift "
            f"cycles, {n} needed"
        )
    win = tc[-(n + 1):]
    mid = win[n // 2]
    mean_cd, _ = _window_stats(t, d, l, win[0], win[-1])
    cd1, a1 = _window_stats(t, d, l, win[0], mid)
    cd2, a2 = _window_stats(t, d, l, mid, win[-1])
    checks = {
        "mean_cd": _half_window_check(cd1, cd2, limit),
        "lift_amplitude": _half_window_check(a1, a2, limit),
    }
    settled = all(c["status"] == "PASS" for c in checks.values())
    return SettledCycles(
        mean_cd=mean_cd, frequency=float(n / (win[-1] - win[0])),
        window=(float(win[0]), float(win[-1])), n_cycles=n, settled=bool(settled),
        criteria=checks,
    )
