"""Estimate total linear and quadratic roll damping from free decay.

N. Kim, Y. J. Kim & Y. Ha (2015), J. Soc. Naval Architects of Korea 52,
460–470, https://doi.org/10.3744/SNAK.2015.52.6.460. Use full cycles
between crests on one side of the equilibrium. Radiation is already in
the measured damping. Use the effective inertia I44 + A44 in kg m².
"""

from __future__ import annotations

import math
from dataclasses import dataclass
from itertools import pairwise
from statistics import linear_regression
from typing import Sequence

import numpy as np

from digitalmodel.common import validate
from digitalmodel.hydrodynamics.roll_damping_components import equivalent_linear_damping


@dataclass(frozen=True)
class DecayCycle:
    """One same-side peak interval, Kim et al. (2015), eqs. 3a and 11a, pp. 461, 463."""

    period_s: float
    amplitude_rad: float
    log_decrement: float
    equivalent_damping: float


@dataclass(frozen=True)
class RollDecayFit:
    """Coefficients of B1 v + B2 |v| v (Kim et al., eq. 2, p. 461).

    Units are N m s/rad and N m s²/rad². The unconstrained fit retains
    negative coefficients so poor agreement with the model is visible.
    """

    b1: float
    b2: float
    cycles: tuple[DecayCycle, ...]

    def equivalent_linear_damping(self, omega: float, amplitude: float) -> float:
        """Evaluate at rad/s and rad, Chakrabarti (2001), eq. 4, p. 918."""
        return equivalent_linear_damping(self.b1, self.b2, 0.0, omega, amplitude)


def _record(
    time_s: Sequence[float], roll_rad: Sequence[float]
) -> tuple[np.ndarray, np.ndarray]:
    time = validate.finite_values("time", time_s)
    roll = validate.finite_values("roll", roll_rad)
    if time.ndim != 1 or time.shape != roll.shape:
        raise ValueError("time and roll must be vectors of equal length")
    if np.any(np.diff(time) <= 0):
        raise ValueError("time must be strictly increasing")
    return time, roll


def fit_decay_peaks(
    time_s: Sequence[float], amplitude_rad: Sequence[float], effective_inertia: float
) -> RollDecayFit:
    """Fit consecutive same-side peak magnitudes above equilibrium.

    Kim et al. (2015), eqs. 3a, 8, 11a and 13–14, pp. 461–463, and
    eqs. 16a–b, p. 468. Fit in dimensional units to use each measured
    period T. The exponential envelope gives B_eq = 2 (I44 + A44) δ/T
    with δ = ln(a_i/a_{i+1}) (H. Miller, MIT 18.03 Supplementary Notes,
    2010, p. 61, eqs. 4–5). This avoids the squared numerator printed
    in Kim eq. 12a. Regress B_eq on (8/(3π)) (2π/T) mean(a) with B3 = 0.

    The cycle is treated as locally harmonic with slowly varying amplitude.
    Use at least three decreasing peaks, above the measurement noise floor.
    A peak relative to equilibrium cannot exceed half a turn (pi radians).
    Reject periods differing by more than 20% from their median: missing or
    false crests cannot be treated as full cycles. Arithmetic mean amplitudes
    can bias B2 low under strong damping. With only three peaks, the period
    check is weak because the median lies between the two periods.
    """
    time, peaks = _record(time_s, amplitude_rad)
    try:
        effective_inertia = validate.positive("effective inertia", effective_inertia)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc
    if np.any(peaks > math.pi):
        raise ValueError("peak amplitude exceeds half a turn in radians")
    if len(peaks) < 3 or np.any(peaks <= 0) or np.any(np.diff(peaks) >= 0):
        raise ValueError("need at least three positive, strictly decreasing peaks")
    periods = np.diff(time)
    if np.any(np.abs(periods / np.median(periods) - 1) > 0.20):
        raise ValueError("cycle periods must lie within 20% of their median")

    cycles = []
    predictors = []
    for (t0, a0), (t1, a1) in pairwise(zip(time, peaks)):
        period = float(t1 - t0)
        amplitude = float((a0 + a1) / 2)
        decrement = math.log(a0 / a1)
        damping = 2 * effective_inertia * decrement / period
        cycles.append(DecayCycle(period, amplitude, decrement, damping))
        predictors.append(
            equivalent_linear_damping(0, 1, 0, math.tau / period, amplitude)
        )

    if math.isclose(min(predictors), max(predictors), rel_tol=1e-12):
        raise ValueError("distinct peak velocities are needed to identify B1 and B2")
    slope, intercept = linear_regression(
        predictors, [cycle.equivalent_damping for cycle in cycles]
    )
    return RollDecayFit(intercept, slope, tuple(cycles))


def fit_roll_decay(
    time_s: Sequence[float],
    roll_rad: Sequence[float],
    effective_inertia: float,
    *,
    equilibrium_rad: float = 0.0,
    hysteresis_rad: float | None = None,
) -> RollDecayFit:
    """Extract positive crests and fit full cycles (Kim et al., Fig. 1, p. 461,
    eq. 11a, p. 463). Supply a resolved, unforced, noise-trimmed record.

    Remove mean heel first or supply it as equilibrium_rad. An excursion
    starts above +hysteresis_rad and ends below -hysteresis_rad relative to
    equilibrium. By default the band is 1% of the largest absolute corrected
    roll; supply a positive band in radians above the measurement noise when
    needed. Discard an initial excursion already above the band and a final
    excursion that has not ended below the negative band. Periods differing
    by more than 20% from their median raise ValueError. With only three
    peaks, this check is weak because the median lies between the two periods.

    Take one maximum per excursion. Refine its time and height with a local
    parabola over the central half of the excursion duration when both
    neighbours are positive and below the crest. The wider window reduces
    sample noise in the crest time. Endpoints cannot establish a local peak. Use
    fit_decay_peaks for known release peaks.
    """
    time, roll = _record(time_s, roll_rad)
    if not math.isfinite(equilibrium_rad):
        raise ValueError("equilibrium_rad must be finite")
    roll = roll - equilibrium_rad
    if hysteresis_rad is None:
        band = 0.01 * float(np.max(np.abs(roll), initial=0.0))
    else:
        if not math.isfinite(hysteresis_rad) or hysteresis_rad <= 0:
            raise ValueError("hysteresis_rad must be finite and positive")
        band = hysteresis_rad

    crest_indices = []
    crest = None
    start = 0
    initial_excursion = bool(len(roll) and roll[0] > band)
    for i, angle in enumerate(roll):
        if crest is None:
            if angle > band:
                crest = i
                start = i
        elif angle < -band:
            if not initial_excursion:
                crest_indices.append((crest, start, i))
            initial_excursion = False
            crest = None
        elif angle > roll[crest]:
            crest = i

    peak_times, peaks = [], []
    for i, start, end in crest_indices:
        if i == 0 or i == len(roll) - 1:
            continue
        t, a = time[i], roll[i]
        if 0 < roll[i - 1] < a and 0 < roll[i + 1] < a:
            # Center time at the crest so the vertex also works for irregular
            # sampling and timestamps far from zero.
            half_width = (time[end] - time[start]) / 4
            # Include samples on either boundary despite timestamp roundoff.
            half_width += 4 * max(math.ulp(time[start]), math.ulp(time[end]))
            left = max(start, int(np.searchsorted(time, t - half_width)))
            right = min(end + 1, int(np.searchsorted(time, t + half_width, side="right")))
            # Retain the immediate neighbours for coarsely sampled records.
            window = slice(min(left, i - 1), max(right, i + 2))
            q, slope, intercept = np.polyfit(time[window] - t, roll[window], 2)
            if q < 0:
                offset = -slope / (2 * q)
                if time[window.start] <= t + offset <= time[window.stop - 1]:
                    t += offset
                    a = float(intercept + slope * offset / 2)
        peak_times.append(t)
        peaks.append(a)
    return fit_decay_peaks(peak_times, peaks, effective_inertia)
