"""Estimate total linear and quadratic roll damping from free decay.

N. Kim, Y. J. Kim & Y. Ha (2015), J. Soc. Naval Architects of Korea 52,
460–470, https://doi.org/10.3744/SNAK.2015.52.6.460. Use full cycles
between crests on one side of the equilibrium. Radiation is already in
the measured damping. Use the effective inertia I44 + A44 in kg m².
"""

from __future__ import annotations

import math
from dataclasses import dataclass
from itertools import groupby, pairwise
from statistics import linear_regression
from typing import Sequence

import numpy as np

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
    time = np.asarray(time_s, dtype=float)
    roll = np.asarray(roll_rad, dtype=float)
    if time.ndim != 1 or time.shape != roll.shape:
        raise ValueError("time and roll must be vectors of equal length")
    if not np.isfinite(time).all() or not np.isfinite(roll).all():
        raise ValueError("time and roll must be finite")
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
    """
    time, peaks = _record(time_s, amplitude_rad)
    if not math.isfinite(effective_inertia) or effective_inertia <= 0:
        raise ValueError("effective inertia must be finite and positive")
    if len(peaks) < 3 or np.any(peaks <= 0) or np.any(np.diff(peaks) >= 0):
        raise ValueError("need at least three positive, strictly decreasing peaks")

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
) -> RollDecayFit:
    """Extract positive crests and fit full cycles (Kim et al., Fig. 1, p. 461,
    eq. 11a, p. 463). Supply a resolved, unforced, noise-trimmed record.

    Take one maximum per positive excursion. Refine its time and height
    with a local parabola when both neighbours lie on the same excursion
    and below the crest. Endpoints cannot establish a local peak. Use
    fit_decay_peaks for known release peaks.
    """
    time, roll = _record(time_s, roll_rad)
    if not math.isfinite(equilibrium_rad):
        raise ValueError("equilibrium_rad must be finite")
    roll = roll - equilibrium_rad
    peak_times, peaks = [], []
    for positive, indices in groupby(range(len(roll)), key=lambda i: roll[i] > 0):
        if not positive:
            continue
        i = max(indices, key=roll.__getitem__)
        if i == 0 or i == len(roll) - 1:
            continue
        t, a = time[i], roll[i]
        if 0 < roll[i - 1] < a and 0 < roll[i + 1] < a:
            # Center time at the crest so the vertex also works for irregular
            # sampling and timestamps far from zero.
            window = slice(i - 1, i + 2)
            q, slope, _ = np.polyfit(time[window] - t, roll[window], 2)
            offset = -slope / (2 * q)
            t += offset
            a += slope * offset / 2
        peak_times.append(t)
        peaks.append(a)
    return fit_decay_peaks(peak_times, peaks, effective_inertia)
