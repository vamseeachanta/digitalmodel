# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Opt-in cycle-by-cycle stability qualification of the roll reduction (#1577).

Wraps ``reduce_roll_moment_normalized`` without changing it. Over a caller-
selected settled window the wrapper requires a uniform grid (within a relative
tolerance), at least two complete drive cycles, cycle boundaries that land on
samples, and no partial end cycle. Each complete cycle is fitted with the
existing reducer (absolute timestamps, same phase origin, ``min_cycles=1``);
its fundamental amplitude and phase are compared with the first cycle. Only if
every cycle qualifies is the whole window reduced once, using each sample once.

Fundamental: M1 = a cos(omega t) + b sin(omega t), amplitude hypot(a, b) and
phase atan2(a, b) in radians; phase differences are wrapped to (-pi, pi].
Every tolerance is an explicit caller policy retained in the result, not an
engineering limit. A fitted cycle is not evidence of a stable physical
response; no window search, resampling or interpolation is done.
"""

from __future__ import annotations

import math
from dataclasses import dataclass
from typing import Sequence

import numpy as np

from .sloshing_sweep_reduction import (
    NormalizedRollReduction,
    reduce_roll_moment_normalized,
)

__all__ = [
    "CycleDiagnostic",
    "QualifiedRollReduction",
    "StabilityPolicy",
    "qualify_roll_reduction",
]


@dataclass(frozen=True)
class StabilityPolicy:
    """Caller-selected qualification policy (no defaults).

    sampling_rel_tol: allowed deviation of each sample gap, and of each cycle
        boundary from its nearest sample, as a fraction of the mean gap; [0, 1).
    amplitude_rel_tol: allowed |A_k - A_0| / A_0 against the first cycle; > 0.
    phase_tol_rad: allowed wrapped |phi_k - phi_0| in radians; (0, pi].
    min_fundamental_amplitude: identification floor for A_k in N.m; > 0.
    """

    sampling_rel_tol: float
    amplitude_rel_tol: float
    phase_tol_rad: float
    min_fundamental_amplitude: float

    def __post_init__(self) -> None:
        checks = {
            "sampling_rel_tol": lambda v: 0.0 <= v < 1.0,
            "amplitude_rel_tol": lambda v: v > 0.0,
            "phase_tol_rad": lambda v: 0.0 < v <= math.pi,
            "min_fundamental_amplitude": lambda v: v > 0.0,
        }
        for name, ok in checks.items():
            value = getattr(self, name)
            if (isinstance(value, bool) or not isinstance(value, (int, float))
                    or not math.isfinite(value) or not ok(value)):
                raise ValueError(f"{name} is outside its allowed range")


@dataclass(frozen=True)
class CycleDiagnostic:
    """Fundamental of one complete cycle, compared with the first cycle."""

    index: int
    window: tuple[float, float]
    amplitude: float
    phase_rad: float
    amplitude_rel_change: float
    phase_change_rad: float


@dataclass(frozen=True)
class QualifiedRollReduction:
    """Whole-window reduction that passed the cycle-stability policy."""

    reduction: NormalizedRollReduction
    cycles: tuple[CycleDiagnostic, ...]
    policy: StabilityPolicy
    window: tuple[float, float]


def _wrapped(angle: float) -> float:
    wrapped = math.remainder(angle, 2.0 * math.pi)
    return math.pi if wrapped == -math.pi else wrapped


def _window_samples(times, settled_window, policy):
    t = np.asarray(times, dtype=float)
    if t.ndim != 1 or t.size < 2 or not np.all(np.isfinite(t)):
        raise ValueError("times must be a finite one-dimensional record")
    window = np.asarray(settled_window, dtype=float)
    if window.shape != (2,) or not np.all(np.isfinite(window)):
        raise ValueError("settled_window must contain two finite bounds")
    index = np.flatnonzero((t >= window[0]) & (t <= window[1]))
    if index.size < 2:
        raise ValueError("settled_window holds fewer than two samples")
    gaps = np.diff(t[index])
    mean_gap = float(np.mean(gaps))
    if not mean_gap > 0.0 or np.any(np.abs(gaps - mean_gap) > policy.sampling_rel_tol * mean_gap):
        raise ValueError("samples in settled_window are not uniform within sampling_rel_tol")
    return t, index, mean_gap


def _cycle_bounds(t, index, mean_gap, drive_period, policy):
    """Sample-aligned cycle boundaries; adjacent cycles share one sample."""
    bounds = []
    first, last = int(index[0]), int(index[-1])
    start = first
    while start < last:
        candidates = [j for j in range(start + 1, last + 1)
                      if (t[j] - t[start]) / drive_period >= 1.0]
        if not candidates:
            raise ValueError("settled_window ends in a partial cycle")
        end = candidates[0]
        target = t[start] + drive_period
        nearest = min(abs(t[end] - target), abs(t[end - 1] - target))
        if nearest > policy.sampling_rel_tol * mean_gap:
            raise ValueError("cycle boundary is not aligned with a sample")
        bounds.append((start, end))
        start = end
    if len(bounds) < 2:
        raise ValueError("settled_window needs at least two complete cycles")
    return bounds


def qualify_roll_reduction(
    times: Sequence[float],
    moment: Sequence[float],
    drive_period: float,
    *,
    roll_amplitude_deg: float,
    settled_window: tuple[float, float],
    max_condition_number: float,
    policy: StabilityPolicy,
) -> QualifiedRollReduction:
    """Qualify each complete cycle, then reduce the whole window once.

    Raises ValueError naming the controlling cycle and criterion, or the grid,
    window or policy defect. Reducer refusals for a cycle are re-raised with
    the cycle index.
    """
    if not isinstance(policy, StabilityPolicy):
        raise TypeError("policy must be a StabilityPolicy")
    if not math.isfinite(drive_period) or drive_period <= 0.0:
        raise ValueError("drive_period must be positive and finite")
    t, index, mean_gap = _window_samples(times, settled_window, policy)
    bounds = _cycle_bounds(t, index, mean_gap, drive_period, policy)

    def reduce(start, end, label):
        try:
            return reduce_roll_moment_normalized(
                times, moment, drive_period, roll_amplitude_deg=roll_amplitude_deg,
                settled_window=(float(t[start]), float(t[end])), min_cycles=1.0,
                max_condition_number=max_condition_number)
        except ValueError as error:
            raise ValueError(f"{label}: {error}") from error

    diagnostics = []
    reference = None
    for k, (start, end) in enumerate(bounds):
        fit = reduce(start, end, f"cycle {k}")
        amplitude = fit.harmonic_amplitudes[1]
        if amplitude <= policy.min_fundamental_amplitude:
            raise ValueError(
                f"cycle {k}: fundamental amplitude is at or below the identification "
                f"floor ({policy.min_fundamental_amplitude:g} N.m); phase is not identifiable")
        phase = math.atan2(fit.a, fit.b)
        if reference is None:
            reference = (amplitude, phase)
        change = (amplitude - reference[0]) / reference[0]
        shift = _wrapped(phase - reference[1])
        if abs(change) > policy.amplitude_rel_tol:
            raise ValueError(
                f"cycle {k}: fundamental amplitude differs from cycle 0 by "
                f"{change:+.4%}, beyond amplitude_rel_tol {policy.amplitude_rel_tol:g}")
        if abs(shift) > policy.phase_tol_rad:
            raise ValueError(
                f"cycle {k}: fundamental phase differs from cycle 0 by {shift:+.4f} rad, "
                f"beyond phase_tol_rad {policy.phase_tol_rad:g}")
        diagnostics.append(CycleDiagnostic(
            index=k, window=(float(t[start]), float(t[end])), amplitude=amplitude,
            phase_rad=phase, amplitude_rel_change=change, phase_change_rad=shift))

    whole = reduce(bounds[0][0], bounds[-1][1], "whole window")
    return QualifiedRollReduction(
        reduction=whole, cycles=tuple(diagnostics), policy=policy,
        window=(float(t[bounds[0][0]]), float(t[bounds[-1][1]])))
