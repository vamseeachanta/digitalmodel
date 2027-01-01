# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Elastic response spectrum and ground-motion intensity measures, in SI units.

Elastic spectrum (#1182): for each period T the linear oscillator of
:func:`digitalmodel.seismic.sdof.integrate_sdof` is driven by the record and
SD = max|u| (m). Pseudo-spectral velocity PSV = w*SD and pseudo-spectral
acceleration PSA = w²*SD with w = 2*pi/T; SA = max|u'' + ag| is the peak
absolute acceleration. Chopra, Dynamics of Structures (4th ed., 2012),
Chapter 6, defines the deformation and pseudo spectra.

Intensity measures, all from the supplied acceleration without filtering:
- Arias intensity Ia = pi/(2g) * integral(ag² dt) in m/s (Arias, 1970,
  "A measure of earthquake intensity", in Seismic Design for Nuclear Power
  Plants, MIT Press, 438-483).
- Cumulative absolute velocity CAV = integral(|ag| dt) in m/s (EPRI
  NP-5930, 1988, without the 0.025 g threshold of later standardised CAV).
- Significant duration D5-95: time between 5% and 95% of the final Arias
  intensity (Trifunac and Brady, 1975, BSSA 65(3), 581-626).
- Housner spectrum intensity SI = integral of PSV(T, zeta) dT over
  0.1 s <= T <= 2.5 s, in m (Housner, 1952, "Spectrum intensities of
  strong-motion earthquakes", Proc. Symposium on Earthquake and Blast
  Effects on Structures, EERI). Period steps start at 0.01 s and are refined locally.
Integrals use the trapezoidal rule on the samples.

The Newmark average-acceleration step elongates the period; this module
requires dt <= T/10 for every requested period and refuses coarser steps
rather than returning a degraded spectrum.
"""

from __future__ import annotations

from dataclasses import dataclass

import numpy as np

from digitalmodel.common.validate import finite_values, non_negative, positive
from digitalmodel.seismic.sdof import integrate_sdof

STANDARD_GRAVITY_M_S2 = 9.80665  # CGPM (1901) conventional value
# Housner (1952) period band, 0.1 s to 2.5 s, sampled every 0.01 s.
HOUSNER_PERIODS_S = np.linspace(0.1, 2.5, 241)


@dataclass(frozen=True)
class ResponseSpectrum:
    """Elastic spectral ordinates at each period, for one damping ratio."""

    period_s: np.ndarray
    damping_ratio: float
    sd_m: np.ndarray
    psv_m_s: np.ndarray
    psa_m_s2: np.ndarray
    sa_m_s2: np.ndarray


def elastic_response_spectrum(
    time_s: list[float] | np.ndarray,
    ground_acceleration_m_s2: list[float] | np.ndarray,
    periods_s: list[float] | np.ndarray,
    *,
    damping_ratio: float = 0.05,
) -> ResponseSpectrum:
    """Compute SD, PSV, PSA and SA for each period (see module docstring).

    Args:
        time_s: Uniform, increasing sample times (s), as for integrate_sdof.
        ground_acceleration_m_s2: Ground acceleration samples (m/s²).
        periods_s: Positive finite oscillator periods (s).
        damping_ratio: Fraction of critical damping, the same at every period.

    Raises:
        ValueError: Empty or nonpositive periods, a time step coarser than
            T/10 for any period, or any input integrate_sdof rejects.
    """
    periods = finite_values("periods_s", periods_s).astype(float).ravel()
    damping_ratio = non_negative("damping_ratio", damping_ratio)
    if periods.size == 0:
        raise ValueError("periods_s must contain at least one period")
    if not np.all(np.isfinite(periods)) or np.any(periods <= 0.0):
        raise ValueError("periods_s must be positive and finite")
    time = np.asarray(time_s, dtype=float)
    if time.ndim == 1 and time.size >= 2:
        dt = float(time[1] - time[0])
        # Allow roundoff at equality: 1.1 - 1.0 evaluates above 0.1.
        if dt > periods.min() / 10.0 * (1.0 + 1e-9):
            raise ValueError(
                f"time step {dt:g} s exceeds T/10 for the shortest period "
                f"{periods.min():g} s; resample the record or drop that period"
            )
    sd = np.empty_like(periods)
    sa = np.empty_like(periods)
    for i, period in enumerate(periods):
        result = integrate_sdof(
            time_s, ground_acceleration_m_s2,
            natural_period_s=float(period), damping_ratio=damping_ratio,
        )
        sd[i] = np.max(np.abs(result.relative_displacement_m))
        sa[i] = np.max(np.abs(result.absolute_acceleration_m_s2))
    omega = 2.0 * np.pi / periods
    return ResponseSpectrum(
        period_s=periods,
        damping_ratio=float(damping_ratio),
        sd_m=sd,
        psv_m_s=omega * sd,
        psa_m_s2=omega * omega * sd,
        sa_m_s2=sa,
    )


def _first_crossing(fraction: np.ndarray, time: np.ndarray, level: float) -> float:
    """Time at which the normalised Husid curve first reaches ``level``.

    The curve is flat wherever the acceleration is zero, so a level can be
    met on a plateau; the first sample within roundoff of the level counts
    as reaching it, whatever the record's amplitude. The time is then
    interpolated on the rising interval that ends at that sample only.
    """
    tolerance = 4.0 * fraction.size * np.finfo(float).eps
    i = int(np.argmax(fraction >= level - tolerance))
    if i == 0:
        return float(time[0])
    lo, hi = fraction[i - 1], fraction[i]
    share = min(max((level - lo) / (hi - lo), 0.0), 1.0)
    return float(time[i - 1] + share * (time[i] - time[i - 1]))


@dataclass(frozen=True)
class IntensityMeasures:
    """Peak and cumulative measures of one acceleration record (SI)."""

    pga_m_s2: float
    arias_intensity_m_s: float
    cav_m_s: float
    significant_duration_5_95_s: float


def intensity_measures(
    time_s: list[float] | np.ndarray,
    ground_acceleration_m_s2: list[float] | np.ndarray,
    *,
    gravity_m_s2: float = STANDARD_GRAVITY_M_S2,
) -> IntensityMeasures:
    """PGA, Arias intensity, CAV and D5-95 of one record (module docstring)."""
    time = finite_values("time_s", time_s).astype(float)
    acc = finite_values("ground_acceleration_m_s2", ground_acceleration_m_s2).astype(float)
    if time.ndim != 1 or acc.shape != time.shape or time.size < 2:
        raise ValueError("time_s and ground_acceleration_m_s2 must be 1-D, same length, >= 2")
    if not (np.all(np.isfinite(time)) and np.all(np.isfinite(acc))):
        raise ValueError("time_s and ground_acceleration_m_s2 must be finite")
    if np.any(np.diff(time) <= 0.0):
        raise ValueError("time_s must be strictly increasing")
    gravity = positive("gravity_m_s2", gravity_m_s2)
    dt = np.diff(time)
    absolute = np.abs(acc)
    peak = float(absolute.max())
    # Square the record scaled by its peak, so that the Husid curve neither
    # overflows nor underflows; the scale returns in the Arias intensity only.
    scaled = absolute / peak if peak > 0.0 else absolute
    squared = scaled * scaled
    husid = np.concatenate([[0.0], np.cumsum(0.5 * (squared[1:] + squared[:-1]) * dt)])
    total = husid[-1]
    with np.errstate(over="ignore"):
        arias = np.pi / (2.0 * gravity) * total * peak * peak
    if not np.isfinite(arias):
        raise ValueError(
            "Arias intensity exceeds the floating-point range; check the "
            "acceleration units (m/s²)"
        )
    cav = float(np.sum(0.5 * (absolute[1:] + absolute[:-1]) * dt))
    if total > 0.0:
        fraction = husid / total
        duration = _first_crossing(fraction, time, 0.95) - _first_crossing(fraction, time, 0.05)
    else:
        duration = 0.0
    return IntensityMeasures(
        pga_m_s2=peak,
        arias_intensity_m_s=float(arias),
        cav_m_s=cav,
        significant_duration_5_95_s=duration,
    )


def housner_spectrum_intensity(
    time_s: list[float] | np.ndarray,
    ground_acceleration_m_s2: list[float] | np.ndarray,
    *,
    damping_ratio: float = 0.05,
) -> float:
    """Housner spectrum intensity SI (m) of one record (module docstring).

    Bisect each initial period interval at least twice. Require the frequency
    spacing to resolve the estimated resonance width and the sum of absolute
    area changes to be at most 0.1% of SI. Records need at least two samples
    and a time step of at most 0.01 s (T/10 at 0.1 s).

    Args:
        time_s: Finite, uniform, increasing sample times (s); real numbers
            only (booleans, complex, masked, time-typed entries refused).
        ground_acceleration_m_s2: Finite acceleration samples (m/s²), same
            length as time_s and with the same real-number restriction.
        damping_ratio: Finite real scalar >= 0 (fraction of critical);
            5 % by default.

    Raises:
        TypeError: Non-real samples or damping ratio.
        ValueError: Non-finite or mismatched samples, negative damping, or a
            time step coarser than 0.01 s, or failure to converge.
    """
    time = finite_values("time_s", time_s)
    acc = finite_values("ground_acceleration_m_s2", ground_acceleration_m_s2)
    damping = non_negative("damping_ratio", damping_ratio)

    def psv(periods):
        return elastic_response_spectrum(time, acc, periods, damping_ratio=damping).psv_m_s

    values = psv(HOUSNER_PERIODS_S)
    duration = time[-1] - time[0]
    left, right = HOUSNER_PERIODS_S[:-1], HOUSNER_PERIODS_S[1:]
    low, high = values[:-1], values[1:]
    accepted_area = accepted_change = 0.0
    tolerance = 0.001
    for depth in range(12):
        mid = (left + right) / 2
        centre = psv(mid)
        coarse = (right - left) * (low + high) / 2
        fine = coarse / 2 + (right - left) * centre / 2
        # Even the quarter points can straddle a narrow peak and look linear.
        # Resolve the larger of the record bandwidth (1/duration) and the
        # damping width (zeta*f) with at least four steps. The shorter-period
        # half has the larger frequency gap, both absolute and relative.
        gap_hz = 1 / left - 1 / mid
        unresolved = (gap_hz * duration > 0.25) & (gap_hz * mid > damping / 4)
        change = np.abs(fine - coarse)
        # Keep the error estimates of completed intervals in the same budget.
        # A large relative change in a tiny interval need not spoil the integral.
        if depth > 0 and not unresolved.any():
            total = accepted_area + float(fine.sum())
            if accepted_change + change.sum() <= tolerance * total:
                return total
        refine = (depth == 0) | unresolved | (change > tolerance * fine)
        accepted_area += float(fine[~refine].sum())
        accepted_change += float(change[~refine].sum())
        left, right = np.r_[left[refine], mid[refine]], np.r_[mid[refine], right[refine]]
        low, high = np.r_[low[refine], centre[refine]], np.r_[centre[refine], high[refine]]
    raise ValueError("Housner spectrum intensity did not converge")
