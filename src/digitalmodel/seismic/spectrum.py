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
  Effects on Structures, EERI). PSV is evaluated at 0.01 s steps.
Integrals use the trapezoidal rule on the samples.

Each sample step is exact for the record taken as linear between samples
(``sdof._ramp_step``), so no period error accumulates. This module still
requires dt <= T/10 for every requested period, so that the samples
resolve the oscillator response, and refuses coarser steps rather than
returning a degraded spectrum.
"""

from __future__ import annotations

from dataclasses import dataclass

import numpy as np

from digitalmodel.common.validate import finite_values, non_negative, positive
from digitalmodel.seismic.sdof import _ramp_step, integrate_sdof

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
    time = finite_values("time_s", time_s)
    if time.ndim == 1 and time.size >= 2:
        dt = float(time[1] - time[0])
        # Allow roundoff at equality: 1.1 - 1.0 evaluates above 0.1.
        if dt > periods.min() / 10.0 * (1.0 + 1e-9):
            raise ValueError(
                f"time step {dt:g} s exceeds T/10 for the shortest period "
                f"{periods.min():g} s; resample the record or drop that period"
            )
    ground = finite_values("ground_acceleration_m_s2", ground_acceleration_m_s2)
    sd = np.empty_like(periods)
    sa = np.empty_like(periods)
    for i, period in enumerate(periods):
        result = integrate_sdof(
            time, ground,
            natural_period_s=float(period), damping_ratio=damping_ratio,
        )
        # Resolve intersample extrema and the subsequent free response. A
        # free underdamped peak recurs every half damped period. Sample
        # two natural periods of free decay after the final ground load.
        w = 2 * np.pi / period
        u, v = result.relative_displacement_m, result.relative_velocity_m_s
        peak_u, peak_a = np.max(np.abs(u)), np.max(np.abs(result.absolute_acceleration_m_s2))
        subdivisions = int(np.ceil(512 * dt / period))
        if subdivisions > 1:
            state = np.stack((u[:-1], v[:-1], ground[:-1], np.diff(ground) / dt))
            for j in range(1, subdivisions):
                step = _ramp_step(w*w, 2*damping_ratio*w, np.ones(1), dt*j/subdivisions)
                x, speed = step @ state
                peak_u = max(peak_u, np.max(np.abs(x)))
                peak_a = max(peak_a, np.max(np.abs(w*w*x + 2*damping_ratio*w*speed)))
        tail = integrate_sdof(
            np.linspace(0, 2*period, 513), np.zeros(513), natural_period_s=period,
            damping_ratio=damping_ratio, initial_displacement_m=u[-1], initial_velocity_m_s=v[-1],
        )
        sd[i] = max(peak_u, np.max(np.abs(tail.relative_displacement_m)))
        sa[i] = max(peak_a, np.max(np.abs(tail.absolute_acceleration_m_s2)))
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

    PSV is computed at each of HOUSNER_PERIODS_S and integrated over period
    with the trapezoidal rule. The record must satisfy integrate_sdof and a
    time step of at most 0.01 s (T/10 at the shortest period, 0.1 s).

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
            time step coarser than 0.01 s.
    """
    time = finite_values("time_s", time_s)
    acc = finite_values("ground_acceleration_m_s2", ground_acceleration_m_s2)
    damping = non_negative("damping_ratio", damping_ratio)
    spectrum = elastic_response_spectrum(
        time, acc, HOUSNER_PERIODS_S, damping_ratio=damping
    )
    psv = spectrum.psv_m_s
    steps = np.diff(HOUSNER_PERIODS_S)
    return float(np.sum(0.5 * (psv[1:] + psv[:-1]) * steps))
