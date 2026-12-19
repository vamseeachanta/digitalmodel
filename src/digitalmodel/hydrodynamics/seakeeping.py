#!/usr/bin/env python3
# ABOUTME: Seakeeping module — 6-DOF spectral motion analysis for floating platforms.
# ABOUTME: Response spectra, spectral moments, motion statistics, exceedance, operability.
"""
Seakeeping analysis for frequency-domain motion response.

Computes vessel motion statistics from RAOs and wave spectra using
spectral methods.  Key capabilities:

- Response spectrum from RAO * wave spectrum
- Spectral moments (m0, m2, m4, ...) via numerical integration
- Significant motion amplitudes (s_{1/3} = 2*sqrt(m0))
- Rayleigh exceedance probabilities
- Operability analysis from scatter diagram + motion criteria

References:
    DNV-RP-C205: Environmental Conditions and Environmental Loads
    Journée & Massie: Offshore Hydromechanics, Ch. 6
    PNA Vol III: Motions in Waves
"""

import math
from collections.abc import Mapping
from numbers import Real
from typing import Dict, List, Optional, Sequence

import numpy as np

from .wave_spectra import MIN_BAND_ENERGY_FRACTION, SpectrumBandError, WaveSpectra

_trapezoid = getattr(np, "trapezoid", None) or np.trapz

SPECTRUM_STEP_PER_PEAK = 0.01
"""Largest spectrum grid step in an operability check, as a fraction of the peak frequency."""


def compute_response_spectrum(
    rao_amplitudes: np.ndarray,
    wave_spectrum: np.ndarray,
) -> np.ndarray:
    """Compute response spectrum from RAO amplitudes and a wave spectrum.

    S_response(w) = |RAO(w)|^2 * S_wave(w)

    Args:
        rao_amplitudes: RAO amplitude array (dimensionless or m/m, deg/m).
            Complex transfer values are accepted; their magnitude is used.
        wave_spectrum: Wave spectral density array (m^2*s).

    Returns:
        Response spectral density array, same length as inputs.

    Raises:
        ValueError: If arrays have different lengths.
    """
    if len(rao_amplitudes) != len(wave_spectrum):
        raise ValueError(
            f"RAO and wave spectrum arrays must have same length "
            f"(got {len(rao_amplitudes)} and {len(wave_spectrum)})"
        )
    return np.abs(rao_amplitudes) ** 2 * wave_spectrum


def spectral_moments(
    frequencies: np.ndarray,
    spectrum: np.ndarray,
    orders: Optional[Sequence[int]] = None,
) -> Dict[int, float]:
    """Compute spectral moments of arbitrary order.

    m_n = integral( w^n * S(w) dw )

    Args:
        frequencies: Frequency array (rad/s).
        spectrum: Spectral density array (m^2*s or response units).
        orders: Moment orders to compute. Defaults to [0, 2, 4].

    Returns:
        Dictionary mapping order -> moment value.
    """
    if orders is None:
        orders = [0, 2, 4]


    result: Dict[int, float] = {}
    for n in orders:
        integrand = frequencies ** n * spectrum
        result[n] = float(_trapezoid(integrand, frequencies))
    return result


def significant_amplitude(m0: float) -> float:
    """Significant single-amplitude from zeroth spectral moment.

    s_{1/3} = 2 * sqrt(m0)

    This is the average of the highest 1/3 of amplitudes for a
    narrow-band Gaussian process (Rayleigh-distributed peaks).

    Args:
        m0: Zeroth spectral moment (variance of the process).

    Returns:
        Significant single-amplitude.

    Raises:
        ValueError: If m0 is negative.
    """
    if m0 < 0:
        raise ValueError("m0 must be non-negative")
    return 2.0 * math.sqrt(m0)


def motion_exceedance(m0: float, threshold: float) -> float:
    """Rayleigh exceedance probability for a motion amplitude.

    P(X > threshold) = exp( -threshold^2 / (2 * m0) )

    Assumes narrow-band Gaussian process with Rayleigh-distributed peaks.

    Args:
        m0: Zeroth spectral moment (variance).
        threshold: Motion amplitude threshold.

    Returns:
        Probability of exceeding threshold (0 to 1).

    Raises:
        ValueError: If m0 is not positive.
    """
    if m0 <= 0:
        raise ValueError("m0 must be positive for exceedance calculation")
    return math.exp(-(threshold ** 2) / (2.0 * m0))


def operability_analysis(
    rao_freqs: np.ndarray,
    rao_amplitudes: np.ndarray,
    scatter_diagram: List[Dict],
    criteria: Dict[str, float],
    spectrum_type: str = "jonswap",
    gamma: float = 3.3,
    *,
    min_band_energy_fraction: float = MIN_BAND_ENERGY_FRACTION,
) -> Dict:
    """Compute operability percentage from scatter diagram and motion criteria.

    For each sea state in the scatter diagram, generates a wave spectrum,
    computes the response spectrum, derives significant motion amplitude,
    and checks against the criteria.

    Args:
        rao_freqs: Strictly increasing frequency array for the RAO (rad/s).
            Spacing may be nonuniform: the wave spectrum is built on a uniform
            grid over the same band, fine enough for the spectral peak, and the response is integrated on the
            union of that grid and the RAO frequencies, with the RAO and the
            spectrum linearly interpolated by frequency.
        rao_amplitudes: RAO amplitude array at those frequencies.
        scatter_diagram: List of dicts, each with keys:
            - ``hs``: significant wave height (m)
            - ``tp``: peak period (s)
            - ``probability``: occurrence probability (0-1)
        criteria: Dict mapping the DOF of ``rao_amplitudes`` to its maximum
            allowable significant amplitude. Exactly one entry is required:
            the single RAO array cannot be checked against several DOF limits.
        spectrum_type: Wave spectrum type ('jonswap', 'pm', 'bretschneider').
        gamma: JONSWAP peakedness parameter.
        min_band_energy_fraction: Minimum share of a sea state's full-band m0
            that the RAO band must hold (passed to the spectrum; default 0.5 is
            a screening choice of this implementation, not from a standard).

    A sea state whose spectrum the RAO band cannot represent (the band misses
    its peak or holds less than ``min_band_energy_fraction`` of its m0; see
    :class:`SpectrumBandError`) is not rescaled and not evaluated. It is
    excluded from both the numerator and the denominator of
    ``operability_pct`` and is reported, with its probability, in
    ``not_evaluated_cells`` and ``not_evaluated_probability``. Such a cell is
    neither operable nor non-operable: ``operability_pct`` then applies to the
    evaluated probability only, and ``evaluation_status`` is ``"PARTIAL"``
    (or ``"NOT_EVALUATED"`` when no positive-probability cell was evaluated).

    Returns:
        Dictionary with:
            - ``operability_pct``: percentage of the *evaluated* probability
              that is operable; NaN when no positive-probability sea state was
              evaluated
            - ``sea_state_results``: per-sea-state breakdown; evaluated rows
              keep their keys unchanged, and a not-evaluated row additionally
              has ``status`` ``"NOT_EVALUATED"`` and a ``reason``, with
              ``operable`` / ``m0`` / ``significant_amplitude`` set to ``None``
            - ``evaluation_status``: ``"COMPLETE"``, ``"PARTIAL"`` or
              ``"NOT_EVALUATED"``
            - ``fully_evaluated``: True only when no probability was excluded
            - ``not_evaluated_cells``: list of ``(hs, tp)`` tuples not evaluated
            - ``not_evaluated_probability``: total probability of those cells
            - ``evaluated_probability``: total probability of evaluated cells
            - ``evaluated_probability_pct``: evaluated share of the total
              scatter-diagram probability (100 when the total is zero)

    Raises:
        ValueError: If any probability is negative, or if the RAO frequencies
            are not strictly increasing, do not match the amplitudes, or
            contain masked or nonfinite samples.
    """
    # Validate probabilities
    for entry in scatter_diagram:
        if entry["probability"] < 0:
            raise ValueError(
                f"Scatter diagram probability must be non-negative, "
                f"got {entry['probability']}"
            )

    if np.ma.is_masked(rao_freqs) or np.ma.is_masked(rao_amplitudes):
        raise ValueError("RAO frequencies and amplitudes must not contain masked samples")
    rao_freqs = np.asarray(rao_freqs, dtype=float)
    rao_amplitudes = np.asarray(rao_amplitudes)
    if rao_freqs.ndim != 1 or rao_freqs.shape != rao_amplitudes.shape:
        raise ValueError("RAO frequencies and amplitudes must be 1-D and equal length")
    if not np.all(np.isfinite(rao_freqs)) or not np.all(np.isfinite(rao_amplitudes)):
        raise ValueError("RAO frequencies and amplitudes must be finite")
    if rao_freqs.size < 2 or np.any(np.diff(rao_freqs) <= 0):
        raise ValueError("RAO frequencies must be strictly increasing")

    # HY-04: one RAO array is evaluated against exactly one criterion. Using
    # only the first of several criteria would drop the others silently.
    if not isinstance(criteria, Mapping) or len(criteria) != 1:
        raise ValueError(
            "criteria must hold exactly one DOF limit matching the supplied RAO; "
            f"got {criteria!r}. Evaluate each DOF with its own RAO."
        )
    criterion_value = next(iter(criteria.values()))
    if isinstance(criterion_value, bool) or not (
        isinstance(criterion_value, Real) and math.isfinite(criterion_value)
        and criterion_value > 0
    ):
        raise ValueError(
            f"criterion value must be a finite positive number, got {criterion_value!r}"
        )

    ws = WaveSpectra()

    operable_weight = 0.0
    total_weight = 0.0
    evaluated_weight = 0.0
    not_evaluated_weight = 0.0
    not_evaluated_cells = []
    sea_state_results = []

    for entry in scatter_diagram:
        hs = entry["hs"]
        tp = entry["tp"]
        prob = entry["probability"]
        total_weight += prob

        # Generate wave spectrum on the RAO frequency grid
        freq_min = float(rao_freqs[0])
        freq_max = float(rao_freqs[-1])
        # The sea state sets the resolution: a step of at most 1% of the peak
        # frequency resolves the spectrum whatever the number of RAO samples.
        step = SPECTRUM_STEP_PER_PEAK * 2.0 * math.pi / tp
        n_points = max(len(rao_freqs), math.ceil((freq_max - freq_min) / step) + 1)

        if spectrum_type == "jonswap":
            generate = ws.jonswap
            extra = {"gamma": gamma}
        elif spectrum_type == "pm":
            generate = ws.pierson_moskowitz
            extra = {}
        elif spectrum_type == "bretschneider":
            generate = ws.bretschneider
            extra = {}
        else:
            raise ValueError(f"Unknown spectrum type: {spectrum_type}")
        try:
            omega, S_wave = generate(
                hs=hs, tp=tp, **extra,
                freq_min=freq_min, freq_max=freq_max, n_points=n_points,
                min_band_energy_fraction=min_band_energy_fraction,
            )
        except SpectrumBandError as exc:
            # The RAO band cannot represent this sea state; rescaling it would
            # misplace its energy. Mark the cell not evaluated rather than
            # aborting the scatter diagram or counting the cell either way.
            not_evaluated_weight += prob
            not_evaluated_cells.append((hs, tp))
            sea_state_results.append({
                "hs": hs,
                "tp": tp,
                "probability": prob,
                "m0": None,
                "significant_amplitude": None,
                "operable": None,
                "status": "NOT_EVALUATED",
                "reason": str(exc),
            })
            continue
        evaluated_weight += prob

        # The spectrum grid is uniform over the RAO band; the RAO may be
        # nonuniform. Integrate on the union of both grids so every supplied
        # RAO node is kept, with both factors of |H(w)|^2 * S(w) linearly
        # interpolated to the same w.
        grid = np.union1d(omega, rao_freqs)
        rao_on_grid = np.interp(grid, rao_freqs, rao_amplitudes)
        S_on_grid = np.interp(grid, omega, S_wave)
        rao_mid = (rao_on_grid[:-1] + rao_on_grid[1:]) / 2.0
        S_mid = (S_on_grid[:-1] + S_on_grid[1:]) / 2.0

        # |H(w)|^2 * S(w) is cubic between nodes, so Simpson's rule on each
        # interval integrates it exactly. The trapezoid rule overestimates m0
        # for a narrow resonance.
        S_resp = compute_response_spectrum(rao_on_grid, S_on_grid)
        S_resp_mid = compute_response_spectrum(rao_mid, S_mid)
        m0 = float(np.sum(
            np.diff(grid) / 6.0 * (S_resp[:-1] + 4.0 * S_resp_mid + S_resp[1:])))
        sig_amp = significant_amplitude(m0)

        is_operable = sig_amp <= criterion_value
        if is_operable:
            operable_weight += prob

        sea_state_results.append({
            "hs": hs,
            "tp": tp,
            "probability": prob,
            "m0": m0,
            "significant_amplitude": sig_amp,
            "operable": is_operable,
        })

    if evaluated_weight > 0:
        operability_pct = operable_weight / evaluated_weight * 100.0
    elif not_evaluated_weight > 0:
        # Every cell with probability was excluded: no operability exists.
        operability_pct = float("nan")
    else:
        operability_pct = 0.0  # empty or zero-probability scatter diagram

    if not_evaluated_cells:
        evaluation_status = (
            "NOT_EVALUATED" if evaluated_weight == 0 and not_evaluated_weight > 0
            else "PARTIAL"
        )
    else:
        evaluation_status = "COMPLETE"
    evaluated_probability_pct = (
        evaluated_weight / total_weight * 100.0 if total_weight > 0 else 100.0
    )

    return {
        "operability_pct": operability_pct,
        "sea_state_results": sea_state_results,
        "evaluation_status": evaluation_status,
        "fully_evaluated": evaluation_status == "COMPLETE",
        "not_evaluated_cells": not_evaluated_cells,
        "not_evaluated_probability": not_evaluated_weight,
        "evaluated_probability": evaluated_weight,
        "evaluated_probability_pct": evaluated_probability_pct,
    }
