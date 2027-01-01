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

from digitalmodel.common import validate
from digitalmodel.common.limits import within_limit

# Spectrum normalisation (#9110): band, m0 = Hs^2/16 on the sampled grid.
from .wave_spectra import SpectrumBandCoverageError, WaveSpectra

_trapezoid = getattr(np, "trapezoid", None) or np.trapz

SPECTRUM_STEP_PER_PEAK = 0.01
"""Largest spectrum grid step in an operability check, as a fraction of the peak frequency."""
MAX_SPECTRUM_REFINEMENTS = 11
"""Interval doublings allowed while m0 converges (2**11 = 2,048 times the start)."""


def _rao_values(values) -> np.ndarray:
    """Accept unmasked, finite real or complex RAOs and preserve phase."""
    name = "rao_amplitudes for response moment"
    if isinstance(values, Sequence):
        # Complex dtype inference can turn a masked sample into zero. Check
        # the original non-complex cells before NumPy combines the samples.
        validate.finite_values(name, [
            x for x in values if not isinstance(x, (complex, np.complexfloating))
        ])
    if not np.iscomplexobj(values):
        return validate.finite_values(name, values)
    samples = np.asanyarray(values)
    validate.finite_values(name, samples.real)
    validate.finite_values(name, samples.imag)
    return np.asarray(samples, dtype=complex)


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
        ValueError: If arrays have different lengths, an RAO value is not
            finite, or a spectral ordinate is negative or not finite.
    """
    amplitudes = _rao_values(rao_amplitudes)
    wave = validate.finite_values("wave_spectrum", wave_spectrum)
    if amplitudes.ndim != 1 or amplitudes.shape != wave.shape:
        raise ValueError("RAO and wave spectrum arrays must have same length and be 1-D")
    if np.any(wave < 0.0):
        raise ValueError("wave_spectrum must be finite and >= 0 at every frequency")
    return np.abs(amplitudes) ** 2 * wave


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
    frequencies = validate.finite_values("frequencies", frequencies)
    spectrum = validate.finite_values("spectrum", spectrum)
    if frequencies.ndim != 1 or frequencies.shape != spectrum.shape or frequencies.size < 2:
        raise ValueError("frequencies and spectrum need matching vectors of at least two samples")
    if np.any(np.diff(frequencies) <= 0) or np.any(spectrum < 0):
        raise ValueError("frequencies must increase strictly and spectrum must be nonnegative")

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
        ValueError: If m0 is not finite and positive, or threshold is
            negative or not finite.
    """
    if not (math.isfinite(m0) and m0 > 0):
        raise ValueError(f"m0 must be finite and positive for exceedance calculation, got {m0!r}")
    if not (math.isfinite(threshold) and threshold >= 0):
        raise ValueError(f"threshold must be a finite amplitude >= 0, got {threshold!r}")
    return math.exp(-(threshold ** 2) / (2.0 * m0))


def _response_variance(omega, S_wave, rao_freqs, rao_amplitudes):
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
    return float(np.sum(
        np.diff(grid) / 6.0 * (S_resp[:-1] + 4.0 * S_resp_mid + S_resp[1:])))


def operability_analysis(
    rao_freqs: np.ndarray,
    rao_amplitudes: np.ndarray,
    scatter_diagram: List[Dict],
    criteria: Dict[str, float],
    spectrum_type: str = "jonswap",
    gamma: float = 3.3,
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

    Returns:
        Dictionary with:
            - ``operability_pct``: probability-weighted percentage of sea
              states evaluated as operable. Sea states that are not evaluated
              count as not operable, so this is a lower bound.
            - ``operability_upper_pct``: the same with every not-evaluated
              sea state counted as operable (upper bound).
            - ``not_evaluated_probability``: summed probability of the sea
              states that were not evaluated, and ``not_evaluated_pct`` as a
              percentage of the total probability.
            - ``sea_state_results``: per-sea-state breakdown; a sea state the
              RAO band cannot support has ``operable``, ``m0`` and
              ``significant_amplitude`` set to None and a
              ``not_evaluated_reason``.

    A sea state whose spectrum the RAO frequency band cannot support (the
    band misses the spectral peak or holds less than
    ``wave_spectra.MIN_BAND_ENERGY_FRACTION`` of its energy) is not rescaled
    and is not evaluated; the other sea states are still evaluated (review
    finding 5 on HY-02).

    Raises:
        ValueError: If probabilities are outside [0, 1] or sum to zero, or if the RAO frequencies
            are not strictly increasing, do not match the amplitudes, or
            contain masked or nonfinite samples.
    """
    if np.ma.is_masked(rao_freqs) or np.ma.is_masked(rao_amplitudes):
        raise ValueError("RAO frequencies and amplitudes must not contain masked samples")
    rao_freqs = validate.finite_values("RAO frequencies", rao_freqs)
    rao_amplitudes = _rao_values(rao_amplitudes)
    if rao_freqs.ndim != 1 or rao_freqs.shape != rao_amplitudes.shape:
        raise ValueError("RAO frequencies and amplitudes must be 1-D and equal length")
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
    spectra = {"jonswap": ws.jonswap, "pm": ws.pierson_moskowitz,
               "bretschneider": ws.bretschneider}
    if spectrum_type not in spectra:
        raise ValueError(f"Unknown spectrum type: {spectrum_type}")
    spectrum = spectra[spectrum_type]
    options = {"gamma": gamma} if spectrum_type == "jonswap" else {}

    operable_weight = 0.0
    total_weight = 0.0
    not_evaluated_weight = 0.0
    sea_state_results = []

    for entry in scatter_diagram:
        hs = entry["hs"]
        try:
            tp = validate.positive("tp", entry["tp"])
            prob = validate.non_negative("probability", entry["probability"])
        except TypeError as exc:
            raise ValueError(str(exc)) from exc
        if prob > 1:
            raise ValueError("probability must be in [0, 1]")
        total_weight += prob

        freq_min, freq_max = float(rao_freqs[0]), float(rao_freqs[-1])
        step = SPECTRUM_STEP_PER_PEAK * 2.0 * math.pi / tp
        intervals = max(len(rao_freqs) - 1, math.ceil((freq_max - freq_min) / step))
        try:
            # Resolving the wave peak alone can miss steep spectral gradients
            # at a narrow response peak. Double the intervals until m0 settles
            # to 0.001 % relative, with up to MAX_SPECTRUM_REFINEMENTS
            # doublings. Linear interpolation of S converges at second order
            # (each doubling cuts the change about fourfold), so a far tail
            # can need more doublings than a response near its limit. If the
            # last doubling still moves m0 by more than that, the result is
            # kept only when the change in significant amplitude is at most
            # 1e-6 of the criterion, so it cannot alter the verdict.
            previous = None
            for _ in range(MAX_SPECTRUM_REFINEMENTS + 1):
                omega, S_wave = spectrum(
                    hs=hs, tp=tp, freq_min=freq_min, freq_max=freq_max,
                    n_points=intervals + 1, **options,
                )
                m0 = _response_variance(omega, S_wave, rao_freqs, rao_amplitudes)
                if previous is not None and math.isclose(m0, previous, rel_tol=1e-5):
                    break
                last_change = None if previous is None else abs(
                    significant_amplitude(m0) - significant_amplitude(previous))
                previous = m0
                intervals *= 2
            else:
                if last_change is None or last_change > 1e-6 * criterion_value:
                    raise ValueError(
                        f"Response variance did not converge for hs={hs}, tp={tp}")
        except SpectrumBandCoverageError as exc:
            not_evaluated_weight += prob
            sea_state_results.append({
                "hs": hs,
                "tp": tp,
                "probability": prob,
                "m0": None,
                "significant_amplitude": None,
                "operable": None,
                "not_evaluated_reason": str(exc),
            })
            continue

        sig_amp = significant_amplitude(m0)

        is_operable = within_limit(sig_amp, criterion_value)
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

    if total_weight <= 0:
        raise ValueError("total probability must be positive")
    operability_pct = operable_weight / total_weight * 100.0
    operability_upper_pct = (operable_weight + not_evaluated_weight) / total_weight * 100.0
    not_evaluated_pct = not_evaluated_weight / total_weight * 100.0

    return {
        "operability_pct": operability_pct,
        "operability_upper_pct": operability_upper_pct,
        "not_evaluated_probability": not_evaluated_weight,
        "not_evaluated_pct": not_evaluated_pct,
        "sea_state_results": sea_state_results,
    }
