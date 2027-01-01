"""Sea-state scatter diagram fatigue analysis (DNV-RP-C203 Appendix C/D).

Computes cumulative fatigue damage by iterating over a scatter diagram
of sea states, computing spectral fatigue damage for each using existing
frequency domain methods (Dirlik, Tovo-Benasciutti), and summing per
Miner's rule.

The module orchestrates existing infrastructure:
- frequency_domain.py  -- spectral damage rate per sea state
- sn_curves.py         -- S-N curve definitions
- hydrodynamics/wave_spectra.py -- JONSWAP/PM spectra (optional)
"""

from __future__ import annotations

import math
from dataclasses import dataclass
from typing import Callable, Literal, Sequence

import numpy as np

from digitalmodel.common.validate import finite_values, non_negative, non_negative_values, positive
from digitalmodel.spectral_fatigue._occurrence import occurrence_weight

from .frequency_domain import (
    DirlikMethod,
    NarrowBandMethod,
    TovoBenasciuttiMethod,
    FrequencyDomainResult,
)
from .sn_curves import SNCurveBase

_TOTAL_EPSILON = 1e-12  # Floating-point allowance at the 1e-3 rounding boundary.

# ---------------------------------------------------------------------------
# Data classes
# ---------------------------------------------------------------------------


@dataclass
class SeaStateEntry:
    """Single row of a scatter diagram.

    Parameters
    ----------
    hs_m : float
        Significant wave height (m).  Zero is valid (calm sea).
    tp_s : float
        Peak spectral period (s).  Must be > 0.
    probability : float
        Fractional probability of occurrence (0-1). May be omitted for a
        single-state scatter diagram, in which case it is 1.
    duration_hours : float
        Explicit duration in hours.  If 0 the duration is derived from
        ``design_life * probability`` during analysis.
    """

    hs_m: float
    tp_s: float
    probability: float | None = None
    duration_hours: float = 0.0


@dataclass
class ScatterFatigueResult:
    """Result container for scatter diagram fatigue analysis.

    Attributes
    ----------
    total_damage : float
        Cumulative Miner's-rule damage over all sea states.
    fatigue_life_years : float
        ``design_life_years / total_damage``.  ``inf`` when damage is zero.
    per_sea_state : list[dict]
        Per-sea-state breakdown with keys ``hs``, ``tp``, ``probability``,
        ``damage``, ``damage_fraction``.
    method : str
        Spectral method name (e.g. ``"dirlik"``).
    n_sea_states : int
        Number of entries in the scatter table.
    design_life_years : float
        Design life used for the analysis.
    """

    total_damage: float
    fatigue_life_years: float
    per_sea_state: list[dict]
    method: str
    n_sea_states: int
    design_life_years: float


# ---------------------------------------------------------------------------
# Method registry
# ---------------------------------------------------------------------------

_METHOD_MAP = {
    "dirlik": DirlikMethod,
    "tovo-benasciutti": TovoBenasciuttiMethod,
    "narrow_band": NarrowBandMethod,
}


# ---------------------------------------------------------------------------
# Main public function
# ---------------------------------------------------------------------------


def scatter_fatigue_damage(
    scatter_table: Sequence[SeaStateEntry],
    stress_transfer_function: Callable[[np.ndarray], np.ndarray] | np.ndarray,
    sn_curve: SNCurveBase,
    frequencies: np.ndarray,
    method: Literal["dirlik", "tovo-benasciutti", "narrow_band"] = "dirlik",
    design_life_years: float = 25.0,
    wave_spectrum_func: Callable | None = None,
) -> ScatterFatigueResult:
    """Compute fatigue damage from a sea-state scatter diagram.

    For each sea state the function:
    1. Generates the wave spectrum S_wave(f) via *wave_spectrum_func*.
    2. Computes the response PSD:  S_resp(f) = |H(f)|^2 * S_wave(f).
    3. Feeds S_resp into the chosen spectral method to obtain damage rate.
    4. Multiplies damage rate by the sea-state duration (probability *
       design life).

    Total damage is the sum over all sea states (Miner's rule).

    Parameters
    ----------
    scatter_table : sequence of SeaStateEntry
        Complete scatter diagram. Each probability must be finite and in
        [0, 1], and the probabilities must sum to 1.0 +/- 1e-3.
    stress_transfer_function : callable or ndarray
        Stress RAO.  If callable, ``H(f)`` returns complex or real
        amplitudes at each frequency. Arrays supply real or complex
        amplitudes on *frequencies*. Both paths use the squared magnitude.
    sn_curve : SNCurveBase
        S-N curve used for damage evaluation.
    frequencies : ndarray
        Frequency vector in **Hz**.
    method : str
        Spectral fatigue method (``"dirlik"``, ``"tovo-benasciutti"``,
        ``"narrow_band"``).
    design_life_years : float
        Service life in years (default 25).
    wave_spectrum_func : callable or None
        ``wave_spectrum_func(f_hz, hs, tp) -> S(f)`` returning the
        one-sided wave PSD in **m^2/Hz** on the *frequencies* grid.
        If *None*, tries to use ``hydrodynamics.wave_spectra.WaveSpectra``
        JONSWAP.

    Returns
    -------
    ScatterFatigueResult

    Raises
    ------
    ValueError
        If a probability or the probability total is invalid, or method is unknown.
    """

    # --- validate inputs ---------------------------------------------------
    if method not in _METHOD_MAP:
        raise ValueError(
            f"Unknown method '{method}'. Choose from {list(_METHOD_MAP.keys())}."
        )

    probabilities = []
    for entry in scatter_table:
        probability = entry.probability
        if probability is None:
            if len(scatter_table) != 1:
                raise ValueError("Probability is required for each row of a multi-state scatter")
            probability = 1.0
        probabilities.append(occurrence_weight(probability, "Probability"))
    prob_sum = math.fsum(probabilities)
    if abs(prob_sum - 1.0) > 1e-3 + _TOTAL_EPSILON:
        raise ValueError(
            f"Probabilities must sum to 1.0 (+/- 1e-3), got {prob_sum:.6f}."
        )

    frequencies = non_negative_values("frequencies", frequencies)
    if frequencies.ndim != 1 or frequencies.size < 2 or np.any(np.diff(frequencies) <= 0):
        raise ValueError("frequencies must be strictly increasing with at least two bins")

    # Resolve wave spectrum function
    spectrum_func = _resolve_wave_spectrum_func(wave_spectrum_func)

    # Build transfer function squared
    h_squared = _transfer_function_squared(stress_transfer_function, frequencies)

    positive("design_life_years", design_life_years)
    for entry in scatter_table:
        non_negative("hs_m", entry.hs_m)
        try:
            positive("tp_s", entry.tp_s)
        except TypeError as exc:
            raise ValueError(str(exc)) from exc
        non_negative("duration_hours", entry.duration_hours)

    # Constants
    design_life_seconds = design_life_years * 365.25 * 24 * 3600.0
    analyzer = _METHOD_MAP[method]()

    # --- per-sea-state loop ------------------------------------------------
    per_state: list[dict] = []
    total_damage = 0.0

    for entry, probability in zip(scatter_table, probabilities):
        # Duration for this sea state
        if entry.duration_hours > 0:
            duration_s = entry.duration_hours * 3600.0
        else:
            duration_s = design_life_seconds * probability

        # Handle calm sea (Hs == 0) -> zero PSD -> zero damage
        if entry.hs_m == 0.0:
            per_state.append(
                {
                    "hs": entry.hs_m,
                    "tp": entry.tp_s,
                    "probability": probability,
                    "damage": 0.0,
                    "damage_fraction": 0.0,
                }
            )
            continue

        # Wave PSD at each frequency
        wave_psd = spectrum_func(frequencies, entry.hs_m, entry.tp_s)
        wave_psd = non_negative_values("wave_psd", wave_psd)
        if wave_psd.shape != frequencies.shape:
            raise ValueError("wave_psd must match frequencies")

        # Response PSD
        response_psd = h_squared * wave_psd

        # If response is all zeros, skip expensive spectral calc
        if np.all(response_psd == 0):
            per_state.append(
                {
                    "hs": entry.hs_m,
                    "tp": entry.tp_s,
                    "probability": probability,
                    "damage": 0.0,
                    "damage_fraction": 0.0,
                }
            )
            continue

        # Spectral damage rate (damage per second)
        fd_result: FrequencyDomainResult = analyzer.calculate_damage_rate(
            frequencies, response_psd, sn_curve
        )

        state_damage = fd_result.damage_rate * duration_s
        total_damage += state_damage

        per_state.append(
            {
                "hs": entry.hs_m,
                "tp": entry.tp_s,
                "probability": probability,
                "damage": state_damage,
                "damage_fraction": 0.0,  # filled after loop
            }
        )

    # --- post-process fractions --------------------------------------------
    if total_damage > 0:
        for entry_dict in per_state:
            entry_dict["damage_fraction"] = entry_dict["damage"] / total_damage

    fatigue_life = (
        design_life_years / total_damage if total_damage > 0 else float("inf")
    )

    return ScatterFatigueResult(
        total_damage=total_damage,
        fatigue_life_years=fatigue_life,
        per_sea_state=per_state,
        method=method,
        n_sea_states=len(scatter_table),
        design_life_years=design_life_years,
    )


# ---------------------------------------------------------------------------
# Internal helpers
# ---------------------------------------------------------------------------


def _transfer_function_squared(
    tf: Callable[[np.ndarray], np.ndarray] | np.ndarray,
    frequencies: np.ndarray,
) -> np.ndarray:
    """Return |H(f)|^2 array from callable or array transfer function."""
    values = tf(frequencies) if callable(tf) else tf
    if isinstance(values, (list, tuple)):
        # Do not promote a boolean cell to complex before checking it.
        values = [abs(v) if isinstance(v, (complex, np.complexfloating)) else v for v in values]
    elif np.iscomplexobj(values):
        values = np.abs(values)
    amplitude = finite_values("transfer_function", values)
    if amplitude.shape != frequencies.shape and not (callable(tf) and amplitude.ndim == 0):
        raise ValueError(
            f"Transfer function array shape {amplitude.shape} does not "
            f"match frequencies shape {frequencies.shape}."
        )
    # Promote integer amplitudes before squaring to avoid modular overflow.
    return amplitude ** 2


def _resolve_wave_spectrum_func(
    user_func: Callable | None,
) -> Callable:
    """Return a ``(f_hz, hs, tp) -> S(f)`` callable.

    If *user_func* is provided it is returned directly.  Otherwise the
    hydrodynamics JONSWAP implementation is wrapped to convert from
    angular frequency to Hz.
    """
    if user_func is not None:
        return user_func

    try:
        # Spectrum normalisation (#9110): band, m0 = Hs^2/16 on the sampled grid.
        from ...hydrodynamics.wave_spectra import WaveSpectra
    except ImportError as exc:
        raise ImportError(
            "No wave_spectrum_func provided and "
            "digitalmodel.hydrodynamics.wave_spectra is not available. "
            "Either pass wave_spectrum_func or install the hydrodynamics "
            "sub-package."
        ) from exc

    ws = WaveSpectra()

    def _jonswap_wrapper(f_hz: np.ndarray, hs: float, tp: float) -> np.ndarray:
        """JONSWAP wrapper converting angular-frequency output to Hz."""
        omega = 2 * np.pi * f_hz
        omega_arr, s_omega = ws.jonswap(
            hs=hs,
            tp=tp,
            gamma=3.3,
            freq_min=float(omega.min()),
            freq_max=float(omega.max()),
            n_points=len(f_hz),
        )
        # Interpolate onto the exact omega grid requested
        s_interp = np.interp(omega, omega_arr, s_omega)
        # Convert density from per-rad/s to per-Hz:  S(f) = 2*pi * S(omega)
        return s_interp * 2 * np.pi

    return _jonswap_wrapper
