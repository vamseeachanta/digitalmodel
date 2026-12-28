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
from dataclasses import dataclass, field
from typing import Dict, List, Optional, Sequence

import numpy as np

from digitalmodel.common.limits import within_limit

from .wave_spectra import SpectrumBandCoverageError, WaveSpectra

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
        ValueError: If arrays have different lengths, an RAO value is not
            finite, or a spectral ordinate is negative or not finite.
    """
    if len(rao_amplitudes) != len(wave_spectrum):
        raise ValueError(
            f"RAO and wave spectrum arrays must have same length "
            f"(got {len(rao_amplitudes)} and {len(wave_spectrum)})"
        )
    # RAO amplitudes are signed or complex transfer values (magnitude used);
    # a spectral density is nonnegative (#5364).
    if not np.all(np.isfinite(rao_amplitudes)):
        raise ValueError(
            "rao_amplitudes must be finite; a non-finite RAO gives a "
            "non-finite response moment"
        )
    wave = np.asarray(wave_spectrum, dtype=float)
    if not np.all(np.isfinite(wave)) or np.any(wave < 0.0):
        raise ValueError("wave_spectrum must be finite and >= 0 at every frequency")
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
        ValueError: If m0 is not finite and positive, or threshold is
            negative or not finite.
    """
    if not (math.isfinite(m0) and m0 > 0):
        raise ValueError(f"m0 must be finite and positive for exceedance calculation, got {m0!r}")
    if not (math.isfinite(threshold) and threshold >= 0):
        raise ValueError(f"threshold must be a finite amplitude >= 0, got {threshold!r}")
    return math.exp(-(threshold ** 2) / (2.0 * m0))


def _band_wave_spectrum(
    ws: WaveSpectra,
    spectrum_type: str,
    hs: float,
    tp: float,
    gamma: float,
    rao_freqs: np.ndarray,
):
    """Wave spectrum on a uniform grid over the RAO band, renormalised to Hs.

    The sea state sets the resolution: a step of at most
    ``SPECTRUM_STEP_PER_PEAK`` of the peak frequency resolves the spectrum
    whatever the number of RAO samples. Raises ``SpectrumBandCoverageError``
    when the band misses the spectral peak or most of its energy.
    """
    freq_min = float(rao_freqs[0])
    freq_max = float(rao_freqs[-1])
    step = SPECTRUM_STEP_PER_PEAK * 2.0 * math.pi / tp
    n_points = max(len(rao_freqs), math.ceil((freq_max - freq_min) / step) + 1)
    band = dict(freq_min=freq_min, freq_max=freq_max, n_points=n_points)
    if spectrum_type == "jonswap":
        return ws.jonswap(hs=hs, tp=tp, gamma=gamma, **band)
    if spectrum_type == "pm":
        return ws.pierson_moskowitz(hs=hs, tp=tp, **band)
    if spectrum_type == "bretschneider":
        return ws.bretschneider(hs=hs, tp=tp, **band)
    raise ValueError(f"Unknown spectrum type: {spectrum_type}")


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
    not_evaluated_weight = 0.0
    sea_state_results = []

    for entry in scatter_diagram:
        hs = entry["hs"]
        tp = entry["tp"]
        prob = entry["probability"]
        total_weight += prob

        try:
            omega, S_wave = _band_wave_spectrum(
                ws, spectrum_type, hs, tp, gamma, rao_freqs)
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

    if total_weight > 0:
        operability_pct = operable_weight / total_weight * 100.0
        operability_upper_pct = (
            (operable_weight + not_evaluated_weight) / total_weight * 100.0
        )
        not_evaluated_pct = not_evaluated_weight / total_weight * 100.0
    else:
        operability_pct = operability_upper_pct = not_evaluated_pct = 0.0

    return {
        "operability_pct": operability_pct,
        "operability_upper_pct": operability_upper_pct,
        "not_evaluated_probability": not_evaluated_weight,
        "not_evaluated_pct": not_evaluated_pct,
        "sea_state_results": sea_state_results,
    }


# ---------------------------------------------------------------------------
# 6-DOF analysis object (#1771)
# ---------------------------------------------------------------------------

DOF_NAMES = ("surge", "sway", "heave", "roll", "pitch", "yaw")
"""Rigid-body modes accepted as RAO keys, in the usual 1-6 order."""

_SPECTRUM_TYPES = ("jonswap", "pm", "bretschneider")


@dataclass(frozen=True)
class SeaState:
    """One short-term sea state: Hs (m), Tp (s) and the spectrum shape.

    ``gamma`` is used only by the JONSWAP shape; ``WaveSpectra`` checks its range.
    """

    hs: float
    tp: float
    spectrum_type: str = "jonswap"
    gamma: float = 3.3

    def __post_init__(self) -> None:
        if not (math.isfinite(self.hs) and self.hs >= 0.0):
            raise ValueError(f"hs must be finite and >= 0, got {self.hs!r}")
        if not (math.isfinite(self.tp) and self.tp > 0.0):
            raise ValueError(f"tp must be finite and positive, got {self.tp!r}")
        if self.spectrum_type not in _SPECTRUM_TYPES:
            raise ValueError(
                f"unknown spectrum type {self.spectrum_type!r}; "
                f"expected one of {_SPECTRUM_TYPES}"
            )


@dataclass(frozen=True)
class DofResponse:
    """Spectral statistics of one DOF in one sea state.

    Units follow the RAO: m for translations, deg (or rad) for rotations.
    ``zero_crossing_period`` is None when the response has no energy.
    """

    dof: str
    m0: float
    m2: float
    significant_amplitude: float
    zero_crossing_period: Optional[float]


@dataclass(frozen=True)
class MotionResponse:
    sea_state: SeaState
    dofs: Dict[str, DofResponse]


@dataclass(frozen=True)
class DofExtreme:
    """Most probable maximum of one DOF over an exposure.

    ``n_cycles`` and ``zero_crossing_period`` are None when the response has
    no energy; the maximum is then 0.
    """

    dof: str
    m0: float
    zero_crossing_period: Optional[float]
    n_cycles: Optional[float]
    most_probable_maximum: float


@dataclass(frozen=True)
class MotionExtreme:
    sea_state: SeaState
    exposure_hours: float
    dofs: Dict[str, DofExtreme]


@dataclass(frozen=True)
class OperabilityResult:
    """Combined operability: a sea state is operable only if every limited DOF is.

    ``operability_pct`` counts not-evaluated sea states as not operable (lower
    bound); ``operability_upper_pct`` counts them as operable. ``per_dof``
    holds the ``operability_analysis`` result of each limited DOF.
    """

    operability_pct: float
    operability_upper_pct: float
    not_evaluated_pct: float
    per_dof: Dict[str, Dict]
    sea_state_results: List[Dict] = field(default_factory=list)


class SeakeepingAnalysis:
    """Frequency-domain 6-DOF motion statistics from RAOs and a wave spectrum.

    Each DOF is treated as an independent linear response,
    S_x(w) = |RAO(w)|**2 * S_wave(w), with long-crested waves from one heading
    (the heading of the supplied RAOs). Coupling enters only through the RAOs
    themselves; no cross-spectra or combined point motions are computed.

    The wave spectrum is built on the RAO band and renormalised to Hs over that
    band (``WaveSpectra``), so the RAO band shall cover the spectral peak and
    most of the energy; otherwise the sea state is refused (or, in
    ``operability``, marked not evaluated). Moments of order two depend on the
    upper cutoff of the RAO band (see ``wave_spectra.default_frequency_grid``),
    so ``zero_crossing_period`` and extremes are only as good as that band.

    Args:
        frequencies: strictly increasing RAO frequencies (rad/s).
        raos: mapping of DOF name (``DOF_NAMES``) to RAO amplitude at those
            frequencies. Complex transfer values are accepted; their magnitude
            is used.
    """

    def __init__(self, frequencies, raos: Mapping[str, np.ndarray]) -> None:
        # np.asarray drops a NumPy mask, which would expose placeholder values
        # as valid samples; refuse masked input before converting.
        if np.ma.is_masked(frequencies):
            raise ValueError("frequencies must not contain masked samples")
        freqs = np.asarray(frequencies, dtype=float)
        if freqs.ndim != 1 or freqs.size < 2:
            raise ValueError("frequencies must be a 1-D array of at least two values")
        if not np.all(np.isfinite(freqs)) or np.any(np.diff(freqs) <= 0.0):
            raise ValueError("frequencies must be finite and strictly increasing")
        if not isinstance(raos, Mapping) or not raos:
            raise ValueError("raos must map at least one DOF name to an RAO array")
        table: Dict[str, np.ndarray] = {}
        for dof, values in raos.items():
            if dof not in DOF_NAMES:
                raise ValueError(f"unknown DOF {dof!r}; expected one of {DOF_NAMES}")
            if np.ma.is_masked(values):
                raise ValueError(f"RAO for {dof} must not contain masked samples")
            arr = np.asarray(values)
            if arr.shape != freqs.shape:
                raise ValueError(
                    f"RAO for {dof} has length {arr.size}, frequencies have {freqs.size}"
                )
            if not np.all(np.isfinite(arr)):
                raise ValueError(f"RAO for {dof} must be finite")
            table[dof] = np.abs(arr).astype(float)
        self.frequencies = freqs
        self.raos = table
        self._ws = WaveSpectra()

    # -- internals ---------------------------------------------------------

    def _wave(self, sea_state: SeaState):
        return _band_wave_spectrum(
            self._ws, sea_state.spectrum_type, sea_state.hs, sea_state.tp,
            sea_state.gamma, self.frequencies,
        )

    def _grid(self, sea_state: SeaState):
        """Union of the spectrum grid and the RAO nodes, with S on that grid."""
        omega, s_wave = self._wave(sea_state)
        grid = np.union1d(omega, self.frequencies)
        return grid, omega, s_wave

    def _moments(self, sea_state: SeaState, dof: str, grid, omega, s_wave):
        """m0 and m2 by Simpson's rule per interval of piecewise-linear RAO and S.

        Matches the integration used by ``operability_analysis`` for m0.
        """
        rao = np.interp(grid, self.frequencies, self.raos[dof])
        s = np.interp(grid, omega, s_wave)
        mid_w = (grid[:-1] + grid[1:]) / 2.0
        rao_mid = (rao[:-1] + rao[1:]) / 2.0
        s_mid = (s[:-1] + s[1:]) / 2.0
        resp = compute_response_spectrum(rao, s)
        resp_mid = compute_response_spectrum(rao_mid, s_mid)
        h = np.diff(grid) / 6.0
        out = {}
        for n in (0, 2):
            f = grid**n * resp
            f_mid = mid_w**n * resp_mid
            out[n] = float(np.sum(h * (f[:-1] + 4.0 * f_mid + f[1:])))
        return out[0], out[2]

    # -- public API ----------------------------------------------------------

    def motion_spectra(self, sea_state: SeaState) -> Dict[str, np.ndarray]:
        """Response spectral density of each DOF on the integration grid.

        Returns a dict with ``frequencies`` (rad/s) and one array per DOF, in
        RAO units squared times s.
        """
        grid, omega, s_wave = self._grid(sea_state)
        s = np.interp(grid, omega, s_wave)
        result: Dict[str, np.ndarray] = {"frequencies": grid}
        for dof, rao in self.raos.items():
            result[dof] = compute_response_spectrum(
                np.interp(grid, self.frequencies, rao), s)
        return result

    def motion_response(self, sea_state: SeaState) -> MotionResponse:
        """m0, m2, significant single amplitude 2*sqrt(m0) and Tz per DOF."""
        grid, omega, s_wave = self._grid(sea_state)
        dofs: Dict[str, DofResponse] = {}
        for dof in self.raos:
            m0, m2 = self._moments(sea_state, dof, grid, omega, s_wave)
            tz = 2.0 * math.pi * math.sqrt(m0 / m2) if m0 > 0.0 and m2 > 0.0 else None
            dofs[dof] = DofResponse(
                dof=dof, m0=m0, m2=m2,
                significant_amplitude=significant_amplitude(m0),
                zero_crossing_period=tz,
            )
        return MotionResponse(sea_state=sea_state, dofs=dofs)

    def extreme_motion(self, sea_state: SeaState, exposure_hours: float) -> MotionExtreme:
        """Most probable maximum single amplitude over an exposure time.

        Peaks are taken as Rayleigh distributed with P(A > a) =
        exp(-a**2 / (2 m0)) (the narrow-band assumption of
        ``motion_exceedance``), and the number of cycles as
        N = exposure / Tz with Tz = 2 pi sqrt(m0 / m2). The most probable
        maximum is the amplitude exceeded once in N cycles, N P(A > a) = 1,
        which gives a = sqrt(2 m0 ln N). For a broad-band response the peak
        distribution departs from Rayleigh, and this value is approximate.

        Raises:
            ValueError: if the exposure is not finite and positive, or is
                shorter than one zero-crossing period of a DOF.
        """
        if not (isinstance(exposure_hours, Real) and math.isfinite(exposure_hours)
                and exposure_hours > 0.0):
            raise ValueError(
                f"exposure_hours must be finite and positive, got {exposure_hours!r}")
        response = self.motion_response(sea_state)
        exposure_s = float(exposure_hours) * 3600.0
        dofs: Dict[str, DofExtreme] = {}
        for dof, rec in response.dofs.items():
            if rec.zero_crossing_period is None:
                dofs[dof] = DofExtreme(dof, rec.m0, None, None, 0.0)
                continue
            n = exposure_s / rec.zero_crossing_period
            if n <= 1.0:
                raise ValueError(
                    f"exposure of {exposure_hours} h is not longer than one cycle "
                    f"(Tz = {rec.zero_crossing_period:.4g} s) for {dof}"
                )
            dofs[dof] = DofExtreme(
                dof=dof, m0=rec.m0, zero_crossing_period=rec.zero_crossing_period,
                n_cycles=n, most_probable_maximum=math.sqrt(2.0 * rec.m0 * math.log(n)),
            )
        return MotionExtreme(sea_state=sea_state, exposure_hours=float(exposure_hours),
                             dofs=dofs)

    def operability(
        self,
        limit_table: Mapping[str, float],
        scatter_diagram: List[Dict],
        spectrum_type: str = "jonswap",
        gamma: float = 3.3,
    ) -> OperabilityResult:
        """Operability over a scatter diagram against per-DOF amplitude limits.

        Each limited DOF is evaluated with ``operability_analysis`` (significant
        single amplitude against its limit). A sea state is operable when every
        limited DOF is operable, not evaluated when any DOF is not evaluated,
        and otherwise not operable; ``governing_dofs`` lists the DOFs that
        exceed their limit.
        """
        if not isinstance(limit_table, Mapping) or not limit_table:
            raise ValueError("limit_table must hold at least one DOF limit")
        missing = [dof for dof in limit_table if dof not in self.raos]
        if missing:
            raise ValueError(f"no RAO supplied for limited DOF(s) {missing}")

        per_dof = {
            dof: operability_analysis(
                self.frequencies, self.raos[dof], scatter_diagram, {dof: limit},
                spectrum_type=spectrum_type, gamma=gamma,
            )
            for dof, limit in limit_table.items()
        }

        operable_w = not_eval_w = total_w = 0.0
        rows: List[Dict] = []
        for i, entry in enumerate(scatter_diagram):
            prob = entry["probability"]
            total_w += prob
            states = {dof: per_dof[dof]["sea_state_results"][i] for dof in limit_table}
            if any(r["operable"] is None for r in states.values()):
                operable = None
                not_eval_w += prob
            else:
                operable = all(r["operable"] for r in states.values())
                if operable:
                    operable_w += prob
            rows.append({
                "hs": entry["hs"],
                "tp": entry["tp"],
                "probability": prob,
                "operable": operable,
                "governing_dofs": [d for d, r in states.items() if r["operable"] is False],
                "significant_amplitudes": {
                    d: r["significant_amplitude"] for d, r in states.items()},
            })

        if total_w > 0.0:
            pct = operable_w / total_w * 100.0
            upper = (operable_w + not_eval_w) / total_w * 100.0
            not_eval = not_eval_w / total_w * 100.0
        else:
            pct = upper = not_eval = 0.0
        return OperabilityResult(
            operability_pct=pct, operability_upper_pct=upper,
            not_evaluated_pct=not_eval, per_dof=per_dof, sea_state_results=rows,
        )
