# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""
ABOUTME: Wave spectrum library for OrcaWave motion response analysis.
Implements JONSWAP, Pierson-Moskowitz, Bretschneider, ISSC, Ochi-Hubble
(bimodal), and an explicitly synthetic two-peak heuristic.  Provides spectral moments and
period relationships (Tp, Tz, T01, T02).

Focused on OrcaWave workflows: spectrum discretisation for RAO-based
response computation and short-term statistics.

This module keeps analytic amplitudes by default (#9110). ``heuristic_two_peak``
and its deprecated alias ``torsethaugen`` first compute the trapezoidal m0 of
the unscaled sum on the sampled grid. They scale the sum to m0 = Hs^2/16
only if m0 > 1e-30 m^2. At or below that threshold they return it unchanged.

Truncation excludes energy, but numerical integration and approximate
normalisation can put sampled m0 above or below Hs^2/16.
``hydrodynamics.wave_spectra`` scales the band to Hs^2/16. For the
same spectral shape on the same grid, this multiplies m0, m2 and m4 by
k = (Hs^2/16) / m0 and preserves Tz, T01 and bandwidth. The ISSC implementations
use different shape coefficients. For Hs 4 m, Tp 10 s, gamma 3.3 on 21 points
from 0.2 to 1.2 rad/s, JONSWAP m0 is 0.94209 m^2 here and 1.0000 m^2 there
(k = 1.0615). On 400 points from 0.05 to 4.0 rad/s k = 0.9981
(tests/orcawave/test_spectral_conventions.py).
"""

from typing import Dict, List, Optional

import numpy as np
from pydantic import BaseModel, ConfigDict, Field, model_validator
import warnings

_trapezoid = getattr(np, "trapezoid", None) or np.trapz

# Default convention and exceptions for individual generators (#9110).
SPECTRUM_NORMALIZATION = "analytic"
BAND_NORMALIZED_GENERATORS = frozenset({"heuristic_two_peak", "torsethaugen"})


# ---------------------------------------------------------------------------
# Pydantic models
# ---------------------------------------------------------------------------


class SpectrumParameters(BaseModel):
    """Input parameters for a wave spectrum."""

    model_config = ConfigDict(allow_inf_nan=False)

    spectrum_type: str = Field(
        default="JONSWAP",
        description="Spectrum type: JONSWAP, PM, Bretschneider, ISSC, OchiHubble, HeuristicTwoPeak",
    )
    hs: float = Field(
        ...,
        description="Significant height in metres; first component for Ochi-Hubble",
        gt=0,
    )
    tp: float = Field(..., description="Peak period in seconds", gt=0)
    gamma: float = Field(
        default=3.3,
        gt=0,
        description="JONSWAP peak enhancement factor (typically 1.0-7.0)",
    )
    # Ochi-Hubble second mode
    hs2: Optional[float] = Field(
        default=None, description="Hs for swell component (Ochi-Hubble)"
    )
    tp2: Optional[float] = Field(
        default=None, description="Tp for swell component (Ochi-Hubble)"
    )
    lambda1: Optional[float] = Field(
        default=None, gt=0, description="Ochi-Hubble first shape"
    )
    lambda2: Optional[float] = Field(
        default=None, gt=0, description="Ochi-Hubble second shape"
    )

    @model_validator(mode="after")
    def explicit_components(self):
        if self.spectrum_type.upper().replace("-", "").replace("_", "") in (
            "OCHIHUBBLE",
            "OH",
        ):
            if any(
                v is None or v <= 0
                for v in (self.hs2, self.tp2, self.lambda1, self.lambda2)
            ):
                raise ValueError(
                    "Ochi-Hubble requires positive hs2, tp2, lambda1 and lambda2"
                )
        if not 1 <= self.gamma <= 7:
            warnings.warn(
                "JONSWAP gamma outside the usual range 1-7", UserWarning, stacklevel=2
            )
        return self


class SpectrumResult(BaseModel):
    """Discretised wave spectrum output."""

    model_config = ConfigDict(allow_inf_nan=False)

    frequencies: List[float] = Field(..., description="Frequency vector (rad/s)")
    spectral_density: List[float] = Field(
        ...,
        description="Spectral density S(omega) in m^2·s/rad",
    )
    hs_computed: float = Field(..., description="Hs from spectral integration")
    tp_computed: float = Field(..., description="Tp from peak of spectrum")
    tz: float = Field(..., description="Zero-crossing period T02")
    t01: float = Field(
        ...,
        description="Mean period T01 = 2*pi*m0/m1 (s), angular-frequency moments",
    )


class SpectralMoments(BaseModel):
    """Spectral moments m0 through m4."""

    model_config = ConfigDict(allow_inf_nan=False)

    m0: float
    m1: float
    m2: float
    m3: float
    m4: float


# ---------------------------------------------------------------------------
# Spectral moment helpers
# ---------------------------------------------------------------------------


def compute_spectral_moments(
    omega: np.ndarray,
    s_omega: np.ndarray,
    max_order: int = 4,
) -> SpectralMoments:
    """Compute spectral moments m_n = integral(omega^n * S(omega) d_omega).

    Args:
        omega: Frequency vector (rad/s).
        s_omega: Spectral density S(omega).
        max_order: Highest moment order.

    Returns:
        SpectralMoments with m0 through m4.
    """
    validate_spectral_grid(omega, s_omega)
    omega = np.asanyarray(omega, dtype=np.float64)
    s_omega = np.asanyarray(s_omega, dtype=np.float64)
    moments = {}
    for n in range(max_order + 1):
        moments[f"m{n}"] = float(_trapezoid(omega**n * s_omega, omega))
    return SpectralMoments(**moments)


def spectral_periods(moments: SpectralMoments) -> Dict[str, float]:
    """Derive characteristic periods from spectral moments.

    Args:
        moments: Spectral moments of S(omega) in angular frequency (rad/s).

    Returns:
        Dict with Tz = 2*pi*sqrt(m0/m2) (T02), T01 = 2*pi*m0/m1 and
        bandwidth parameter epsilon.
    """
    m0, m1, m2, m4 = moments.m0, moments.m1, moments.m2, moments.m4
    if min(m0, m1, m2, m4) <= 0:
        raise ValueError("Spectral periods require positive moments")
    tz = 2.0 * np.pi * np.sqrt(m0 / m2)
    t01 = 2.0 * np.pi * (m0 / m1)
    # Cancel the common energy scale before multiplying. A spectral line
    # can put the dimensionless ratio just above one through roundoff.
    ratio = (m2 / m0) * (m2 / m4)
    if ratio > 1.0 + 4 * np.finfo(float).eps:
        raise ValueError("Spectral moments require m2 squared <= m0 times m4")
    eps = np.sqrt(max(0.0, 1.0 - ratio))
    return {"Tz": float(tz), "T01": float(t01), "epsilon": float(eps)}


# ---------------------------------------------------------------------------
# Spectrum functions
# ---------------------------------------------------------------------------


def _require_positive_finite(name: str, value: float) -> None:
    """Raise ValueError naming ``name`` unless ``value`` is a positive finite scalar."""
    try:
        number = float(value)
    except (TypeError, ValueError):
        raise ValueError(
            f"{name} must be a positive finite number, got {value!r}"
        ) from None
    if not np.isfinite(number) or number <= 0:
        raise ValueError(f"{name} must be a positive finite number, got {value!r}")


def _require_frequency_grid(omega: np.ndarray) -> None:
    """Raise ValueError naming ``omega`` for nonfinite or negative frequencies.

    A zero frequency is allowed; spectra return zero density there.
    """
    if not np.all(np.isfinite(omega)):
        raise ValueError("omega must contain only finite frequencies (rad/s)")
    if np.any(omega < 0):
        raise ValueError("omega must not contain negative frequencies (rad/s)")


def pierson_moskowitz(
    omega: np.ndarray,
    hs: float,
    tp: float,
) -> np.ndarray:
    """Pierson-Moskowitz spectrum (fully developed sea).

    S(omega) = (5/16) * Hs^2 * omega_p^4 * omega^-5
               * exp(-5/4 * (omega_p/omega)^4)

    Args:
        omega: Frequency vector (rad/s).
        hs: Significant wave height (m).
        tp: Peak period (s).

    Returns:
        Spectral density array.

    Raises:
        ValueError: naming ``hs``, ``tp`` or ``omega`` when it is out of range.
    """
    _require_positive_finite("hs", hs)
    _require_positive_finite("tp", tp)
    omega = np.asanyarray(omega, dtype=float)
    _require_frequency_grid(omega)
    omega_p = 2.0 * np.pi / tp
    s = np.zeros_like(omega)
    mask = omega > 0
    s[mask] = (
        (5.0 / 16.0)
        * hs**2
        * omega_p**4
        * omega[mask] ** (-5)
        * np.exp(-1.25 * (omega_p / omega[mask]) ** 4)
    )
    return s


def jonswap(
    omega: np.ndarray,
    hs: float,
    tp: float,
    gamma: float = 3.3,
) -> np.ndarray:
    """JONSWAP spectrum (fetch-limited, North Sea).

    S_J(omega) = alpha_J * S_PM(omega) * gamma^b

    where b = exp(-0.5 * ((omega - omega_p) / (sigma * omega_p))^2)

    Args:
        omega: Frequency vector (rad/s).
        hs: Significant wave height (m).
        tp: Peak period (s).
        gamma: Peak enhancement factor (default 3.3).

    Returns:
        Spectral density array.

    Raises:
        ValueError: naming ``hs``, ``tp``, ``gamma`` or ``omega`` when it is
            out of range; ``gamma`` above exp(1/0.287) (about 32.6) is outside
            the positive domain of the analytic normaliser.

    Worked case (pinned in ``tests/orcawave/test_wave_spectrum.py``): Hs 4.0 m,
    Tp 10.0 s, gamma 3.3, 4,000 points from 0.05 to 4.0 rad/s, trapezoidal
    m0 = 1.0019 m^2 and Hm0 = 4.004 m (#5055).
    """
    try:
        gamma_value = float(gamma)
    except (TypeError, ValueError):
        raise ValueError(f"gamma must be positive and finite, got {gamma!r}") from None
    if not np.isfinite(gamma_value) or gamma_value <= 0:
        raise ValueError(f"gamma must be positive and finite, got {gamma!r}")
    omega = np.asanyarray(omega, dtype=float)
    s_pm = pierson_moskowitz(omega, hs, tp)  # validates hs, tp and omega
    omega_p = 2.0 * np.pi / tp

    sigma = np.where(omega <= omega_p, 0.07, 0.09)
    exponent = np.where(
        omega > 0,
        -0.5 * ((omega - omega_p) / (sigma * omega_p + 1e-30)) ** 2,
        0.0,
    )
    enhancement = gamma ** np.exp(exponent)

    # DNV-RP-C205 (2014) 3.5.5: approximate analytic normalizer.
    # Preserve this published shape, not a grid-dependent exact Hs rescaling.
    c_gamma = 1.0 - 0.287 * np.log(gamma)

    if c_gamma <= 0:
        raise ValueError(
            f"gamma {gamma!r} exceeds the positive domain of the analytic "
            "JONSWAP normalizer (gamma < exp(1/0.287))"
        )
    s_j = c_gamma * s_pm * enhancement

    return s_j


def bretschneider(
    omega: np.ndarray,
    hs: float,
    tp: float,
) -> np.ndarray:
    """Bretschneider (modified Pierson-Moskowitz) spectrum.

    Identical functional form to PM but parameterised by Hs and Tp.

    Args:
        omega: Frequency vector (rad/s).
        hs: Significant wave height (m).
        tp: Peak period (s).

    Returns:
        Spectral density array.
    """
    return pierson_moskowitz(omega, hs, tp)


def issc_spectrum(
    omega: np.ndarray,
    hs: float,
    tz: float,
) -> np.ndarray:
    """ISSC (modified Pierson-Moskowitz) spectrum parameterised by Tz.

    S(omega) = (Hs^2 / (4*pi)) * (2*pi/Tz)^4 * omega^-5
               * exp(-(1/pi) * (2*pi/Tz / omega)^4)

    Args:
        omega: Frequency vector (rad/s).
        hs: Significant wave height (m).
        tz: Zero-crossing period (s).

    Returns:
        Spectral density array.

    Raises:
        ValueError: naming ``hs``, ``tz`` or ``omega`` when it is out of range.
    """
    _require_positive_finite("hs", hs)
    _require_positive_finite("tz", tz)
    omega = np.asanyarray(omega, dtype=float)
    _require_frequency_grid(omega)
    omega_z = 2.0 * np.pi / tz
    s = np.zeros_like(omega)
    mask = omega > 0
    A = (hs**2 / (4.0 * np.pi)) * omega_z**4
    s[mask] = (
        A * omega[mask] ** (-5) * np.exp(-(1.0 / np.pi) * (omega_z / omega[mask]) ** 4)
    )
    return s


def ochi_hubble(
    omega: np.ndarray,
    hs1: float,
    tp1: float,
    gamma1: float,
    hs2: float,
    tp2: float,
    gamma2: float,
) -> np.ndarray:
    """Ochi-Hubble bimodal spectrum (combined wind-sea and swell).

    Each component is a modified Bretschneider::

        S_j(omega) = ((4*lam_j+1)/4 * omega_pj^4)^lam_j / (Gamma(lam_j))
                     * Hs_j^2 / 4 / omega^(4*lam_j+1)
                     * exp(-(4*lam_j+1)/4 * (omega_pj/omega)^4)

    where lam_j = gamma_j.

    Args:
        omega: Frequency vector (rad/s).
        hs1: Significant wave height, wind-sea (m).
        tp1: Peak period, wind-sea (s).
        gamma1: Shape factor, wind-sea.
        hs2: Significant wave height, swell (m).
        tp2: Peak period, swell (s).
        gamma2: Shape factor, swell.

    Returns:
        Total spectral density (sum of both components).

    Raises:
        ValueError: naming the input when a height is negative, a period or
            shape factor is not positive, or ``omega`` is out of range. A zero
            height turns that component off.
    """
    from scipy.special import gamma as gamma_func

    for name, value in (("hs1", hs1), ("hs2", hs2)):
        if not np.isfinite(value) or value < 0:
            raise ValueError(f"{name} must be finite and >= 0, got {value!r}")
    for name, value in (("tp1", tp1), ("gamma1", gamma1), ("tp2", tp2), ("gamma2", gamma2)):
        _require_positive_finite(name, value)
    omega = np.asanyarray(omega, dtype=float)
    _require_frequency_grid(omega)

    def _component(hs: float, tp: float, lam: float) -> np.ndarray:
        omega_p = 2.0 * np.pi / tp
        s = np.zeros_like(omega)
        mask = omega > 0
        q = (4.0 * lam + 1.0) / 4.0
        coeff = (q * omega_p**4) ** lam / gamma_func(lam) * (hs**2 / 4.0)
        s[mask] = (
            coeff
            * omega[mask] ** (-(4.0 * lam + 1.0))
            * np.exp(-q * (omega_p / omega[mask]) ** 4)
        )
        return s

    return _component(hs1, tp1, gamma1) + _component(hs2, tp2, gamma2)


def heuristic_two_peak(
    omega: np.ndarray,
    hs: float,
    tp: float,
) -> np.ndarray:
    """Synthetic two-peak heuristic, not the published Torsethaugen model.

    Uses a fixed 1 percent secondary variance before normalizing the sum.
    The empirical partition and 6.6*Hs**(1/3) threshold are unqualified choices;
    see docs/engineering-citations.md H1. Do not use as a named design spectrum.
    """
    # Heuristic partition threshold, not a fully developed sea relation.
    tp_f = 6.6 * hs ** (1.0 / 3.0)

    if tp <= tp_f:
        # Wind-sea dominated
        hs_w = hs
        tp_w = tp
        hs_s = 0.1 * hs  # small swell component
        tp_s = tp_f
    else:
        # Swell dominated
        hs_s = hs
        tp_s = tp
        hs_w = 0.1 * hs
        tp_w = tp_f

    s_wind = jonswap(omega, hs_w, tp_w, gamma=3.3)
    s_swell = jonswap(omega, hs_s, tp_s, gamma=1.0)

    s_total = s_wind + s_swell

    # Renormalize to target Hs
    m0 = _trapezoid(s_total, omega)
    target_m0 = hs**2 / 16.0
    if m0 > 1e-30:
        s_total *= target_m0 / m0

    return s_total


# ---------------------------------------------------------------------------
# High-level API
# ---------------------------------------------------------------------------


def generate_spectrum(
    params: SpectrumParameters,
    omega_min: float = 0.05,
    omega_max: float = 3.0,
    n_freq: int = 200,
) -> SpectrumResult:
    """Generate a discretised wave spectrum from parameters.

    Args:
        params: Spectrum parameters (type, Hs, Tp, etc.).
        omega_min: Minimum frequency (rad/s).
        omega_max: Maximum frequency (rad/s).
        n_freq: Number of frequency bins.

    Returns:
        SpectrumResult with frequencies, spectral density, and derived periods.
    """
    if (
        not np.all(np.isfinite([omega_min, omega_max]))
        or omega_min <= 0
        or omega_max <= omega_min
        or n_freq < 2
    ):
        raise ValueError(
            "Require positive increasing frequency bounds and at least two bins"
        )
    omega = np.linspace(omega_min, omega_max, n_freq)
    stype = params.spectrum_type.upper().replace("-", "").replace("_", "")

    if stype in ("PM", "PIERSONMOSKOWITZ"):
        s = pierson_moskowitz(omega, params.hs, params.tp)
    elif stype == "JONSWAP":
        s = jonswap(omega, params.hs, params.tp, params.gamma)
    elif stype in ("BRETSCHNEIDER", "BS"):
        s = bretschneider(omega, params.hs, params.tp)
    elif stype == "ISSC":
        tz = params.tp / (5 * np.pi / 4) ** 0.25  # approximate Tz from Tp for PM family
        s = issc_spectrum(omega, params.hs, tz)
    elif stype in ("OCHIHUBBLE", "OH"):
        s = ochi_hubble(
            omega,
            params.hs,
            params.tp,
            params.lambda1,
            params.hs2,
            params.tp2,
            params.lambda2,
        )
    elif stype == "HEURISTICTWOPEAK":
        s = heuristic_two_peak(omega, params.hs, params.tp)
    elif stype in ("TORSETHAUGEN", "TH"):
        raise ValueError(
            "Published Torsethaugen model unavailable; explicitly select HeuristicTwoPeak"
        )
    else:
        raise ValueError(f"Unknown spectrum type: {params.spectrum_type}")

    moments = compute_spectral_moments(omega, s)
    hs_computed = 4.0 * np.sqrt(moments.m0)

    # Peak period from spectrum
    peak_idx = int(np.argmax(s))
    tp_computed = 2.0 * np.pi / omega[peak_idx]

    periods = spectral_periods(moments)

    return SpectrumResult(
        frequencies=omega.tolist(),
        spectral_density=s.tolist(),
        hs_computed=float(hs_computed),
        tp_computed=float(tp_computed),
        tz=periods["Tz"],
        t01=periods["T01"],
    )


def torsethaugen(omega: np.ndarray, hs: float, tp: float) -> np.ndarray:
    """Deprecated alias for the unqualified heuristic_two_peak, not a published model.

    Retained for callable compatibility only. The high-level named published
    spectrum remains unavailable; select HeuristicTwoPeak explicitly there.
    """
    warnings.warn(
        "Use heuristic_two_peak; this deprecated alias returns an unqualified heuristic",
        DeprecationWarning,
        stacklevel=2,
    )
    return heuristic_two_peak(omega, hs, tp)


def validate_spectral_grid(omega, density):
    """Reject empty, unordered, nonfinite or mismatched spectral records."""
    if np.ma.is_masked(omega) or np.ma.is_masked(density):
        raise ValueError("Spectrum requires unmasked frequency and density bins")
    omega, density = np.asarray(omega), np.asarray(density)
    if omega.ndim != 1 or omega.size < 2 or density.shape != omega.shape:
        raise ValueError(
            "Spectrum requires matching one-dimensional arrays with at least two bins"
        )
    if not np.all(np.isfinite(omega)) or not np.all(np.isfinite(density)):
        raise ValueError("Spectrum arrays must be finite")
    if np.any(omega <= 0) or np.any(np.diff(omega) <= 0) or np.any(density < 0):
        raise ValueError(
            "Require positive increasing frequencies and nonnegative density"
        )
