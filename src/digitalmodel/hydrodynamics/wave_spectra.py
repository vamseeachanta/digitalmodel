#!/usr/bin/env python3
"""
ABOUTME: Wave spectrum generation for offshore hydrodynamic analysis including
JONSWAP, Pierson-Moskowitz, Bretschneider, and ISSC spectra.
"""

import math
import sys
import numpy as np
from typing import Tuple, Optional, Dict
from digitalmodel.common.validate import finite_values, non_negative, non_negative_values, positive

from .models import WaveParameters, WaveSpectrumType

_trapezoid = getattr(np, "trapezoid", None) or np.trapz

DEFAULT_FREQ_MAX_PEAK_MULTIPLE = 15.0
DEFAULT_N_POINTS_TP_GRID = 200
LEGACY_FREQ_MAX = 2.0
LEGACY_N_POINTS = 100
# Response grid for RAO-weighted callers (#4094, PRO-93): 8 rad/s with 400
# points keeps the legacy 0.02 rad/s spacing. Doubling both to 16 rad/s and
# 800 points changes RAO spectral-fatigue damage by at most 0.34 % and catalog
# significant heave by at most 0.18 % for Tp = 3 to 20 s
# (scripts/studies/response_grid_convergence.py). The legacy grid is not
# converged below Tp of about 10 s: the band is renormalised to Hs, so energy
# above 2 rad/s is moved into the band; legacy damage is 39 % above the
# converged value at Tp = 4 s, and catalog heave is held at Hs/2.
RESPONSE_FREQ_MAX = 8.0
RESPONSE_N_POINTS = 400

# HY-02: minimum share of the spectrum's full-band m0 that the sampled band
# must hold before it is rescaled to the target Hs, and the reference band
# (multiples of the peak frequency) used to evaluate the full-band m0. The
# 50 % floor is a screening choice made in this module, not a value taken
# from a standard or other source; no source for it was found in this
# repository. It rejects gross truncation only; integrated-moment accuracy of
# a band above the floor is governed by default_frequency_grid's qualification.
MIN_BAND_ENERGY_FRACTION = 0.5
_REFERENCE_BAND_PEAK_MULTIPLE = 50.0
_REFERENCE_BAND_POINTS = 20001


# HY-13: the range this module documents for the JONSWAP peakedness parameter
# (see WaveSpectra.jonswap). gamma = 1 is the Pierson-Moskowitz shape.
JONSWAP_GAMMA_RANGE = (1.0, 7.0)


def _require_finite(name: str, value: float, *, positive: bool = False) -> None:
    """Refuse a non-finite or negative value, and zero when ``positive`` is set.

    ``value <= 0`` is False for NaN, so a plain comparison lets NaN through.
    """
    if not math.isfinite(value) or value < 0 or (positive and value == 0):
        domain = "positive" if positive else "nonnegative"
        raise ValueError(f"{name} must be finite and {domain}, got {value!r}")


def _require_jonswap_gamma(gamma: float) -> None:
    """Refuse a peakedness parameter outside JONSWAP_GAMMA_RANGE (HY-13)."""
    low, high = JONSWAP_GAMMA_RANGE
    if not low <= gamma <= high:
        raise ValueError(
            f"Gamma must be between {low:g} and {high:g} for a JONSWAP spectrum, got {gamma!r}"
        )


class SpectrumBandCoverageError(ValueError):
    """The sampled band misses the spectral peak or most of the energy (HY-02).

    Raised instead of rescaling the band to the target Hs. A caller that
    evaluates many sea states (a scatter diagram) can mark the affected sea
    state as not evaluated and continue with the others.
    """


def _positive_frequency_mask(frequencies: np.ndarray) -> np.ndarray:
    """The one-sided spectra have zero density at DC."""
    if np.any(frequencies < 0.0):
        raise ValueError("Spectrum frequencies must be nonnegative")
    return frequencies > 0.0


def default_frequency_grid(
    tp: float, freq_max: Optional[float] = None, n_points: Optional[int] = None
) -> Tuple[float, int]:
    """Resolve the Tp-based grid, preserving explicit upper limits exactly.

    The PM m2 tail share above k * omega_p is approximately 1.262/k**2.
    Maximum relative errors (%) over PM and JONSWAP gamma=3.3, Hs=4 m,
    Tp=5, 6, 10, 15 s, against analytic PM moments and JONSWAP quadrature::

        upper limit   points    m1     m2    m_-1     Tz     T1     Te
        2.0 rad/s       100   14.21  35.30   9.03   24.32  16.57   9.03
        9 * omega_p     100    0.16   1.54   0.04    0.78   0.16   0.04
        15 * omega_p    100    0.61   1.06   0.39    0.53   0.61   0.39
        15 * omega_p    200    0.04   0.56   0.02    0.28   0.04   0.02

    Applicability: the default grid is qualified for integrated quantities
    only, to the bounds above: m_-1, m0, m1 and m2, the periods Tz, T1 and Te,
    and deep-water wave power. Integrated-moment accuracy does not establish
    peak or time-domain resolution. The spacing is 15 * omega_p / 199, about
    0.075 * omega_p or one JONSWAP peak width, and is coarser than the legacy
    0.02 rad/s spacing for Tp below about 23.6 s. For JONSWAP gamma=3.3 at
    Tp=15 s the largest sample lies at a period of 14.64 s, and a harmonic
    series built on the grid repeats after 2*pi/d_omega (66 s at Tp=5 s,
    133 s at Tp=10 s). Peak extraction, narrow-band response and time-domain
    synthesis therefore require an explicit freq_max and n_points and an
    explicit resolution check, for example repeating the calculation with a
    finer grid and confirming the quantity of interest changes by less than
    its tolerance. Moments of order four and above remain cutoff-dependent.
    """
    _require_finite("Peak period tp", tp, positive=True)
    default_points = LEGACY_N_POINTS if freq_max is not None else DEFAULT_N_POINTS_TP_GRID
    if freq_max is None:
        freq_max = DEFAULT_FREQ_MAX_PEAK_MULTIPLE * 2 * np.pi / tp
    return freq_max, default_points if n_points is None else n_points


class WaveSpectra:
    """
    Wave spectrum generation and analysis

    Implements standard wave spectra used in offshore engineering:
    - JONSWAP (fetch-limited seas, North Sea)
    - Pierson-Moskowitz (fully developed seas)
    - Bretschneider (two-parameter spectrum)
    - ISSC (modified Pierson-Moskowitz)

    Default grids use 15 x peak frequency and 200 points. An explicit freq_max
    retains the legacy 100-point default; an explicit n_points is always used.

    Normalisation (basis statement, #5433): every spectrum here is band
    renormalised. The sampled grid is scaled so that its trapezoidal m0 equals
    Hs^2/16; energy outside the grid is moved into it. Neither the analytic
    full-spectrum m0 of the shape nor the DNV-RP-C205 (2014) JONSWAP normaliser
    1 - 0.287 ln(gamma) is used. On the 0.05 to 6.0 rad/s grid the band form
    gives m0 up to 0.589 % above the full-spectrum form, and the DNV-RP-C205
    normaliser gives m0 1.753 % below it at gamma = 7
    (docs/audits/duplicate-engines-2026-12-20.md, Table 3).

    Reference: DNV-RP-C205 Environmental Conditions and Environmental Loads
    """

    def __init__(self):
        """Initialize wave spectra generator"""
        self.g = 9.81  # m/s²

    def _check_band_coverage(
        self,
        frequencies: np.ndarray,
        spectrum: np.ndarray,
        tp: float,
        raw_shape,
    ) -> None:
        """Refuse a sampled band that misses the peak or most of the energy (HY-02).

        Rescaling the energy in an arbitrary band to the full Hs moves the sea
        state to the wrong frequencies. The band must contain the peak frequency
        and at least MIN_BAND_ENERGY_FRACTION of the full-band m0, evaluated on a
        reference band of 0 to 50 x omega_p. Both the band itself (resolved on
        the reference grid) and the energy the caller's grid actually samples
        must meet the fraction: a wide band sampled too coarsely to resolve the
        peak is refused before it is rescaled to Hs.
        """
        # Domain: tp a finite positive real scalar; frequencies finite and
        # spectrum finite and non-negative arrays of the same shape.
        tp = positive("Peak period tp", tp)
        frequencies = finite_values("frequencies", frequencies)
        spectrum = non_negative_values("spectrum", spectrum)
        omega_p = 2 * np.pi / tp
        f_lo, f_hi = float(np.min(frequencies)), float(np.max(frequencies))
        if not (f_lo <= omega_p <= f_hi):
            raise SpectrumBandCoverageError(
                f"The sampled frequency band [{f_lo:.4g}, {f_hi:.4g}] rad/s excludes the spectral "
                f"peak omega_p = {omega_p:.4g} rad/s (Tp = {tp} s)"
            )
        reference = np.linspace(
            0.0, _REFERENCE_BAND_PEAK_MULTIPLE * omega_p, _REFERENCE_BAND_POINTS
        )
        full_m0 = self.spectral_moment(reference, raw_shape(reference), n=0)
        # Resolve the band independently of the caller's sampling of the peak.
        interior = reference[(reference > f_lo) & (reference < f_hi)]
        band = np.concatenate(([f_lo], interior, [f_hi]))
        band_m0 = self.spectral_moment(band, raw_shape(band), n=0)
        sampled_m0 = self.spectral_moment(frequencies, spectrum, n=0)
        if not (full_m0 > 0.0):
            return  # zero-energy sea state; handled by the normalisation
        for label, m0 in (("frequency band", band_m0), ("grid samples", sampled_m0)):
            fraction = m0 / full_m0
            if not fraction >= MIN_BAND_ENERGY_FRACTION:
                raise SpectrumBandCoverageError(
                    f"The {label} [{f_lo:.4g}, {f_hi:.4g}] rad/s holds {fraction:.1%} "
                    f"of the spectrum m0 for Tp = {tp} s; at least "
                    f"{MIN_BAND_ENERGY_FRACTION:.0%} is required before rescaling to Hs"
                )

    def _normalize_to_significant_height(
        self,
        frequencies: np.ndarray,
        spectrum: np.ndarray,
        hs: float,
        tp: Optional[float] = None,
        raw_shape=None,
    ) -> np.ndarray:
        """Scale a discrete spectrum so its integrated energy matches the target Hs.

        This is the band renormalisation stated in the class docstring: the
        trapezoidal m0 over the sampled grid is set to Hs^2/16.

        When ``tp`` and ``raw_shape`` (the unnormalised spectrum as a function of
        frequency) are given, the sampled band is first checked to contain the
        peak and the required share of the full-band energy (HY-02).
        """
        # Domain: hs a finite non-negative real scalar (0 is a calm sea).
        hs = non_negative("Significant height hs", hs)
        target_m0 = hs**2 / 16.0
        if raw_shape is not None and tp is not None and target_m0 > 0.0:
            self._check_band_coverage(frequencies, spectrum, tp, raw_shape)
        if target_m0 <= 0.0:
            return np.zeros_like(spectrum)

        current_m0 = self.spectral_moment(frequencies, spectrum, n=0)
        if current_m0 <= 0.0:
            raise ValueError("The sampled frequency band has no energy to normalize to a positive Hs")

        return spectrum * (target_m0 / current_m0)

    def jonswap(
        self,
        hs: float,
        tp: float,
        gamma: float = 3.3,
        freq_min: float = 0.02,
        freq_max: Optional[float] = None,
        n_points: Optional[int] = None
    ) -> Tuple[np.ndarray, np.ndarray]:
        """
        Generate JONSWAP wave spectrum

        S(ω) = α·g²/ω⁵ · exp[-1.25(ω_p/ω)⁴] · γ^exp[-(ω-ω_p)²/(2σ²ω_p²)]

        Args:
            hs: Significant wave height (m)
            tp: Peak period (s)
            gamma: Peakedness parameter, 1 to 7 (default 3.3); other values raise
            freq_min: Minimum frequency (rad/s)
            freq_max: Maximum frequency (rad/s)
            n_points: Number of frequency points

        Returns:
            (frequencies, spectral_densities) in rad/s and m²·s

        Reference:
            DNV-RP-C205 Section 3.5.2
        """
        # hs = 0 is a calm sea and gives a zero spectrum
        _require_finite("Significant height hs", hs)
        _require_finite("Peak period tp", tp, positive=True)
        _require_jonswap_gamma(gamma)
        # Frequency array
        freq_max, n_points = default_frequency_grid(tp, freq_max, n_points)
        omega = np.linspace(freq_min, freq_max, n_points)

        # Peak frequency
        omega_p = 2 * np.pi / tp

        # Calculate alpha (DNV-RP-C205)
        alpha = 5.0 / 16.0 * hs**2 * omega_p**4 / self.g**2

        def raw(omega):
            # Sigma parameter (spectral width)
            sigma = np.where(omega <= omega_p, 0.07, 0.09)

            # Pierson-Moskowitz part
            positive = _positive_frequency_mask(omega)
            w = omega[positive]
            S_PM = np.zeros_like(omega)
            S_PM[positive] = alpha * self.g**2 / w**5 * np.exp(-1.25 * (omega_p / w)**4)

            # JONSWAP peak enhancement factor
            A = np.exp(-(omega - omega_p)**2 / (2 * sigma**2 * omega_p**2))
            enhancement = gamma ** A

            # Complete JONSWAP spectrum
            return S_PM * enhancement

        S_jonswap = raw(omega)

        return omega, self._normalize_to_significant_height(
            omega, S_jonswap, hs, tp=tp, raw_shape=raw
        )

    def pierson_moskowitz(
        self,
        hs: float,
        tp: float,
        freq_min: float = 0.02,
        freq_max: Optional[float] = None,
        n_points: Optional[int] = None
    ) -> Tuple[np.ndarray, np.ndarray]:
        """
        Generate Pierson-Moskowitz wave spectrum (fully developed seas)

        S(ω) = α·g²/ω⁵ · exp[-β(ω_p/ω)⁴]

        Args:
            hs: Significant wave height (m)
            tp: Peak period (s)
            freq_min: Minimum frequency (rad/s)
            freq_max: Maximum frequency (rad/s)
            n_points: Number of frequency points

        Returns:
            (frequencies, spectral_densities) in rad/s and m²·s

        Reference:
            DNV-RP-C205 Section 3.5.1
        """
        # hs = 0 is a calm sea and gives a zero spectrum
        _require_finite("Significant height hs", hs)
        _require_finite("Peak period tp", tp, positive=True)
        # Frequency array
        freq_max, n_points = default_frequency_grid(tp, freq_max, n_points)
        omega = np.linspace(freq_min, freq_max, n_points)

        # Peak frequency
        omega_p = 2 * np.pi / tp

        # PM parameters
        alpha = 5.0 / 16.0 * hs**2 * omega_p**4 / self.g**2
        beta = 1.25

        # PM spectrum
        def raw(omega):
            positive = _positive_frequency_mask(omega)
            w = omega[positive]
            S_pm = np.zeros_like(omega)
            S_pm[positive] = alpha * self.g**2 / w**5 * np.exp(-beta * (omega_p / w)**4)
            return S_pm

        S_pm = raw(omega)

        return omega, self._normalize_to_significant_height(
            omega, S_pm, hs, tp=tp, raw_shape=raw
        )

    def bretschneider(
        self,
        hs: float,
        tp: float,
        freq_min: float = 0.02,
        freq_max: Optional[float] = None,
        n_points: Optional[int] = None
    ) -> Tuple[np.ndarray, np.ndarray]:
        """
        Generate Bretschneider two-parameter wave spectrum

        S(ω) = (5/16)·Hs²·ω_p⁴/ω⁵ · exp[-(5/4)(ω_p/ω)⁴]

        Args:
            hs: Significant wave height (m)
            tp: Peak period (s)
            freq_min: Minimum frequency (rad/s)
            freq_max: Maximum frequency (rad/s)
            n_points: Number of frequency points

        Returns:
            (frequencies, spectral_densities) in rad/s and m²·s
        """
        # hs = 0 is a calm sea and gives a zero spectrum
        _require_finite("Significant height hs", hs)
        _require_finite("Peak period tp", tp, positive=True)
        # Frequency array
        freq_max, n_points = default_frequency_grid(tp, freq_max, n_points)
        omega = np.linspace(freq_min, freq_max, n_points)

        # Peak frequency
        omega_p = 2 * np.pi / tp

        # Bretschneider spectrum
        A = 5.0 / 16.0 * hs**2 * omega_p**4

        def raw(omega):
            positive = _positive_frequency_mask(omega)
            w = omega[positive]
            B = 5.0 / 4.0 * (omega_p / w)**4
            S_bs = np.zeros_like(omega)
            S_bs[positive] = A / w**5 * np.exp(-B)
            return S_bs

        S_bs = raw(omega)

        return omega, self._normalize_to_significant_height(
            omega, S_bs, hs, tp=tp, raw_shape=raw
        )

    def issc(
        self,
        hs: float,
        tp: float,
        freq_min: float = 0.02,
        freq_max: Optional[float] = None,
        n_points: Optional[int] = None
    ) -> Tuple[np.ndarray, np.ndarray]:
        """
        Generate ISSC modified Pierson-Moskowitz spectrum

        S(f) = 0.11·Hs²·T₁⁻⁴·f⁻⁵ · exp[-0.44(T₁·f)⁻⁴]
        where T₁ = average period ≈ 0.772·Tp

        Args:
            hs: Significant wave height (m)
            tp: Peak period (s)
            freq_min: Minimum frequency (rad/s)
            freq_max: Maximum frequency (rad/s)
            n_points: Number of frequency points

        Returns:
            (frequencies, spectral_densities) in rad/s and m²·s
        """
        # hs = 0 is a calm sea and gives a zero spectrum
        _require_finite("Significant height hs", hs)
        _require_finite("Peak period tp", tp, positive=True)
        # Frequency array
        freq_max, n_points = default_frequency_grid(tp, freq_max, n_points)
        omega = np.linspace(freq_min, freq_max, n_points)

        # Average period
        T1 = 0.772 * tp

        def raw(omega):
            positive = _positive_frequency_mask(omega)
            f = omega[positive] / (2 * np.pi)  # Convert positive nodes to Hz

            # ISSC spectrum in Hz
            S_f = np.zeros_like(omega)
            S_f[positive] = 0.11 * hs**2 * T1**(-4) * f**(-5) * np.exp(-0.44 * (T1 * f)**(-4))

            # Convert to rad/s: S(ω) = S(f) / (2π)
            return S_f / (2 * np.pi)

        S_omega = raw(omega)

        return omega, self._normalize_to_significant_height(
            omega, S_omega, hs, tp=tp, raw_shape=raw
        )

    def generate_spectrum(
        self,
        params: WaveParameters
    ) -> Tuple[np.ndarray, np.ndarray]:
        """
        Generate wave spectrum based on WaveParameters

        Args:
            params: WaveParameters object

        Returns:
            (frequencies, spectral_densities) in rad/s and m²·s
        """
        if params.spectrum_type == WaveSpectrumType.JONSWAP:
            return self.jonswap(
                hs=params.significant_height,
                tp=params.peak_period,
                gamma=params.gamma,
                freq_min=params.freq_min,
                freq_max=params.freq_max,
                n_points=params.n_frequencies
            )
        elif params.spectrum_type == WaveSpectrumType.PIERSON_MOSKOWITZ:
            return self.pierson_moskowitz(
                hs=params.significant_height,
                tp=params.peak_period,
                freq_min=params.freq_min,
                freq_max=params.freq_max,
                n_points=params.n_frequencies
            )
        elif params.spectrum_type == WaveSpectrumType.BRETSCHNEIDER:
            return self.bretschneider(
                hs=params.significant_height,
                tp=params.peak_period,
                freq_min=params.freq_min,
                freq_max=params.freq_max,
                n_points=params.n_frequencies
            )
        elif params.spectrum_type == WaveSpectrumType.ISSC:
            return self.issc(
                hs=params.significant_height,
                tp=params.peak_period,
                freq_min=params.freq_min,
                freq_max=params.freq_max,
                n_points=params.n_frequencies
            )
        else:
            raise ValueError(f"Spectrum type {params.spectrum_type} not implemented")

    def spectral_moment(
        self,
        frequencies: np.ndarray,
        spectrum: np.ndarray,
        n: int = 0
    ) -> float:
        """
        Calculate n-th spectral moment

        m_n = ∫ ω^n · S(ω) dω

        Args:
            frequencies: Frequency array (rad/s)
            spectrum: Spectral density array (m²·s)
            n: Moment order (0, 1, 2, etc.)

        Returns:
            Spectral moment

        Raises:
            ValueError: If a spectral density is negative or not finite (HY-13)
                or the frequencies decrease. Bins masked in either array are not checked.
        """
        # Float so integer grids allow negative orders; a NumPy mask is kept, so masked
        # bins stay out of the integral exactly as before.
        masked = np.ma.isMaskedArray(frequencies) or np.ma.isMaskedArray(spectrum)
        xp = np.ma if masked else np
        w = xp.asarray(frequencies, dtype=float)
        s = xp.asarray(spectrum, dtype=float)
        if w.ndim != 1 or s.shape != w.shape:
            raise ValueError("Spectrum frequencies and densities must be matching vectors")
        # A bin masked in either array is outside the integral, so neither value is checked.
        used = ~(np.ma.getmaskarray(w) | np.ma.getmaskarray(s))
        w_used, s_used = np.ma.getdata(w)[used], np.ma.getdata(s)[used]
        if not np.all(np.isfinite(s_used) & (s_used >= 0.0)):
            raise ValueError("Spectral densities must be finite and nonnegative")
        if not np.all(np.isfinite(w_used)):
            raise ValueError("Spectrum frequencies must be finite")
        if np.any(np.diff(w_used) < 0.0):
            raise ValueError("Spectrum frequencies must be in ascending order")
        adjacent = used[:-1] & used[1:]
        if not np.any(np.diff(np.ma.getdata(w))[adjacent] > 0):
            raise ValueError("Spectrum needs an interval between two distinct usable frequencies")
        if n < 0:
            # omega**n is unbounded at omega <= 0: a bin with no energy adds nothing,
            # energy there makes the inverse moment undefined.
            bad = (w <= 0.0) & (s != 0.0)
            if np.any(np.ma.filled(bad, False)):
                raise ValueError(
                    f"spectral moment of order {n} needs positive frequencies wherever the "
                    "spectrum is nonzero"
                )
            with np.errstate(divide="ignore", invalid="ignore"):
                integrand = xp.where(s == 0.0, 0.0, w**n * s)
        else:
            integrand = w**n * s
        return float(_trapezoid(integrand, w))

    def significant_height_from_spectrum(
        self,
        frequencies: np.ndarray,
        spectrum: np.ndarray
    ) -> float:
        """
        Calculate significant wave height from spectrum

        Hs = 4·√m₀

        Args:
            frequencies: Frequency array (rad/s)
            spectrum: Spectral density array (m²·s)

        Returns:
            Significant wave height (m)
        """
        m0 = self.spectral_moment(frequencies, spectrum, n=0)
        return 4.0 * np.sqrt(m0)

    @staticmethod
    def _period_band(frequencies, spectrum) -> Tuple[np.ndarray, np.ndarray]:
        """Return both arrays as float, refusing input that has no periods (#6212).

        Each entry shall be real, finite and nonnegative (``non_negative_values``
        refuses booleans, masked entries, complex, time and text values); the
        arrays shall be 1-D, of the same length and at least two points long.
        """
        frequencies = non_negative_values("frequencies", frequencies)
        spectrum = non_negative_values("spectrum", spectrum)
        if frequencies.ndim != 1 or frequencies.shape != spectrum.shape or frequencies.size < 2:
            raise ValueError(
                "frequencies and spectrum must be 1-D arrays of the same length, at least 2 "
                f"points; got shapes {frequencies.shape} and {spectrum.shape}"
            )
        return frequencies, spectrum

    @staticmethod
    def _require_periods(m0: float, m2: float) -> None:
        """Refuse a spectrum whose Tz = 2 pi sqrt(m0/m2) is undefined (#6212)."""
        if not m0 > 0.0:
            raise ValueError("wave periods are undefined for a zero-energy spectrum (m0 = 0)")
        if not m2 > 0.0:
            raise ValueError("wave periods are undefined for energy at omega = 0 only (m2 = 0)")

    @staticmethod
    def _spectral_width(m0: float, m2: float, m4: float) -> float:
        """Return epsilon = sqrt(1 - m2**2/(m0*m4)) for m0 > 0 and m2 > 0.

        If either product falls below the smallest normal float
        (``sys.float_info.min``), use (m2/m0)*(m2/m4) to avoid losing precision
        or dividing by zero (#6212). For a single bin at 1 rad/s, both products
        equal m0**2, so the switch occurs near m0 = 1.49e-154 m**2.
        By Cauchy-Schwarz on the trapezoid sums, the ratio is at most 1.
        Both branches clip a ratio rounded above 1 to give width 0. Width is NaN
        only when it cannot be formed: m4 underflows to 0.0, or m2**2 and m0*m4
        overflow to inf (``np.maximum`` keeps that NaN).
        """
        if m2 * m2 >= sys.float_info.min and m0 * m4 >= sys.float_info.min:
            return np.sqrt(np.maximum(0.0, 1 - m2**2 / (m0 * m4)))
        if not m4 > 0.0:
            return float("nan")
        return math.sqrt(max(0.0, 1.0 - (m2 / m0) * (m2 / m4)))

    def zero_crossing_period_from_spectrum(
        self,
        frequencies: np.ndarray,
        spectrum: np.ndarray
    ) -> float:
        """
        Calculate zero-crossing period from spectrum

        Tz = 2π·√(m₀/m₂)

        Args:
            frequencies: Frequency array (rad/s)
            spectrum: Spectral density array (m²·s)

        Accepts and refuses the input that ``spectrum_statistics`` does.

        Returns:
            Zero-crossing period (s)

        Raises:
            ValueError: As ``spectrum_statistics``; a zero-energy spectrum
                (m0 = 0) has no zero crossings (#6212).
        """
        frequencies, spectrum = self._period_band(frequencies, spectrum)
        m0 = self.spectral_moment(frequencies, spectrum, n=0)
        m2 = self.spectral_moment(frequencies, spectrum, n=2)
        self._require_periods(m0, m2)

        return 2 * np.pi * np.sqrt(m0 / m2)

    def energy_period_from_spectrum(
        self, frequencies: np.ndarray, spectrum: np.ndarray
    ) -> float:
        """Return Te = 2*pi*m_-1/m0 in seconds for angular frequencies (rad/s).

        EPRI (2011), Mapping and Assessment of the United States Ocean Wave
        Energy Resource, Appendix A, equation A-5 (converted from Hz):
        https://www1.eere.energy.gov/water/pdfs/mappingandassessment.pdf#page=109

        Raises ValueError for a zero-energy spectrum (m0 = 0), where Te is
        undefined.
        """
        m_minus1 = self.spectral_moment(frequencies, spectrum, n=-1)
        m0 = self.spectral_moment(frequencies, spectrum, n=0)
        if m0 <= 0.0:
            raise ValueError("energy period is undefined for a zero-energy spectrum (m0 = 0)")
        return 2 * np.pi * m_minus1 / m0

    def wave_power(
        self, frequencies: np.ndarray, spectrum: np.ndarray, rho: float = 1025.0
    ) -> float:
        """Return deep-water power per metre of wave crest (W/m).

        P = rho*g**2*m0*Te/(4*pi) = rho*g**2*m_-1/2, with Te = 2*pi*m_-1/m0;
        rho is water density (kg/m**3). The m_-1 form is evaluated, so a
        zero-energy (calm-sea) spectrum gives 0 W/m.
        Deep water requires depth greater than half the wavelength.
        EPRI (2011), Appendix A, equation A-7:
        https://www1.eere.energy.gov/water/pdfs/mappingandassessment.pdf#page=112
        """
        _require_finite("Water density rho", rho, positive=True)
        m_minus1 = self.spectral_moment(frequencies, spectrum, n=-1)
        return rho * self.g**2 * m_minus1 / 2

    def peak_frequency_from_spectrum(
        self,
        frequencies: np.ndarray,
        spectrum: np.ndarray
    ) -> float:
        """
        Find peak frequency from spectrum

        Args:
            frequencies: Frequency array (rad/s)
            spectrum: Spectral density array (m²·s)

        Returns:
            Peak frequency (rad/s)
        """
        peak_idx = np.argmax(spectrum)
        return frequencies[peak_idx]

    def spectrum_statistics(
        self,
        frequencies: np.ndarray,
        spectrum: np.ndarray
    ) -> Dict[str, float]:
        """
        Calculate comprehensive spectrum statistics

        For omega^-5 tails, m4 and spectral_width depend on the upper cutoff;
        moments of order four and above do not converge as it tends to infinity.
        When the spectrum has energy at omega <= 0, m_-1 is undefined: 'm_minus1'
        and 'Te_s' are then NaN and the other statistics are still returned.
        A peak at zero frequency gives infinite 'Tp_s' for lists and arrays.
        A spectrum so small that m2**2 or m0*m4 underflows still gives its
        width (see ``_spectral_width``). 'spectral_width' is NaN only when m4
        underflows to 0.0 or the moments overflow to inf.

        Args:
            frequencies: Frequency array (rad/s)
            spectrum: Spectral density array (m²·s)

        Accepted input: two 1-D arrays of the same length, at least two
        points, every entry real, finite and nonnegative (booleans, masked
        entries, complex, time and text values are refused). The spectrum must
        hold energy away from omega = 0.

        Returns:
            Dictionary with spectrum statistics

        Raises:
            ValueError: For input outside that domain, and for a spectrum with
                no periods: zero energy (m0 = 0, a calm sea such as
                ``jonswap(hs=0)`` returns; #6212) or energy at omega = 0 only
                (m2 = 0).
        """
        frequencies, spectrum = self._period_band(frequencies, spectrum)
        m0 = self.spectral_moment(frequencies, spectrum, n=0)
        m1 = self.spectral_moment(frequencies, spectrum, n=1)
        m2 = self.spectral_moment(frequencies, spectrum, n=2)
        self._require_periods(m0, m2)
        m4 = self.spectral_moment(frequencies, spectrum, n=4)
        try:
            m_minus1 = self.spectral_moment(frequencies, spectrum, n=-1)
        except ValueError:  # energy at omega <= 0: Te is undefined, the rest still holds
            m_minus1 = float("nan")

        hs = 4.0 * np.sqrt(m0)
        tz = 2 * np.pi * np.sqrt(m0 / m2)
        omega_p = self.peak_frequency_from_spectrum(frequencies, spectrum)
        tp = 2 * np.pi / omega_p

        epsilon = self._spectral_width(m0, m2, m4)

        return {
            'm0': m0,
            'm1': m1,
            'm2': m2,
            'm4': m4,
            'm_minus1': m_minus1,
            'Te_s': 2 * np.pi * m_minus1 / m0,
            'Hs_m': hs,
            'Tz_s': tz,
            'Tp_s': tp,
            'omega_p_rad_s': omega_p,
            'spectral_width': epsilon,
        }
