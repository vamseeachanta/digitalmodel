"""
Frequency Domain Fatigue Analysis
=================================

This module implements frequency domain methods for fatigue analysis,
particularly useful for random vibration and spectral loading conditions.

Key Features:
- Power Spectral Density (PSD) based fatigue analysis
- Dirlik method for non-Gaussian random processes
- Tovo-Benasciutti method for broadband random loading
- Narrow-band and wide-band approximations
- Single moment and dual moment methods
- Response PSD calculation from input PSD and transfer functions
- Integration with rainflow counting for validation

Author: Digital Model Team
Version: 2.0.0
"""

from math import gamma, isclose

import numpy as np
import pandas as pd
from typing import Dict, Optional, Union, Tuple, List, Literal, Callable
from dataclasses import dataclass
from abc import ABC, abstractmethod
import logging
import warnings

# Optional scipy import
try:
    from scipy import integrate, interpolate, signal
    SCIPY_AVAILABLE = True
except ImportError:
    SCIPY_AVAILABLE = False
    warnings.warn("SciPy not available. Frequency domain analysis will have limited functionality.")
    # Create dummy modules
    class DummyModule:
        def __getattr__(self, name):
            def dummy_func(*args, **kwargs):
                raise ImportError(f"SciPy not available for {name}")
            return dummy_func

    integrate = DummyModule()
    interpolate = DummyModule()
    signal = DummyModule()

from digitalmodel.common.validate import finite_values, non_negative_values

from .sn_curves import BilinearSNCurve, PowerLawSNCurve, SNCurveBase
from .damage_accumulation import LinearDamageAccumulation

_trapezoid = getattr(np, "trapezoid", None) or np.trapz

logger = logging.getLogger(__name__)

# np.trapezoid was added in NumPy 2.0; fall back to np.trapz for 1.x

# Type aliases
FrequencyArray = np.ndarray
PSDArray = np.ndarray
TransferFunction = Union[np.ndarray, Callable[[np.ndarray], np.ndarray]]


@dataclass
class SpectralMoments:
    """Spectral moments of a PSD"""
    m0: float  # 0th moment (variance)
    m1: float  # 1st moment
    m2: float  # 2nd moment
    m4: float  # 4th moment
    lambda1: float  # m1/m0 (central frequency)
    lambda2: float  # m2/m0 (rms frequency)
    nu: float  # Rice irregularity, zero-crossing rate / peak rate
    alpha: float  # Bandwidth parameter
    q: float  # Bandwidth parameter (Vanmarcke)


@dataclass
class FrequencyDomainResult:
    """Results from frequency domain fatigue analysis"""
    method: str
    damage_rate: float  # Damage per unit time
    expected_cycles_per_second: float
    fatigue_life: float  # Time to failure
    equivalent_stress: float  # Equivalent constant amplitude stress
    spectral_moments: SpectralMoments
    parameters: Dict


class FrequencyDomainBase(ABC):
    """Base class for frequency domain fatigue methods"""

    def __init__(self, name: str):
        self.name = name

    @abstractmethod
    def calculate_damage_rate(self,
                             frequency: FrequencyArray,
                             psd: PSDArray,
                             sn_curve: SNCurveBase) -> FrequencyDomainResult:
        """Calculate fatigue damage rate from PSD"""
        pass

    def _calculate_spectral_moments(self,
                                   frequency: FrequencyArray,
                                   psd: PSDArray,
                                   max_moment: int = 4) -> SpectralMoments:
        """
        Calculate spectral moments from PSD

        Parameters
        ----------
        frequency : np.ndarray
            Frequency array (Hz)
        psd : np.ndarray
            Power spectral density
        max_moment : int, default=4
            Maximum moment to calculate

        Returns
        -------
        SpectralMoments
            Calculated spectral moments
        """
        freq = non_negative_values("frequency", frequency)
        psd_vals = non_negative_values("psd", psd)
        # Preserve integer bin widths before float conversion can merge bins.
        raw = np.asarray(frequency)
        grid = raw if np.issubdtype(raw.dtype, np.integer) else freq
        if grid.ndim != 1 or grid.size < 2 or np.any(grid[1:] <= grid[:-1]):
            raise ValueError("frequency must be strictly increasing with at least two bins")
        if psd_vals.shape != freq.shape:
            raise ValueError("psd must match frequency")
        bin_widths = np.diff(grid).astype(np.float64)

        # Calculate moments using integration
        moments = {}
        for i in range(max_moment + 1):
            if i == 0:
                integrand = psd_vals
            else:
                integrand = (2 * np.pi * freq) ** i * psd_vals

            moments[f'm{i}'] = np.sum(bin_widths * (integrand[1:] + integrand[:-1]) / 2)

        # Calculate derived parameters
        m0, m1, m2, m4 = moments['m0'], moments['m1'], moments['m2'], moments['m4']

        # Avoid division by zero
        if m0 <= 0:
            logger.warning("Zero or negative variance in PSD")

        lambda1 = m1 / m0 if m0 else 0.0  # Central frequency
        lambda2 = np.sqrt(m2 / m0) if m0 else 0.0  # RMS frequency

        # Bandwidth parameters
        if m2 > 0 and m4 > 0:
            alpha = m2 / np.sqrt(m0) / np.sqrt(m4)
            q = m1 / np.sqrt(m0) / np.sqrt(m2)
            # Four-operation roundoff bound, benasciutti-tovo-correction.md:49-59.
            u = np.finfo(float).eps / 2
            gamma4 = 4 * u / (1 - 4 * u)
            if abs(1 - alpha) <= gamma4 and abs(1 - q) <= gamma4:
                alpha = q = 1.0
            irregularity = min(alpha, 1.0)
        else:
            alpha = 1.0
            q = 1.0
            irregularity = 0.0

        return SpectralMoments(
            m0=float(m0), m1=float(m1), m2=float(m2), m4=float(m4),
            lambda1=float(lambda1), lambda2=float(lambda2),
            nu=float(irregularity), alpha=float(alpha), q=float(q)
        )

    def _calculate_zero_crossing_rate(self, moments: SpectralMoments) -> float:
        """Calculate expected zero crossing rate"""
        if moments.m0 <= 0 or moments.m2 <= 0:
            return 0.0
        return (1 / (2 * np.pi)) * np.sqrt(moments.m2 / moments.m0)

    def _calculate_peak_rate(self, moments: SpectralMoments) -> float:
        """Calculate expected peak rate"""
        if moments.m0 <= 0 or moments.m4 <= 0:
            return 0.0
        return (1 / (2 * np.pi)) * np.sqrt(moments.m4 / moments.m2)


def _uses_power_law_life(curve):
    """Identify inherited base life laws without bypassing subclass overrides."""
    return (isinstance(curve, PowerLawSNCurve)
            and type(curve).get_allowable_cycles is PowerLawSNCurve.get_allowable_cycles)


def _unrestricted_power_law(curve):
    return (_uses_power_law_life(curve) and curve.m2 is None
            and curve.fatigue_limit == 0 and curve.cutoff_cycles == np.inf)


def _capped_single_slope(curve):
    """Single-slope curve with a finite maximum life at every positive range."""
    return (_uses_power_law_life(curve) and curve.m2 is None
            and curve.fatigue_limit == 0 and np.isfinite(curve.cutoff_cycles))


def _equivalent_range(curve, rate, damage):
    """Return the inverse-curve range and whether its target life is attainable."""
    for argument, value in (("rate", rate), ("damage", damage)):
        if not np.isscalar(value) or not np.isfinite(value) or value < 0:
            raise ValueError(f"{argument} must be a finite non-negative scalar")
    if damage == 0:
        return 0.0, True
    if rate == 0:
        raise ValueError("rate must be positive when damage is positive")
    life = rate / damage
    if isinstance(curve, BilinearSNCurve):
        knee = curve.transition_stress
        # The high-stress branch excludes the knee; the low branch includes it.
        high_life = curve.A1 * knee ** (-curve.m1)
        low_life = curve.get_allowable_cycles(knee)
        if high_life <= life < low_life and not isclose(high_life, low_life, rel_tol=1e-12):
            return np.nan, False
    # Every positive range of a capped single slope has life <= the cap, so a
    # longer life is quadrature rounding; invert at the cap stress (#6738).
    # With a fatigue limit, damage >= rate / cap means life <= cap exactly,
    # so rate / damage one ulp past the cap is rounding too.
    single_slope = _uses_power_law_life(curve) and curve.m2 is None
    if _capped_single_slope(curve) or (
            single_slope and damage >= rate / curve.cutoff_cycles):
        stress = curve.get_stress_range(min(life, curve.cutoff_cycles))
    else:
        stress = curve.get_stress_range(life)
    if isinstance(curve, BilinearSNCurve) or (
            isinstance(curve, PowerLawSNCurve) and curve.m2 is not None):
        if isclose(curve.get_allowable_cycles(stress), life, rel_tol=1e-12):
            return stress, True
        # At an overlapping bilinear knee the other branch may attain the target.
        if isinstance(curve, BilinearSNCurve):
            if life <= curve.transition_cycles:
                stress = (curve.A2 / life) ** (1 / curve.m2)
            else:
                stress = (curve.A1 / life) ** (1 / curve.m1)
            if isclose(curve.get_allowable_cycles(stress), life, rel_tol=1e-12):
                return stress, True
            # An inverse can round across the knee onto the other branch.
            knee = curve.transition_stress
            if isclose(curve.get_allowable_cycles(knee), life, rel_tol=1e-12):
                return knee, True
        return stress, False
    if isinstance(curve, PowerLawSNCurve):
        if damage < rate / curve.cutoff_cycles:
            return stress, False
    limit = getattr(curve, 'fatigue_limit', 0)
    return stress, (not (limit and stress <= limit)
                    and isclose(curve.get_allowable_cycles(stress), life, rel_tol=1e-12))


def _range_damage(curve, scale, *, exponential=False):
    """Mean reciprocal life of one exponential or Rayleigh range component.

    Metals 11 (2021), 1333, Eqs. (5), (9), range moments transcribed in
    tests/fatigue/test_benasciutti_tovo.py, lines 45-53 and 63-67.
    """
    if _unrestricted_power_law(curve):
        m = curve.m
        moment = gamma(1 + m) if exponential else 2 ** (m / 2) * gamma(1 + m / 2)
        return scale ** m * moment / curve.A

    # Integrate in the normalized range x. Map [0, infinity) to [0, 1)
    # so quadrature can split exactly at an endurance limit or slope change.
    breaks = [getattr(curve, key, None) for key in
              ('fatigue_limit', 'knee_stress', 'transition_stress')]
    breaks.extend(getattr(curve, 'transition_stresses', ()))
    if _uses_power_law_life(curve) and curve.m2 is None and np.isfinite(curve.cutoff_cycles):
        breaks.append((curve.A / curve.cutoff_cycles) ** (1 / curve.m))
    points = [stress / (scale + stress) for stress in breaks if stress and stress > 0]

    def integrand(t):
        if t == 1.0:  # Rounded endpoint at infinite range; both density tails vanish.
            return 0.0
        x = t / (1 - t)
        density = np.exp(-x) if exponential else x * np.exp(-x ** 2 / 2)
        if density == 0:
            return 0.0
        cycles = curve.get_allowable_cycles(scale * x)
        return density / ((1 - t) ** 2 * cycles) if cycles > 0 else 0.0

    return integrate.quad(integrand, 0, 1, points=points, epsabs=0)[0]


class NarrowBandMethod(FrequencyDomainBase):
    """
    Narrow-band approximation for frequency domain fatigue

    Assumes all cycles have the same frequency (single-mode response).
    Conservative for broadband processes.
    """

    def __init__(self):
        super().__init__("Narrow-band")

    def calculate_damage_rate(self,
                             frequency: FrequencyArray,
                             psd: PSDArray,
                             sn_curve: SNCurveBase) -> FrequencyDomainResult:
        """Calculate damage rate using narrow-band approximation"""
        moments = self._calculate_spectral_moments(frequency, psd)

        # Expected zero crossing rate (cycles per second)
        zero_crossing_rate = self._calculate_zero_crossing_rate(moments)

        # RMS stress
        sigma_rms = np.sqrt(moments.m0)

        stress_range = 2 * sigma_rms if zero_crossing_rate else 0.0
        damage_rate = (zero_crossing_rate * _range_damage(sn_curve, stress_range)
                       if zero_crossing_rate > 0 else 0.0)
        fatigue_life = 1.0 / damage_rate if damage_rate > 0 else np.inf

        if damage_rate > 0:
            stress_range, attainable = _equivalent_range(sn_curve, zero_crossing_rate, damage_rate)
            # A capped single slope has no gap. Quadrature can round just below its floor.
            if not attainable and not _capped_single_slope(sn_curve):
                stress_range = np.nan

        return FrequencyDomainResult(
            method=self.name,
            damage_rate=damage_rate,
            expected_cycles_per_second=zero_crossing_rate,
            fatigue_life=fatigue_life,
            equivalent_stress=stress_range,
            spectral_moments=moments,
            parameters={'approximation': 'narrow-band'}
        )


def _normalize_dirlik_weights(d1, d2, d3):
    """Restore unit mixture mass without discarding small physical components."""
    weights = np.array([d1, d2, d3], dtype=float)
    return weights / weights.sum()


class DirlikMethod(FrequencyDomainBase):
    """
    Dirlik method for frequency domain fatigue analysis

    Empirical method for wide-band random processes with good accuracy
    for various bandwidth parameters.
    """

    def __init__(self):
        super().__init__("Dirlik")

    def calculate_damage_rate(self,
                             frequency: FrequencyArray,
                             psd: PSDArray,
                             sn_curve: SNCurveBase) -> FrequencyDomainResult:
        """Calculate damage rate using Dirlik method"""
        moments = self._calculate_spectral_moments(frequency, psd)

        nu = self._calculate_zero_crossing_rate(moments)
        peak_rate = self._calculate_peak_rate(moments)
        scale = 2 * np.sqrt(moments.m0)
        alpha2 = moments.nu
        # Eq. (8), tests/fatigue/test_benasciutti_tovo.py:43-48.
        # The line limit has only the unit-scale Rayleigh component.
        D1, D2, D3, R1, Q = 0.0, 0.0, 1.0, 1.0, 0.0
        if peak_rate > 0 and alpha2 < 1:
            # On a one-sided spectrum alpha1 >= alpha2. Only collapse their
            # difference when it is indistinguishable from moment roundoff.
            alpha_gap = moments.q - alpha2
            moment_roundoff = 4 * np.finfo(float).eps * (abs(moments.q) + abs(alpha2))
            if abs(alpha_gap) <= moment_roundoff:
                alpha_gap = 0.0
            D1 = 2 * alpha2 * alpha_gap / (1 + alpha2 ** 2)
            denominator = 1 - alpha2 - D1 + D1 ** 2
            R1 = (alpha2 * (1 - (alpha2 + alpha_gap)) - D1 ** 2) / denominator
            D2 = denominator / (1 - R1)
            # Factor 1-D1-D2 using D1=2*alpha2*alpha_gap/(1+alpha2**2).
            # Direct subtraction can lose a genuine, tail-dominating D3.
            D3 = (D1 * ((1 - alpha2) * (1 + alpha2)
                        + D1 * (4 * alpha2 - 1 - alpha2 ** 2) - 2 * D1 ** 3)
                  / (2 * denominator * (1 - R1)))
            D1, D2, D3 = _normalize_dirlik_weights(D1, D2, D3)
            # Substituting D3 and D2*(1-R1) in Eq. (8) cancels D1.
            Q = 1.25 * D1

        mean_damage = 0.0
        if peak_rate > 0:
            if D1 > 0:
                mean_damage += D1 * _range_damage(sn_curve, scale * Q, exponential=True)
            if D2 != 0 and R1 != 0:
                mean_damage += D2 * _range_damage(sn_curve, scale * abs(R1))
            if D3 != 0:
                mean_damage += D3 * _range_damage(sn_curve, scale)
        damage_rate = peak_rate * mean_damage
        if _capped_single_slope(sn_curve):
            # A normalized mixture cannot fall below this curve's damage floor,
            # even if the quadrature at the plateau rounds down by one ulp.
            damage_rate = max(damage_rate, peak_rate / sn_curve.cutoff_cycles)
        fatigue_life = 1.0 / damage_rate if damage_rate > 0 else np.inf
        equivalent_stress, attainable = _equivalent_range(sn_curve, peak_rate, damage_rate)
        if not attainable:
            equivalent_stress = np.nan

        return FrequencyDomainResult(
            method=self.name,
            damage_rate=damage_rate,
            expected_cycles_per_second=peak_rate,
            fatigue_life=fatigue_life,
            equivalent_stress=equivalent_stress,
            spectral_moments=moments,
            parameters={
                'D1': D1, 'D2': D2, 'D3': D3, 'R1': R1,
                'gamma': peak_rate / nu if nu > 0 else 1.0, 'q': moments.q,
                'Q': Q, 'peak_rate': peak_rate
            }
        )


class TovoBenasciuttiMethod(FrequencyDomainBase):
    """
    Tovo-Benasciutti method for frequency domain fatigue

    BT2 for single-slope curves without a cycle cap or fatigue limit. Other
    curves raise ``ValueError``; BT2 has no qualified form for them.
    """

    def __init__(self):
        super().__init__("Tovo-Benasciutti")

    def calculate_damage_rate(self,
                             frequency: FrequencyArray,
                             psd: PSDArray,
                             sn_curve: SNCurveBase) -> FrequencyDomainResult:
        """Calculate damage rate using Tovo-Benasciutti method"""
        moments = self._calculate_spectral_moments(frequency, psd)

        if _unrestricted_power_law(sn_curve):
            # Metals Eqs. (2), (11), (13): see benasciutti-tovo-correction.md.
            if not (np.isfinite(sn_curve.m) and sn_curve.m >= 1
                    and np.isfinite(sn_curve.A) and sn_curve.A > 0):
                raise ValueError("BT2 needs a finite slope >= 1 and a positive finite intercept")
            alpha1, alpha2 = moments.q, moments.nu
            peak_rate = self._calculate_peak_rate(moments)
            nu = self._calculate_zero_crossing_rate(moments)
            damage_nb = nu * _range_damage(sn_curve, 2 * np.sqrt(moments.m0))
            # At the line limit the correction is one for any weight.
            w = 1.0
            if nu > 0 and alpha2 < 1:
                ratio = (alpha1 - alpha2) / (1 - alpha2)
                w = ratio * (1.112 * (1 - alpha1) * np.exp(2.11 * alpha2) + ratio)
            correction = w + (1 - w) * alpha2 ** (sn_curve.m - 1)
            damage = correction * damage_nb
            return FrequencyDomainResult(
                method=self.name, damage_rate=damage, expected_cycles_per_second=peak_rate,
                fatigue_life=1 / damage if damage > 0 else np.inf,
                equivalent_stress=sn_curve.get_stress_range(peak_rate / damage) if damage > 0 else 0.0,
                spectral_moments=moments,
                parameters={'weighting_factor': w, 'correction_factor': correction,
                            'narrowband_damage': damage_nb, 'model': 'BT2'},
            )

        # BT2 has no qualified form for a cycle cap, endurance limit or second
        # slope. The former blend counted every cycle at 2*sqrt(m0), which
        # understated damage by 3.3x on the Metals Table 1 rectangle (#4275 item 5).
        raise ValueError(
            "Tovo-Benasciutti BT2 is qualified only for a single-slope S-N curve "
            "without a cycle cap or fatigue limit (cutoff_cycles=inf, "
            "fatigue_limit=0); use DirlikMethod or NarrowBandMethod, which "
            "integrate this curve over the range distribution"
        )


class SingleMomentMethod(FrequencyDomainBase):
    """
    Single moment method using only m0 and m2

    Simple method suitable for preliminary analysis.
    """

    def __init__(self):
        super().__init__("Single-Moment")

    def calculate_damage_rate(self,
                             frequency: FrequencyArray,
                             psd: PSDArray,
                             sn_curve: SNCurveBase) -> FrequencyDomainResult:
        """Calculate damage rate using single moment method"""
        # The result carries full spectral diagnostics; damage uses only m0 and m2.
        moments = self._calculate_spectral_moments(frequency, psd)
        nu = self._calculate_zero_crossing_rate(moments)
        stress_range_factor = 2 * np.sqrt(2 * moments.m0)
        parameters = {'stress_range_factor': stress_range_factor}
        if _unrestricted_power_law(sn_curve):
            gamma_factor = gamma(1 + sn_curve.m / 2)
            mean_range_m = stress_range_factor ** sn_curve.m * gamma_factor
            effective_stress = mean_range_m ** (1 / sn_curve.m) if nu else 0.0
            damage_rate = nu * mean_range_m / sn_curve.A
            parameters['gamma_factor'] = gamma_factor
        else:
            # Same Rayleigh range density, integrated against 1/N(range) for a
            # cycle cap, fatigue limit or knee (#4275 item 11).
            damage_rate = (nu * _range_damage(sn_curve, 2 * np.sqrt(moments.m0))
                           if nu > 0 else 0.0)
            effective_stress, attainable = _equivalent_range(sn_curve, nu, damage_rate)
            if not attainable and not _capped_single_slope(sn_curve):
                effective_stress = np.nan

        fatigue_life = 1.0 / damage_rate if damage_rate > 0 else np.inf

        return FrequencyDomainResult(
            method=self.name,
            damage_rate=damage_rate,
            expected_cycles_per_second=nu,
            fatigue_life=fatigue_life,
            equivalent_stress=effective_stress,
            spectral_moments=moments,
            parameters=parameters
        )


class ResponsePSDCalculator:
    """
    Calculate response PSD from input PSD and transfer function

    Used for structural response analysis under random excitation.
    """

    def __init__(self):
        self.last_calculation = None

    def calculate_response_psd(self,
                              input_frequency: FrequencyArray,
                              input_psd: PSDArray,
                              transfer_function: TransferFunction,
                              response_frequency: Optional[FrequencyArray] = None) -> Tuple[FrequencyArray, PSDArray]:
        """
        Calculate response PSD from input PSD and transfer function

        Parameters
        ----------
        input_frequency : np.ndarray
            Nonempty array of distinct input frequencies
        input_psd : np.ndarray
            Input power spectral density
        transfer_function : callable or np.ndarray
            A callable H(f) returns a finite real or complex scalar or one
            value per response frequency. An array gives the power gain
            |H(f)|^2 at each input frequency, even when the input and
            response grids have equal lengths. Both the input PSD and
            the array gain are interpolated linearly onto the response
            grid and taken as zero outside the input band.
        response_frequency : np.ndarray, optional
            Desired response frequency array

        Array inputs must be one-dimensional and contain finite real numbers.
        ``input_psd`` and an array gain are also non-negative, and
        ``input_psd`` has one value per input frequency. Booleans, complex,
        masked, NaN, None, time and text entries raise ``ValueError``.

        Returns
        -------
        freq_response : np.ndarray
            Response frequency array
        psd_response : np.ndarray
            Response power spectral density
        """
        input_frequency = finite_values("input_frequency", input_frequency)
        input_psd = non_negative_values("input_psd", input_psd)
        if input_frequency.ndim != 1 or input_psd.shape != input_frequency.shape:
            raise ValueError("input_frequency and input_psd must be matching one-dimensional arrays")
        if not input_frequency.size or np.unique(input_frequency).size != input_frequency.size:
            raise ValueError("input_frequency must contain distinct frequencies and cannot be empty")

        # Use input frequency if response frequency not specified
        if response_frequency is None:
            freq_response = input_frequency.copy()
        else:
            freq_response = finite_values("response_frequency", response_frequency)
            if freq_response.ndim != 1:
                raise ValueError("response_frequency must be one-dimensional")

        # Interpolate input PSD to response frequency grid
        psd_interp = interpolate.interp1d(
            input_frequency, input_psd,
            kind='linear', bounds_error=False, fill_value=0.0
        )
        psd_input_interp = psd_interp(freq_response)

        # Calculate transfer function values
        if callable(transfer_function):
            H_values = transfer_function(freq_response)
            # Preserve booleans in mixed sequences until validation. Taking
            # abs of the whole list first would coerce them to numbers.
            if isinstance(H_values, (list, tuple)):
                H_values = [
                    np.abs(h) if isinstance(h, (complex, np.complexfloating)) else h
                    for h in H_values
                ]
            elif np.iscomplexobj(H_values):
                H_values = np.abs(H_values)
            amplitude = finite_values("transfer_function result", H_values)
            if amplitude.ndim and amplitude.shape != freq_response.shape:
                raise ValueError("transfer_function must return a scalar or one value per response frequency")
            with np.errstate(over="ignore"):
                H_squared = amplitude ** 2
            if not np.all(np.isfinite(H_squared)):
                raise ValueError("transfer_function power gain must be finite")
        else:
            # An array is a power gain |H(f)|^2: real and nonnegative.
            try:
                gain = non_negative_values("transfer_function", transfer_function)
                if gain.ndim != 1:
                    raise ValueError("transfer_function must be one-dimensional")
            except ValueError as exc:
                raise ValueError(
                    "Array transfer_function must be the real, nonnegative, finite, "
                    "unmasked and one-dimensional power gain |H(f)|^2; "
                    "pass np.abs(H)**2 or a callable H(f)"
                ) from exc
            if len(gain) != len(input_frequency):
                raise ValueError(
                    "Array transfer_function must hold one gain per input frequency; "
                    "pass a callable H(f) to evaluate it on another grid"
                )
            if response_frequency is None:
                H_squared = gain
            else:
                # The gain belongs to the input grid, whatever its length
                # relative to the response grid (#4275 item U3).
                tf_interp = interpolate.interp1d(
                    input_frequency, gain,
                    kind='linear', bounds_error=False, fill_value=0.0
                )
                H_squared = tf_interp(freq_response)

        # Calculate response PSD
        with np.errstate(over="ignore", invalid="ignore"):
            psd_response = psd_input_interp * H_squared
        if not np.all(np.isfinite(psd_response)):
            raise ValueError("input_psd and transfer_function must give a finite response PSD")

        # Store calculation for reference
        self.last_calculation = {
            'input_frequency': input_frequency,
            'input_psd': input_psd,
            'response_frequency': freq_response,
            'response_psd': psd_response,
            'transfer_function_squared': H_squared
        }

        return freq_response, psd_response

    def sdof_transfer_function(self,
                              frequency: FrequencyArray,
                              natural_frequency: float,
                              damping_ratio: float) -> np.ndarray:
        """
        Single degree of freedom transfer function

        Parameters
        ----------
        frequency : np.ndarray
            Frequency array
        natural_frequency : float
            Natural frequency (Hz)
        damping_ratio : float
            Damping ratio (0 < zeta < 1)

        Returns
        -------
        np.ndarray
            Complex transfer function values
        """
        frequency = finite_values("frequency", frequency)
        natural_frequency = finite_values("natural_frequency", natural_frequency)
        damping_ratio = finite_values("damping_ratio", damping_ratio)
        if frequency.ndim != 1 or not frequency.size:
            raise ValueError("frequency must be a nonempty vector")
        if natural_frequency.ndim or natural_frequency <= 0:
            raise ValueError("natural_frequency must be a positive scalar")
        if damping_ratio.ndim or not 0 < damping_ratio < 1:
            raise ValueError("damping_ratio must be a scalar between zero and one (exclusive)")

        omega = 2 * np.pi * frequency
        omega_n = 2 * np.pi * natural_frequency

        # Transfer function for displacement response
        H = 1 / (omega_n ** 2 - omega ** 2 + 2j * damping_ratio * omega_n * omega)

        return H

    def mdof_transfer_function(self,
                              frequency: FrequencyArray,
                              modal_frequencies: List[float],
                              modal_damping: List[float],
                              mode_shapes: Optional[np.ndarray] = None) -> np.ndarray:
        """
        Multi degree of freedom transfer function (modal superposition)

        Parameters
        ----------
        frequency : np.ndarray
            Frequency array
        modal_frequencies : list
            Natural frequencies for each mode
        modal_damping : list
            Damping ratios for each mode
        mode_shapes : np.ndarray, optional
            Mode shape participation factors

        Returns
        -------
        np.ndarray
            Complex transfer function values
        """
        modal_frequencies = finite_values("modal_frequencies", modal_frequencies)
        modal_damping = finite_values("modal_damping", modal_damping)
        if (modal_frequencies.ndim != 1 or not modal_frequencies.size
                or modal_damping.shape != modal_frequencies.shape):
            raise ValueError("Supply one modal_damping per mode and at least one modal frequency")
        if mode_shapes is not None:
            if np.iscomplexobj(mode_shapes):
                mode_shapes = np.asanyarray(mode_shapes)
                finite_values("mode_shapes", mode_shapes.real)
                finite_values("mode_shapes", mode_shapes.imag)
            else:
                mode_shapes = finite_values("mode_shapes", mode_shapes)
            if mode_shapes.ndim != 1:
                raise ValueError("mode_shapes must be one-dimensional")
        H_total = 0j

        for i, (fn, zeta) in enumerate(zip(modal_frequencies, modal_damping)):
            # Modal transfer function
            H_modal = self.sdof_transfer_function(frequency, fn, zeta)

            # Apply mode shape participation if provided
            if mode_shapes is not None:
                participation = mode_shapes[i] if len(mode_shapes) > i else 1.0
            else:
                participation = 1.0

            H_total += participation * H_modal

        return H_total


def compare_frequency_methods(frequency: FrequencyArray,
                             psd: PSDArray,
                             sn_curve: SNCurveBase) -> pd.DataFrame:
    """
    Compare different frequency domain fatigue methods

    Parameters
    ----------
    frequency : np.ndarray
        Frequency array
    psd : np.ndarray
        Power spectral density
    sn_curve : SNCurveBase
        S-N curve for analysis

    Returns
    -------
    pd.DataFrame
        Successful result rows. The errors attribute in DataFrame.attrs maps
        each unsuccessful method name to its exception type and message.
    """
    methods = [
        NarrowBandMethod(),
        DirlikMethod(),
        TovoBenasciuttiMethod(),
        SingleMomentMethod()
    ]

    results = []
    errors = {}

    for method in methods:
        try:
            result = method.calculate_damage_rate(frequency, psd, sn_curve)
            results.append({
                'method': result.method,
                'damage_rate': result.damage_rate,
                'fatigue_life': result.fatigue_life,
                'equivalent_stress': result.equivalent_stress,
                'cycles_per_second': result.expected_cycles_per_second
            })
        except Exception as e:
            errors[method.name] = f"{type(e).__name__}: {e}"
            logger.error(f"Error in {method.name}: {e}")

    comparison = pd.DataFrame(results)
    comparison.attrs["errors"] = errors
    return comparison


if __name__ == "__main__":
    # Example usage and testing
    import matplotlib.pyplot as plt
    from .sn_curves import get_dnv_curve

    # Create test PSD (broadband random process)
    freq = np.linspace(1, 100, 1000)

    # White noise with resonance peak
    psd_base = 1e-3 * np.ones_like(freq)  # Base level

    # Add resonance peak at 20 Hz
    resonance_freq = 20.0
    Q = 50  # Quality factor
    resonance_peak = 1.0 / (1 + Q**2 * (freq/resonance_freq - resonance_freq/freq)**2)
    psd = psd_base + 0.1 * resonance_peak

    # Get S-N curve
    sn_curve = get_dnv_curve('D')

    # Compare methods
    comparison = compare_frequency_methods(freq, psd, sn_curve)

    print("Frequency Domain Fatigue Analysis Comparison:")
    print(comparison)

    # Test response PSD calculation
    calc = ResponsePSDCalculator()

    # SDOF system at resonance
    H = calc.sdof_transfer_function(freq, 20.0, 0.05)
    freq_resp, psd_resp = calc.calculate_response_psd(freq, psd, np.abs(H) ** 2)

    # Plot results
    fig, (ax1, ax2) = plt.subplots(2, 1, figsize=(10, 8))

    # Input and response PSD
    ax1.loglog(freq, psd, 'b-', label='Input PSD')
    ax1.loglog(freq_resp, psd_resp, 'r-', label='Response PSD')
    ax1.set_xlabel('Frequency (Hz)')
    ax1.set_ylabel('PSD')
    ax1.set_title('Input vs Response PSD')
    ax1.legend()
    ax1.grid(True, alpha=0.3)

    # Transfer function
    ax2.loglog(freq, np.abs(H)**2)
    ax2.set_xlabel('Frequency (Hz)')
    ax2.set_ylabel('|H(f)|²')
    ax2.set_title('Transfer Function')
    ax2.grid(True, alpha=0.3)

    plt.tight_layout()
    plt.show()

    print("Frequency domain fatigue module test completed successfully!")
