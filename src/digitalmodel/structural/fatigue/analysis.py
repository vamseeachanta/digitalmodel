"""
Fatigue Analysis Engine
=======================

This module provides a comprehensive fatigue analysis engine that integrates
S-N curves, damage accumulation, rainflow counting, and frequency domain methods
into a unified interface for structural fatigue assessment.

Key Features:
- Complete fatigue analysis workflow
- Time-domain and frequency-domain analysis
- Multiple S-N curve standards and custom curves
- Various damage accumulation methods
- Statistical analysis and safety assessments
- Engineering validation and quality checks
- Comprehensive reporting and visualization

Legacy Code Integration:
- Migrated multi-slope S-N curve calculations
- Enhanced linear slope calculations
- Improved shear data analysis methods
- Preserved engineering accuracy

Author: Digital Model Team
Version: 2.0.0
"""

import numpy as np
import pandas as pd
from typing import Dict, Optional, Union, Tuple, List, Literal, Any
from dataclasses import dataclass, field
from pathlib import Path
import logging
import copy
import math
import json
from datetime import datetime
import warnings

from digitalmodel.common.limits import within_limit
from digitalmodel.common.validate import (
    finite_values, non_negative, non_negative_values, positive, real_values,
)
from digitalmodel.reporting.display import NOT_EVALUATED

# np.trapezoid was added in NumPy 2.0; fall back to np.trapz for 1.x

from .sn_curves import (
    SNCurveBase, PowerLawSNCurve, BilinearSNCurve, StandardSNCurves,
    get_dnv_curve, get_api_curve, get_bs_curve, MaterialProperties,
    MeanStressCorrection, ThicknessCorrection
)
from .damage_accumulation import (
    DamageAccumulationBase, LinearDamageAccumulation, ModifiedMinersRule,
    NonlinearDamageAccumulation, LoadCycle, DamageState, CriticalPlaneAnalysis
)
from .rainflow import RainflowCounter, RainflowParameters, rainflow_count
from .frequency_domain import (
    FrequencyDomainBase, DirlikMethod, TovoBenasciuttiMethod,
    NarrowBandMethod, ResponsePSDCalculator
)

_trapezoid = getattr(np, "trapezoid", None) or np.trapz

logger = logging.getLogger(__name__)

# Type aliases
AnalysisInput = Union[np.ndarray, pd.Series, pd.DataFrame]
AnalysisResults = Dict[str, Any]


def _positive(name, value):
    try:
        return positive(name, value)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc


def _history(name, values):
    data = finite_values(name, values)
    # A single DataFrame column is one channel, also when adding mean stress.
    return data[:, 0] if data.ndim == 2 and data.shape[1] == 1 else data


def _is_missing(value: Any) -> bool:
    """True for None and for a NaN of a real-number scalar: float, NumPy
    scalars and Decimal (anything ``float()`` accepts, strings excluded)."""
    if value is None:
        return True
    if isinstance(value, (str, bytes)):
        return False
    try:
        return math.isnan(float(value))
    except (TypeError, ValueError, OverflowError):
        return False


def _side(value: float, limit: float) -> int:
    """-1, 0 or 1: ``value`` below, at (to within_limit's tolerance) or above ``limit``."""
    if within_limit(value, limit) and within_limit(limit, value):
        return 0
    return -1 if value < limit else 1


def _shown(value: Any, digits: int, limits: Tuple[float, ...], max_digits: int = 12) -> str:
    """Report text of a result: 'not evaluated' when missing; otherwise ``digits``
    decimals, plus as many more as are needed for the shown number to sit on the
    same side of every one of ``limits`` as the full value does (#5438)."""
    if _is_missing(value):
        return NOT_EVALUATED
    value = float(value)
    if not math.isfinite(value):
        return f"{value:.{digits}f}"
    sides = [_side(value, limit) for limit in limits]
    for n in range(digits, max_digits + 1):
        shown = round(value, n)
        if all(_side(shown, limit) == side for limit, side in zip(limits, sides)):
            return f"{shown:.{n}f}"
    return repr(value)


@dataclass
class FatigueAnalysisConfig:
    """Configuration for fatigue analysis"""
    # S-N curve settings
    sn_standard: str = 'DNV'
    sn_curve_class: str = 'D'
    custom_sn_curve: Optional[SNCurveBase] = None
    thickness: Optional[float] = None

    # Material properties
    material: Optional[MaterialProperties] = None

    # Analysis method
    analysis_method: Literal['time_domain', 'frequency_domain', 'both'] = 'time_domain'

    # Damage accumulation
    damage_method: Literal['linear', 'modified_miners', 'nonlinear'] = 'linear'
    nonlinear_model: str = 'marco_starkey'
    mean_stress_correction: Optional[str] = None

    # Rainflow counting
    rainflow_gate_value: float = 0.05
    rainflow_gate_type: str = 'relative'

    # Frequency domain settings
    frequency_method: str = 'dirlik'

    # Safety and validation
    safety_factor_target: float = 2.0
    validation_checks: bool = True

    # Output settings
    detailed_output: bool = True
    generate_plots: bool = False


@dataclass
class FatigueValidationResults:
    """Results from engineering validation checks"""
    is_valid: bool = True
    warnings: List[str] = field(default_factory=list)
    errors: List[str] = field(default_factory=list)
    recommendations: List[str] = field(default_factory=list)

    def add_warning(self, message: str):
        """Add validation warning"""
        self.warnings.append(message)

    def add_error(self, message: str):
        """Add validation error"""
        self.errors.append(message)
        self.is_valid = False

    def add_recommendation(self, message: str):
        """Add engineering recommendation"""
        self.recommendations.append(message)


class MultislopeSNCurve(SNCurveBase):
    """
    Multi-slope S-N curve implementation based on legacy code patterns

    Supports up to 4 different slopes with transition points, matching
    the structure found in the legacy FatigueBasiccurve.py module.
    """

    def __init__(self,
                 name: str,
                 slopes: List[float],
                 constants: List[float],
                 transition_cycles: List[float],
                 fatigue_limit: float = 0.0,
                 material: Optional[MaterialProperties] = None):
        """
        Initialize multi-slope S-N curve

        Parameters
        ----------
        name : str
            Nonempty curve identifier.
        slopes : list of float
            Nonempty vector of positive finite exponents.
        constants : list of float
            One positive finite power-law coefficient per slope.
        transition_cycles : list of float
            Strictly increasing positive finite counts, one per slope change
            with an optional endpoint for the last law.
        fatigue_limit : float, default=0.0
            Finite nonnegative constant amplitude fatigue limit in MPa.
        material : MaterialProperties, optional
            Material properties
        """
        if not isinstance(name, str) or not name.strip():
            raise ValueError("name must be a nonempty string")
        if material is not None and not isinstance(material, MaterialProperties):
            raise ValueError("material must be MaterialProperties or None")
        super().__init__(name, material)

        # Validate every law before computing knees. A NaN root would otherwise
        # fail the comparison with the fatigue limit and imply infinite life.
        exponents = finite_values("slopes", slopes)
        coefficients = finite_values("constants", constants)
        transitions = finite_values("transition_cycles", transition_cycles)
        if exponents.ndim != 1 or not exponents.size or coefficients.shape != exponents.shape:
            raise ValueError("slopes and constants must be matching nonempty vectors")
        if np.any(exponents <= 0) or np.any(coefficients <= 0):
            raise ValueError("slopes and constants must be positive")
        if (
            transitions.ndim != 1
            or transitions.size not in (exponents.size - 1, exponents.size)
            or np.any(np.diff(transitions, prepend=0) <= 0)
        ):
            raise ValueError("transition_cycles must increase from zero and cover each slope change")
        try:
            self.fatigue_limit = non_negative("fatigue_limit", fatigue_limit)
        except TypeError as exc:
            raise ValueError(str(exc)) from exc

        self.slopes = exponents.tolist()
        self.constants = coefficients.tolist()
        self.transition_cycles = transitions.tolist()
        self.transition_stresses = [
            (constant / cycles) ** (1 / slope)
            for constant, slope, cycles in zip(self.constants, self.slopes, self.transition_cycles)
        ]

    def get_allowable_cycles(self, stress_range: Union[float, np.ndarray]) -> Union[float, np.ndarray]:
        """Return life for finite nonnegative real stress ranges in MPa.

        Accept a scalar or array without missing or masked entries. Ranges
        at or below the fatigue limit have infinite life.
        """
        S = non_negative_values("stress_range", stress_range)
        scalar_input = S.ndim == 0
        if scalar_input:
            S = S.reshape(1)

        N = np.zeros_like(S)

        # Below fatigue limit - set to infinite life first
        below_limit = S <= self.fatigue_limit
        N[below_limit] = np.inf

        # Above fatigue limit - calculate using appropriate slope
        above_limit = S > self.fatigue_limit

        # Apply appropriate slope based on stress level
        for i in range(len(self.slopes)):
            if i == 0:
                # First slope for high stress (above first transition stress)
                if len(self.transition_stresses) > 0:
                    mask = above_limit & (S > self.transition_stresses[0])
                else:
                    mask = above_limit
            elif i < len(self.transition_stresses):
                # Intermediate slopes (between transition stresses)
                mask = above_limit & (S <= self.transition_stresses[i-1]) & (S > self.transition_stresses[i])
            else:
                # Last slope for low stress (below last transition stress but above fatigue limit)
                if self.transition_stresses:
                    mask = above_limit & (S <= self.transition_stresses[-1])
                else:
                    mask = above_limit

            if np.any(mask):
                N[mask] = self.constants[i] * (S[mask] ** (-self.slopes[i]))

        return float(N[0]) if scalar_input else N

    def get_stress_range(self, cycles: Union[float, np.ndarray]) -> Union[float, np.ndarray]:
        """Return the largest range meeting each positive real cycle count.

        Accept a scalar or array of positive real counts, including an empty
        array. Positive infinity requests the fatigue limit. Object arrays
        must be finite. Missing and masked counts are invalid.

        At a jump in life, a knee can qualify even without an exact inverse.
        If no law qualifies above the fatigue limit, return that limit.
        """
        N = real_values("cycles", cycles)
        if np.isposinf(N).any() and np.asarray(cycles).dtype.kind == "O":
            raise ValueError("cycles in object arrays must be finite")
        if not np.all(N > 0):
            raise ValueError("cycles must be positive or +inf")

        # Each law applies on (lower, upper]. A jump in life can leave no
        # exact inverse, or give two, so consider the best range on each law.
        knees = self.transition_stresses
        if len(knees) < len(self.slopes) - 1 or any(a <= b for a, b in zip(knees, knees[1:])):
            raise ValueError("inverse requires decreasing transition stresses")
        best = np.full_like(N, self.fatigue_limit)
        upper = np.inf
        for i, (constant, slope) in enumerate(zip(self.constants, self.slopes, strict=True)):
            # These public lists can be edited after construction.
            constant = positive("constants", constant)
            slope = positive("slopes", slope)
            lower = knees[i] if i < len(knees) else self.fatigue_limit
            candidate = np.minimum(upper, (constant / N) ** (1 / slope))
            # A rounded root can fall just above the allowable range. Step
            # down within this interval only, checking the actual forward law.
            for _ in range(16):
                eligible = candidate > np.maximum(lower, best)
                if not np.any(eligible):
                    break
                life = self.get_allowable_cycles(candidate)
                best = np.where(eligible & (life >= N), candidate, best)
                if not np.any(eligible & (life < N)):
                    break
                candidate = np.nextafter(candidate, 0.0)
            else:
                raise ValueError("could not verify inverse stress against allowable cycles")
            upper = lower
        return float(best) if N.ndim == 0 else best


class FatigueAnalysisEngine:
    """
    Comprehensive fatigue analysis engine

    Provides a unified interface for fatigue analysis incorporating
    lessons learned from legacy code while using modern implementations.
    """

    def __init__(self, config: Optional[FatigueAnalysisConfig] = None):
        """
        Initialize fatigue analysis engine

        Parameters
        ----------
        config : FatigueAnalysisConfig, optional
            Analysis configuration. If None, uses defaults.
        """
        self.config = config or FatigueAnalysisConfig()
        self.results_history: List[AnalysisResults] = []
        self.validation_history: List[FatigueValidationResults] = []

        # Initialize components
        self._setup_sn_curve()
        self._setup_damage_calculator()
        self._setup_rainflow_counter()

    def _setup_sn_curve(self):
        """Setup S-N curve based on configuration"""
        if self.config.custom_sn_curve:
            self.sn_curve = self.config.custom_sn_curve
        else:
            if self.config.thickness is not None:
                _positive("thickness", self.config.thickness)
            # Get standard curve
            if self.config.sn_standard.upper() == 'DNV':
                self.sn_curve = get_dnv_curve(self.config.sn_curve_class, self.config.thickness)
                return
            elif self.config.sn_standard.upper() == 'API':
                self.sn_curve = get_api_curve(self.config.sn_curve_class)
            elif self.config.sn_standard.upper() == 'BS':
                self.sn_curve = get_bs_curve(self.config.sn_curve_class)
            else:
                raise ValueError(f"Unknown S-N standard: {self.config.sn_standard}")

            # Apply thickness correction if specified
            if self.config.thickness and self.config.thickness != 25.0:
                self.sn_curve = ThicknessCorrection.apply_thickness_effect(
                    self.sn_curve, self.config.thickness
                )

    def _setup_damage_calculator(self):
        """Setup damage accumulation calculator"""
        if self.config.mean_stress_correction and self.config.damage_method != 'linear':
            raise ValueError(
                "mean_stress_correction is applied by damage_method 'linear' only, "
                f"not {self.config.damage_method!r}"
            )
        if self.config.damage_method == 'linear':
            self.damage_calculator = LinearDamageAccumulation(
                mean_stress_correction=self.config.mean_stress_correction
            )
        elif self.config.damage_method == 'modified_miners':
            self.damage_calculator = ModifiedMinersRule()
        elif self.config.damage_method == 'nonlinear':
            self.damage_calculator = NonlinearDamageAccumulation(
                model=self.config.nonlinear_model
            )
        else:
            raise ValueError(f"Unknown damage method: {self.config.damage_method}")

    def _setup_rainflow_counter(self):
        """Setup rainflow counting parameters"""
        self.rainflow_params = RainflowParameters(
            gate_value=self.config.rainflow_gate_value,
            gate_type=self.config.rainflow_gate_type,
            small_cycle_removal=True,
            cycle_combination=True
        )
        self.rainflow_counter = RainflowCounter(self.rainflow_params)

    def analyze_time_series(self,
                           stress_time_series: AnalysisInput,
                           time: Optional[np.ndarray] = None,
                           mean_stress: Optional[AnalysisInput] = None) -> AnalysisResults:
        """
        Perform complete time-domain fatigue analysis

        Parameters
        ----------
        stress_time_series : array-like
            Stress time series data
        time : array-like, optional
            Time vector. If None, assumes unit spacing.
        mean_stress : array-like, optional
            Mean stress time series to add. If None, the stress is complete.

        Returns
        -------
        AnalysisResults
            Comprehensive analysis results

        Notes
        -----
        ``mean_stress`` is added to the stress before counting. With a
        ``mean_stress_correction`` configured, each cycle is corrected with its
        own counted mean.
        """
        logger.info("Starting time-domain fatigue analysis")

        stress = _history("stress_time_series", stress_time_series)
        if time is not None:
            time = _history("time", time)
        if mean_stress is not None:
            mean_stress = _history("mean_stress", mean_stress)
        validation = self._validate_time_series_input(stress, time, mean_stress)
        if not validation.is_valid:
            raise ValueError(f"Input validation failed: {validation.errors}")

        if time is None:
            time = np.arange(len(stress))
        if mean_stress is not None:
            stress = stress + mean_stress

        # Perform rainflow counting
        logger.info("Performing rainflow cycle counting")
        cycles_result = self.rainflow_counter.count_cycles(stress)
        if self.config.mean_stress_correction:
            cycles_result['cycles'] = self.rainflow_counter.extract_cycles_with_means(stress)

        cycles_df = cycles_result['cycles']

        # Calculate fatigue damage
        logger.info("Calculating fatigue damage")
        damage_result = self.damage_calculator.calculate_damage(cycles_df, self.sn_curve)

        # Perform additional analysis
        analysis_stats = self._calculate_analysis_statistics(stress, cycles_df, damage_result)

        # Engineering validation
        engineering_validation = self._perform_engineering_validation(
            stress, cycles_df, damage_result
        )

        # Compile results
        results = {
            'analysis_type': 'time_domain',
            'timestamp': datetime.now().isoformat(),
            # A copy: a later change to self.config must not alter this result (#5925 review).
            'configuration': copy.copy(self.config),
            'input_statistics': {
                'n_points': len(stress),
                'duration': float(time[-1] - time[0]) if len(time) > 1 else 0.0,
                'sampling_rate': (len(stress) - 1) / (time[-1] - time[0]),
                'stress_range': (float(np.min(stress)), float(np.max(stress))),
                'stress_std': float(np.std(stress)),
                'stress_mean': float(np.mean(stress))
            },
            'rainflow_results': cycles_result,
            'damage_results': damage_result,
            'analysis_statistics': analysis_stats,
            'validation': engineering_validation,
            'sn_curve_info': {
                'name': self.sn_curve.name,
                'type': type(self.sn_curve).__name__
            }
        }

        # Store in history
        self.results_history.append(results)
        self.validation_history.append(engineering_validation)

        logger.info("Time-domain fatigue analysis completed")
        return results

    def analyze_psd(self,
                   stress_psd: np.ndarray,
                   frequency: np.ndarray,
                   duration: float = 3600.0) -> AnalysisResults:
        """
        Perform frequency-domain fatigue analysis

        Parameters
        ----------
        stress_psd : np.ndarray
            Power spectral density of stress
        frequency : np.ndarray
            Frequency vector (Hz)
        duration : float, default=3600.0
            Analysis duration in seconds

        Returns
        -------
        AnalysisResults
            Frequency-domain analysis results
        """
        logger.info("Starting frequency-domain fatigue analysis")

        # Validate inputs
        duration = _positive("duration", duration)
        stress_psd = finite_values("stress_psd", stress_psd)
        frequency = finite_values("frequency", frequency)
        validation = self._validate_psd_input(stress_psd, frequency)
        if not validation.is_valid:
            raise ValueError(f"Input validation failed: {validation.errors}")

        # Setup frequency domain method
        if self.config.frequency_method.lower() == 'dirlik':
            freq_method = DirlikMethod()
        elif self.config.frequency_method.lower() == 'tovo_benasciutti':
            freq_method = TovoBenasciuttiMethod()
        elif self.config.frequency_method.lower() == 'narrow_band':
            freq_method = NarrowBandMethod()
        else:
            raise ValueError(f"Unknown frequency method: {self.config.frequency_method}")

        # Calculate spectral moments and damage
        logger.info(f"Using {self.config.frequency_method} method")
        freq_result = freq_method.calculate_damage_rate(frequency, stress_psd, self.sn_curve)

        # Extract values from FrequencyDomainResult dataclass
        damage_rate = freq_result.damage_rate
        equivalent_cycles_per_sec = freq_result.expected_cycles_per_second

        # Scale by duration
        total_damage = damage_rate * duration
        safety_factor = 1.0 / total_damage if total_damage > 0 else np.inf
        total_equivalent_cycles = equivalent_cycles_per_sec * duration

        # Convert dataclass to dict for validation and storage
        freq_result_dict = {
            'method': freq_result.method,
            'damage_rate': freq_result.damage_rate,
            'expected_cycles_per_second': freq_result.expected_cycles_per_second,
            'fatigue_life': freq_result.fatigue_life,
            'equivalent_stress': freq_result.equivalent_stress,
            'spectral_moments': {
                'm0': freq_result.spectral_moments.m0,
                'm1': freq_result.spectral_moments.m1,
                'm2': freq_result.spectral_moments.m2,
                'm4': freq_result.spectral_moments.m4,
                'irregularity_factor': freq_result.spectral_moments.nu
            },
            'parameters': freq_result.parameters
        }

        # Engineering validation for frequency domain
        engineering_validation = self._perform_frequency_validation(
            stress_psd, frequency, freq_result_dict
        )

        self._check_safety_factor(engineering_validation, safety_factor)

        # Compile results
        results = {
            'analysis_type': 'frequency_domain',
            'timestamp': datetime.now().isoformat(),
            # A copy: a later change to self.config must not alter this result (#5925 review).
            'configuration': copy.copy(self.config),
            'input_statistics': {
                'frequency_range': (float(frequency[0]), float(frequency[-1])),
                'n_frequency_points': len(frequency),
                'peak_frequency': float(frequency[np.argmax(stress_psd)]),
                'rms_stress': float(np.sqrt(_trapezoid(stress_psd, frequency))),
                'duration': duration
            },
            'frequency_results': freq_result_dict,
            'damage_results': {
                'method': f"Frequency Domain - {self.config.frequency_method}",
                'damage_rate': damage_rate,
                'total_damage': total_damage,
                'safety_factor': safety_factor,
                'equivalent_cycles_total': total_equivalent_cycles,
                'equivalent_cycles_per_sec': equivalent_cycles_per_sec
            },
            'validation': engineering_validation,
            'sn_curve_info': {
                'name': self.sn_curve.name,
                'type': type(self.sn_curve).__name__
            }
        }

        # Store in history
        self.results_history.append(results)
        self.validation_history.append(engineering_validation)

        logger.info("Frequency-domain fatigue analysis completed")
        return results

    def calculate_high_stress_range_life(self, stress_ranges: List[float]) -> Dict[str, Dict]:
        """
        Calculate fatigue life for specific high stress ranges

        This method recreates the functionality from LinearslopeCal.py
        for calculating life at specific stress levels.

        Parameters
        ----------
        stress_ranges : list of float
            Nonnegative ranges (MPa) with at least one positive value.
            Zero has infinite life and is omitted from the table.

        Returns
        -------
        dict
            Life calculations for each stress range
        """
        logger.info("Calculating high stress range fatigue life")

        results = {}

        safety_factor = _positive("safety_factor_target", self.config.safety_factor_target)
        ranges = non_negative_values("stress_ranges", stress_ranges)
        if ranges.ndim != 1 or not np.any(ranges > 0):
            raise ValueError("stress_ranges must be a vector with at least one positive range")
        for stress_range in stress_ranges:
            if stress_range == 0:
                continue

            # Get allowable cycles from S-N curve
            N_allowable = self.sn_curve.get_allowable_cycles(stress_range)

            # Calculate safety factors
            N_design = N_allowable / safety_factor if np.isfinite(N_allowable) else np.inf

            results[f"{stress_range}_MPa"] = {
                'stress_range': stress_range,
                'allowable_cycles': float(N_allowable),
                'design_cycles': float(N_design),
                'safety_factor': safety_factor,
                'is_above_fatigue_limit': stress_range > self.sn_curve.fatigue_limit,
                'fatigue_limit': self.sn_curve.fatigue_limit
            }

        return results

    def analyze_shear_data(self,
                          high_stress: float = 1000.0,
                          low_stress_range: Tuple[float, float] = (1.0, 16.0)) -> Dict[str, Any]:
        """
        Perform shear data analysis similar to Shear7dataCal.py

        Parameters
        ----------
        high_stress : float, default=1000.0
            High stress range for analysis (MPa)
        low_stress_range : tuple, default=(1.0, 16.0)
            Nonnegative endpoints (MPa). Zero is omitted after interpolation.

        Returns
        -------
        dict
            Shear analysis results
        """
        logger.info("Performing shear data analysis")

        high_stress = _positive("high_stress", high_stress)
        low_stress_range = non_negative_values("low_stress_range", low_stress_range)
        if low_stress_range.shape != (2,):
            raise ValueError("low_stress_range requires two nonnegative endpoints")

        # High stress range calculation
        high_stress_cycles = self.sn_curve.get_allowable_cycles(high_stress)

        # Low stress range calculations
        low_stress_values = np.linspace(low_stress_range[0], low_stress_range[1], 15)
        low_stress_results = []

        for low_stress in low_stress_values[low_stress_values > 0]:
            cycles = self.sn_curve.get_allowable_cycles(low_stress)
            low_stress_results.append({
                'stress': float(low_stress),
                'cycles': float(cycles),
                'is_finite': np.isfinite(cycles)
            })

        results = {
            'high_stress_analysis': {
                'stress_range': high_stress,
                'allowable_cycles': float(high_stress_cycles),
                'is_finite': np.isfinite(high_stress_cycles)
            },
            'low_stress_analysis': low_stress_results,
            'curve_characteristics': {
                'fatigue_limit': self.sn_curve.fatigue_limit,
                'curve_name': self.sn_curve.name
            }
        }

        return results

    def _validate_time_series_input(self,
                                  stress: AnalysisInput,
                                  time: Optional[np.ndarray],
                                  mean_stress: Optional[AnalysisInput]) -> FatigueValidationResults:
        """Validate time series input data"""
        validation = FatigueValidationResults()

        # Check stress data
        stress_arr = np.asarray(stress)
        if stress_arr.ndim != 1 or len(stress_arr) < 10:
            validation.add_error("Stress time series requires at least 10 points in one dimension")
            return validation

        if not np.all(np.isfinite(stress_arr)):
            validation.add_error("Stress time series contains NaN or infinite values")

        # Check time vector if provided
        if time is not None:
            time_arr = np.asarray(time)
            if time_arr.shape != stress_arr.shape:
                validation.add_error("Time vector length must match stress data length")

            elif not np.all(np.diff(time_arr) > 0):
                validation.add_error("Time vector is not strictly increasing")

        # Check mean stress if provided
        if mean_stress is not None:
            mean_arr = np.asarray(mean_stress)
            if mean_arr.shape != stress_arr.shape:
                validation.add_error("Mean stress length must match stress data length")

        # Engineering checks
        stress_range = np.max(stress_arr) - np.min(stress_arr)
        if stress_range < 1.0:
            validation.add_warning("Very small stress range detected - check units (MPa expected)")

        if stress_range > 1000.0:
            validation.add_warning("Very large stress range detected - verify data scaling")

        return validation

    def _validate_psd_input(self,
                           psd: np.ndarray,
                           frequency: np.ndarray) -> FatigueValidationResults:
        """Validate PSD input data"""
        validation = FatigueValidationResults()

        if frequency.ndim != 1 or len(frequency) < 2 or psd.ndim != 1:
            validation.add_error("PSD and frequency need at least two bins in one dimension")
            return validation
        if len(psd) != len(frequency):
            validation.add_error("PSD and frequency arrays must have same length")

        if not np.all(psd >= 0):
            validation.add_error("PSD values must be non-negative")

        if not np.all(frequency >= 0):
            validation.add_error("Frequency values must be non-negative")

        if frequency[0] > 0.01:
            validation.add_warning("PSD starts at high frequency - may miss low-frequency content")

        if frequency[-1] < 10.0:
            validation.add_warning("PSD ends at low frequency - may miss high-frequency content")

        return validation

    def _calculate_analysis_statistics(self,
                                     stress: np.ndarray,
                                     cycles: pd.DataFrame,
                                     damage_result: Dict) -> Dict[str, Any]:
        """Calculate additional analysis statistics"""
        stats = {}

        # Stress statistics
        stats['stress_statistics'] = {
            'mean': float(np.mean(stress)),
            'std': float(np.std(stress)),
            'skewness': float(self._calculate_skewness(stress)),
            'kurtosis': float(self._calculate_kurtosis(stress)),
            'range': float(np.max(stress) - np.min(stress))
        }

        # Cycle statistics
        if len(cycles) > 0:
            stats['cycle_statistics'] = {
                'total_cycles': float(cycles['count'].sum()),
                'unique_ranges': len(cycles),
                'max_range': float(cycles['range'].max()),
                'min_range': float(cycles['range'].min()),
                'mean_range': float(np.average(cycles['range'], weights=cycles['count'])),
                'most_damaging_range': None,
            }

        # Damage distribution
        if 'damage_contributions' in damage_result:
            contributions = damage_result['damage_contributions']
            if contributions:
                damages = [c['damage_increment'] for c in contributions]

                governing = contributions[int(np.argmax(damages))]
                stats['cycle_statistics']['most_damaging_range'] = self._observed_range(
                    cycles, governing)
                stats['damage_distribution'] = {
                    'max_contribution': float(np.max(damages)),
                    'top_10_percent_contribution': float(
                        np.sum(sorted(damages, reverse=True)[:max(1, len(damages)//10)])
                    ),
                    # The range the S-N curve saw, after any mean stress correction.
                    'most_damaging_stress': float(governing['stress_range']),
                }

        return stats

    def _observed_range(self, cycles: pd.DataFrame, governing: Dict) -> float:
        """Observed rainflow range of the counted row that gives ``governing``.

        The damage calculator records the range after mean stress correction.
        The same correction is applied to every row here, and the first row
        with that corrected range and count is the governing row.
        """
        corrected = cycles
        if getattr(self.damage_calculator, 'mean_stress_correction', None):
            corrected = self.damage_calculator._apply_mean_stress_correction(
                cycles, self.sn_curve)
        match = ((corrected['range'].to_numpy(float) == governing['stress_range'])
                 & (corrected['count'].to_numpy(float) == governing['cycles_applied']))
        if not match.any():
            raise RuntimeError("governing damage contribution matches no cycle row")
        return float(cycles['range'].to_numpy(float)[np.argmax(match)])

    def _perform_engineering_validation(self,
                                      stress: np.ndarray,
                                      cycles: pd.DataFrame,
                                      damage_result: Dict) -> FatigueValidationResults:
        """Perform engineering validation checks"""
        validation = FatigueValidationResults()

        # Check damage level
        total_damage = damage_result.get('total_damage', 0.0)
        if not within_limit(total_damage, 1.0):
            validation.add_warning("Total damage exceeds 1.0 - structure may have failed")
        elif total_damage > 0.5:
            validation.add_warning("High damage level detected - detailed inspection recommended")

        # Check safety factor
        safety_factor = damage_result.get('safety_factor', np.inf)
        self._check_safety_factor(validation, safety_factor)

        # Check stress levels
        if len(cycles) > 0:
            max_stress = cycles['range'].max()
            if hasattr(self.sn_curve, 'material') and self.sn_curve.material:
                yield_stress = self.sn_curve.material.yield_strength
                if max_stress > 0.8 * yield_stress:
                    validation.add_warning("High stress levels approaching yield strength")

        # Check for fatigue limit exceedance
        above_limit_cycles = cycles[cycles['range'] > self.sn_curve.fatigue_limit]
        if len(above_limit_cycles) > 0:
            total_above_limit = above_limit_cycles['count'].sum()
            total_cycles = cycles['count'].sum()
            percent_above = (total_above_limit / total_cycles) * 100

            if percent_above > 50:
                validation.add_warning(
                    f"{percent_above:.1f}% of cycles exceed fatigue limit"
                )

        # Add recommendations
        if not validation.is_valid:
            validation.add_recommendation("Review the failed safety factor before acceptance")
        elif total_damage < 0.1:
            validation.add_recommendation("Structure in good condition - maintain regular inspection schedule")
        elif total_damage < 0.5:
            validation.add_recommendation("Consider increased inspection frequency")
        else:
            validation.add_recommendation("Detailed structural assessment recommended")

        return validation

    def _check_safety_factor(self, validation, safety_factor):
        target = _positive("safety_factor_target", self.config.safety_factor_target)
        if not within_limit(target, safety_factor):
            validation.add_error(
                f"Safety factor {_shown(safety_factor, 2, (target,))} below target {target}"
            )
        elif safety_factor < target * 1.5:
            validation.add_warning("Safety factor close to minimum acceptable level")

    def _perform_frequency_validation(self,
                                    psd: np.ndarray,
                                    frequency: np.ndarray,
                                    freq_result: Dict) -> FatigueValidationResults:
        """Perform frequency domain specific validation"""
        validation = FatigueValidationResults()

        # Check PSD characteristics
        rms_stress = np.sqrt(_trapezoid(psd, frequency))
        peak_freq = frequency[np.argmax(psd)]

        if rms_stress > 100:
            validation.add_warning("High RMS stress level detected")

        if peak_freq > 50:
            validation.add_warning("High frequency content may indicate measurement noise")

        # Check spectral parameters
        if 'spectral_moments' in freq_result:
            moments = freq_result['spectral_moments']
            if moments.get('irregularity_factor', 1) < 0.9:
                validation.add_warning("Highly irregular spectrum - may need time domain analysis")

        return validation

    @staticmethod
    def _calculate_skewness(data: np.ndarray) -> float:
        """Calculate skewness of data"""
        if len(data) < 3:
            return 0.0

        mean = np.mean(data)
        std = np.std(data)
        if std == 0:
            return 0.0

        return np.mean(((data - mean) / std) ** 3)

    @staticmethod
    def _calculate_kurtosis(data: np.ndarray) -> float:
        """Calculate kurtosis of data"""
        if len(data) < 4:
            return 0.0

        mean = np.mean(data)
        std = np.std(data)
        if std == 0:
            return 0.0

        return np.mean(((data - mean) / std) ** 4) - 3.0

    def generate_report(self,
                       analysis_result: AnalysisResults,
                       output_path: Optional[Path] = None) -> str:
        """
        Generate comprehensive analysis report

        Parameters
        ----------
        analysis_result : dict
            Results from fatigue analysis
        output_path : Path, optional
            Path to save report. If None, returns as string.

        Returns
        -------
        str
            Report content (if output_path is None)
        """
        report_lines = []

        # Header
        report_lines.extend([
            "=" * 80,
            "FATIGUE ANALYSIS REPORT",
            "=" * 80,
            f"Generated: {datetime.now().strftime('%Y-%m-%d %H:%M:%S')}",
            f"Analysis Type: {analysis_result['analysis_type'].upper()}",
            ""
        ])

        # Configuration
        config = analysis_result['configuration']
        report_lines.extend([
            "ANALYSIS CONFIGURATION",
            "-" * 40,
            f"S-N Curve: {config.sn_standard}-{config.sn_curve_class}",
            f"Damage Method: {config.damage_method}",
            f"Analysis Method: {config.analysis_method}",
            ""
        ])

        # Input Statistics
        input_stats = analysis_result['input_statistics']
        report_lines.extend([
            "INPUT DATA SUMMARY",
            "-" * 40
        ])

        if analysis_result['analysis_type'] == 'time_domain':
            report_lines.extend([
                f"Data Points: {input_stats['n_points']:,}",
                f"Duration: {input_stats['duration']:.2f} seconds",
                f"Stress Range: {input_stats['stress_range'][0]:.1f} to {input_stats['stress_range'][1]:.1f} MPa",
                f"Mean Stress: {input_stats['stress_mean']:.2f} MPa",
                f"Stress Std Dev: {input_stats['stress_std']:.2f} MPa",
                ""
            ])
        else:  # frequency_domain
            report_lines.extend([
                f"Frequency Range: {input_stats['frequency_range'][0]:.3f} to {input_stats['frequency_range'][1]:.1f} Hz",
                f"Peak Frequency: {input_stats['peak_frequency']:.2f} Hz",
                f"RMS Stress: {input_stats['rms_stress']:.2f} MPa",
                f"Duration: {input_stats['duration']:.0f} seconds",
                ""
            ])

        # Damage Results
        damage_result = analysis_result['damage_results']
        total_damage = damage_result.get('total_damage')
        # A missing damage leaves no safety factor or life fraction (#5438):
        # analyze_psd stores inf for a NaN damage, which must not read as safe.
        missing = _is_missing(total_damage)
        safety_factor = None if missing else damage_result.get('safety_factor')
        life_used = None if missing else damage_result.get('life_fraction_used')
        report_lines.extend([
            "FATIGUE DAMAGE ASSESSMENT",
            "-" * 40,
            f"Total Damage: {_shown(total_damage, 6, (1.0,))}",
            # The target the result was calculated with, not this writer's (#5925 review).
            "Safety Factor: "
            f"{_shown(safety_factor, 2, (1.0, config.safety_factor_target))}",
            # float before scaling: 100 * np.int32(2**30) wraps to 0 (#5925 review).
            "Life Fraction Used: "
            f"{_shown(None if _is_missing(life_used) else 100.0 * float(life_used), 1, (100.0,))}"
            f"{'' if _is_missing(life_used) else '%'}",
            ""
        ])

        # Engineering Assessment
        factor_failed = _is_missing(safety_factor) or not within_limit(
            config.safety_factor_target, safety_factor
        )
        factor_failure = "FAIL - Required safety factor not demonstrated"
        if missing:
            assessment = "NOT EVALUATED - total damage is missing"
        elif not within_limit(total_damage, 1.0):
            assessment = "CRITICAL - Damage exceeds limit, immediate action required"
            if factor_failed:
                assessment += f". {factor_failure}"
        elif factor_failed:
            assessment = factor_failure
        elif total_damage < 0.1:
            assessment = "ACCEPTABLE - Low damage, structure is safe"
        elif total_damage < 0.5:
            assessment = "MONITOR - Moderate damage, increase inspection frequency"
        else:
            assessment = "CONCERN - High damage, detailed inspection required"

        report_lines.extend([
            "ENGINEERING ASSESSMENT",
            "-" * 40,
            f"Assessment: {assessment}",
            ""
        ])

        # Validation Results
        validation = analysis_result['validation']
        if validation.warnings or validation.errors:
            report_lines.extend([
                "VALIDATION RESULTS",
                "-" * 40
            ])

            for error in validation.errors:
                report_lines.append(f"ERROR: {error}")

            for warning in validation.warnings:
                report_lines.append(f"WARNING: {warning}")

            report_lines.append("")

        # Recommendations
        if validation.recommendations:
            report_lines.extend([
                "RECOMMENDATIONS",
                "-" * 40
            ])

            for i, rec in enumerate(validation.recommendations, 1):
                report_lines.append(f"{i}. {rec}")

            report_lines.append("")

        # Footer
        report_lines.extend([
            "=" * 80,
            "End of Report",
            "=" * 80
        ])

        report_content = "\n".join(report_lines)

        if output_path:
            with open(output_path, 'w') as f:
                f.write(report_content)
            logger.info(f"Report saved to {output_path}")
            return None
        else:
            return report_content


# Convenience functions for quick analysis
def quick_time_domain_analysis(stress_time_series: AnalysisInput,
                              sn_standard: str = 'DNV',
                              sn_curve_class: str = 'D',
                              **kwargs) -> AnalysisResults:
    """
    Quick time-domain fatigue analysis with default settings

    Parameters
    ----------
    stress_time_series : array-like
        Stress time series data
    sn_standard : str, default='DNV'
        S-N curve standard
    sn_curve_class : str, default='D'
        S-N curve class
    **kwargs
        Additional configuration parameters

    Returns
    -------
    AnalysisResults
        Analysis results
    """
    config = FatigueAnalysisConfig(
        sn_standard=sn_standard,
        sn_curve_class=sn_curve_class,
        **kwargs
    )

    engine = FatigueAnalysisEngine(config)
    return engine.analyze_time_series(stress_time_series)


def quick_frequency_domain_analysis(stress_psd: np.ndarray,
                                   frequency: np.ndarray,
                                   duration: float = 3600.0,
                                   sn_standard: str = 'DNV',
                                   sn_curve_class: str = 'D',
                                   **kwargs) -> AnalysisResults:
    """
    Quick frequency-domain fatigue analysis with default settings

    Parameters
    ----------
    stress_psd : np.ndarray
        Power spectral density of stress
    frequency : np.ndarray
        Frequency vector
    duration : float, default=3600.0
        Analysis duration in seconds
    sn_standard : str, default='DNV'
        S-N curve standard
    sn_curve_class : str, default='D'
        S-N curve class
    **kwargs
        Additional configuration parameters

    Returns
    -------
    AnalysisResults
        Analysis results
    """
    config = FatigueAnalysisConfig(
        sn_standard=sn_standard,
        sn_curve_class=sn_curve_class,
        analysis_method='frequency_domain',
        **kwargs
    )

    engine = FatigueAnalysisEngine(config)
    return engine.analyze_psd(stress_psd, frequency, duration)


if __name__ == "__main__":
    # Example usage and testing
    import matplotlib.pyplot as plt

    # Generate test data
    np.random.seed(42)
    time = np.linspace(0, 100, 10000)
    stress = 50 * np.sin(0.1 * time) + 30 * np.sin(0.5 * time) + 10 * np.random.randn(len(time))

    # Quick analysis
    logger.info("Running quick time-domain analysis")
    result = quick_time_domain_analysis(stress)

    print("=" * 60)
    print("FATIGUE ANALYSIS EXAMPLE")
    print("=" * 60)
    print(f"Total Damage: {result['damage_results']['total_damage']:.6f}")
    print(f"Safety Factor: {result['damage_results']['safety_factor']:.2f}")
    print(f"Total Cycles: {result['rainflow_results']['statistics']['total_cycles']:.0f}")
    print(f"Unique Stress Ranges: {result['rainflow_results']['statistics']['unique_ranges']}")

    # Generate and print report
    engine = FatigueAnalysisEngine()
    report = engine.generate_report(result)
    print("\n" + "=" * 60)
    print("DETAILED REPORT")
    print("=" * 60)
    print(report)

    print("\nFatigue analysis engine test completed successfully!")
