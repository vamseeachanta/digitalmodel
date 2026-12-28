"""
Stress-Strain Analysis Module

This module provides comprehensive stress-strain curve analysis including
linear elastic and nonlinear models. Migrated and modernized from legacy
stress-strain calculation code.
"""

import math
import numpy as np
from typing import Dict, List, Optional, Tuple, Union, Callable, Protocol
from dataclasses import dataclass, field, fields
from abc import ABC, abstractmethod
from enum import Enum
import logging

from digitalmodel.common.validate import finite, finite_values, non_negative, positive

logger = logging.getLogger(__name__)

# Optional scipy dependencies
try:
    from scipy.optimize import least_squares
    from scipy.interpolate import interp1d
    HAS_SCIPY = True
except ImportError:
    HAS_SCIPY = False
    logger.warning("SciPy not available. Some advanced fitting features will be disabled.")


class MaterialModel(Enum):
    """Types of material models"""
    LINEAR_ELASTIC = "linear_elastic"
    RAMBERG_OSGOOD = "ramberg_osgood"
    BILINEAR = "bilinear"
    MULTILINEAR = "multilinear"
    POWER_LAW = "power_law"


@dataclass
class MaterialProperties:
    """Enhanced material properties for stress-strain analysis"""
    elastic_modulus: float  # Pa
    yield_strength: float  # Pa
    ultimate_strength: Optional[float] = None  # Pa
    poisson_ratio: float = 0.3
    density: Optional[float] = None  # kg/m³

    # Ramberg-Osgood parameters
    ramberg_osgood_k: Optional[float] = None
    ramberg_osgood_n: Optional[float] = None

    # Additional properties
    proportional_limit: Optional[float] = None  # Pa
    fracture_strain: Optional[float] = None
    strain_hardening_exponent: Optional[float] = None

    def __post_init__(self):
        self.validate()

    def validate(self) -> None:
        """Validate material properties"""
        for prop in fields(self):
            name = prop.name
            value = getattr(self, name)
            if value is not None:
                setattr(self, name, finite(name, value))
        if self.elastic_modulus <= 0:
            raise ValueError("Elastic modulus must be positive")
        if self.yield_strength <= 0:
            raise ValueError("Yield strength must be positive")
        if self.ultimate_strength is not None and self.ultimate_strength < self.yield_strength:
            raise ValueError("Ultimate strength must be >= yield strength")
        if not 0 <= self.poisson_ratio <= 0.5:
            raise ValueError("Poisson ratio must be between 0 and 0.5")


@dataclass
class StressStrainPoint:
    """Single point on stress-strain curve"""
    strain: float
    stress: float

    def validate(self) -> None:
        """Validate stress-strain point"""
        if math.isnan(self.strain) or math.isnan(self.stress):
            raise ValueError("Strain and stress must be valid numbers")
        if self.strain < 0:
            raise ValueError("Strain must be non-negative")


@dataclass
class StressStrainCurve:
    """Complete stress-strain curve data"""
    strains: List[float] = field(default_factory=list)
    stresses: List[float] = field(default_factory=list)
    material_model: Optional[MaterialModel] = None
    fitted_parameters: Optional[Dict[str, float]] = None

    def __post_init__(self):
        self.validate()

    def validate(self) -> None:
        """Require at least two finite real pairs in strictly increasing strain order."""
        strains = finite_values("strains", self.strains)
        stresses = finite_values("stresses", self.stresses)
        if strains.ndim != 1 or stresses.ndim != 1:
            raise ValueError("strains and stresses must be one-dimensional")
        if len(strains) != len(stresses):
            raise ValueError("Strain and stress arrays must have same length")
        if len(strains) < 2:
            raise ValueError("Curve must have at least 2 points")
        if (strains[1:] <= strains[:-1]).any():
            raise ValueError("Strains must be monotonically increasing")

    def add_point(self, strain: float, stress: float) -> None:
        """Add a point to the curve"""
        point = StressStrainPoint(strain, stress)
        point.validate()

        # Insert in order
        for i, existing_strain in enumerate(self.strains):
            if strain < existing_strain:
                self.strains.insert(i, strain)
                self.stresses.insert(i, stress)
                return

        # Add at end
        self.strains.append(strain)
        self.stresses.append(stress)

    def get_stress_at_strain(self, strain: float) -> float:
        """Interpolate stress at given strain"""
        if strain < min(self.strains) or strain > max(self.strains):
            raise ValueError("Strain outside curve range")

        if HAS_SCIPY:
            interp_func = interp1d(self.strains, self.stresses, kind='linear')
            return float(interp_func(strain))
        else:
            # Simple linear interpolation without scipy
            return float(np.interp(strain, self.strains, self.stresses))

    def get_elastic_modulus(self) -> float:
        """Return the finite, positive first-segment slope in the stress units.

        Require a valid curve and assume the first two readings are elastic.
        Later readings may already be plastic and cannot replace this segment.
        """
        self.validate()  # Samples are mutable after construction.
        # Convert before subtracting to avoid fixed-width integer overflow.
        strain0, strain1 = map(float, self.strains[:2])
        stress0, stress1 = map(float, self.stresses[:2])
        return positive("initial elastic modulus", (stress1 - stress0) / (strain1 - strain0))


class StressStrainModel(ABC):
    """Abstract base class for stress-strain models"""

    @abstractmethod
    def calculate_stress(self, strain: float, **parameters) -> float:
        """Calculate stress for given strain"""
        pass

    @abstractmethod
    def calculate_strain(self, stress: float, **parameters) -> float:
        """Calculate strain for given stress"""
        pass

    @abstractmethod
    def get_parameter_names(self) -> List[str]:
        """Get list of model parameter names"""
        pass


class LinearElasticModel(StressStrainModel):
    """Linear elastic stress-strain model"""

    def calculate_stress(self, strain: float, elastic_modulus: float = None, **kwargs) -> float:
        """Calculate stress using Hooke's law"""
        if elastic_modulus is None:
            raise ValueError("Elastic modulus required")
        return elastic_modulus * strain

    def calculate_strain(self, stress: float, elastic_modulus: float = None, **kwargs) -> float:
        """Calculate strain using Hooke's law"""
        if elastic_modulus is None:
            raise ValueError("Elastic modulus required")
        return stress / elastic_modulus

    def get_parameter_names(self) -> List[str]:
        return ["elastic_modulus"]


class RambergOsgoodModel(StressStrainModel):
    """
    Ramberg-Osgood stress-strain model

    Based on legacy code: e = (sigma/E) + K*(sigma/sigma_ys)^n
    """

    def calculate_strain(self, stress: float, elastic_modulus: float = None,
                        yield_strength: float = None, k: float = None,
                        n: float = None, **kwargs) -> float:
        """
        Calculate strain using Ramberg-Osgood equation

        Args:
            stress: Applied stress (Pa)
            elastic_modulus: Elastic modulus (Pa)
            yield_strength: Yield strength (Pa)
            k: Ramberg-Osgood parameter K
            n: Ramberg-Osgood parameter n

        Returns:
            Total strain
        """
        required_params = [elastic_modulus, yield_strength, k, n]
        if any(param is None for param in required_params):
            raise ValueError("All Ramberg-Osgood parameters required")

        # Elastic strain
        elastic_strain = stress / elastic_modulus

        # Plastic strain
        plastic_strain = k * (stress / yield_strength) ** n

        return elastic_strain + plastic_strain

    def calculate_stress(self, strain: float, elastic_modulus: float = None,
                        yield_strength: float = None, k: float = None,
                        n: float = None, **kwargs) -> float:
        """
        Calculate stress for given strain (requires iterative solution)
        """
        required_params = [elastic_modulus, yield_strength, k, n]
        if any(param is None for param in required_params):
            raise ValueError("All Ramberg-Osgood parameters required")

        strain = non_negative("strain", strain)
        elastic_modulus = positive("elastic_modulus", elastic_modulus)
        yield_strength = positive("yield_strength", yield_strength)
        k = non_negative("k", k)
        n = positive("n", n)
        # Plastic strain is nonnegative. The elastic solution bounds the root.
        lo, hi = 0.0, elastic_modulus * strain
        for _ in range(100):
            stress = (lo + hi) / 2
            calculated = self.calculate_strain(stress, elastic_modulus, yield_strength, k, n)
            if math.isclose(calculated, strain, rel_tol=1e-12):
                return stress
            if calculated < strain:
                lo = stress
            else:
                hi = stress
        raise RuntimeError("Ramberg-Osgood strain residual did not converge")

    def get_parameter_names(self) -> List[str]:
        return ["elastic_modulus", "yield_strength", "k", "n"]


class BilinearModel(StressStrainModel):
    """Bilinear elastic-plastic stress-strain model"""

    def calculate_stress(self, strain: float, elastic_modulus: float = None,
                        yield_strength: float = None, hardening_modulus: float = None,
                        **kwargs) -> float:
        """Calculate stress using bilinear model"""
        required_params = [elastic_modulus, yield_strength]
        if any(param is None for param in required_params):
            raise ValueError("Elastic modulus and yield strength required")

        strain = finite("strain", strain)
        elastic_modulus = positive("elastic_modulus", elastic_modulus)
        yield_strength = positive("yield_strength", yield_strength)
        if hardening_modulus is not None:
            hardening_modulus = finite("hardening_modulus", hardening_modulus)
        yield_strain = yield_strength / elastic_modulus

        if strain <= yield_strain:
            # Elastic region
            return elastic_modulus * strain
        else:
            # Plastic region
            if hardening_modulus is None:
                return yield_strength  # Perfect plasticity
            else:
                plastic_strain = strain - yield_strain
                return yield_strength + hardening_modulus * plastic_strain

    def calculate_strain(self, stress: float, elastic_modulus: float = None,
                        yield_strength: float = None, hardening_modulus: float = None,
                        **kwargs) -> float:
        """Calculate strain using bilinear model"""
        required_params = [elastic_modulus, yield_strength]
        if any(param is None for param in required_params):
            raise ValueError("Elastic modulus and yield strength required")

        if stress <= yield_strength:
            # Elastic region
            return stress / elastic_modulus
        else:
            # Plastic region
            yield_strain = yield_strength / elastic_modulus
            if hardening_modulus is None or hardening_modulus == 0:
                raise ValueError("Cannot determine strain in perfect plastic region")
            else:
                plastic_stress = stress - yield_strength
                plastic_strain = plastic_stress / hardening_modulus
                return yield_strain + plastic_strain

    def get_parameter_names(self) -> List[str]:
        return ["elastic_modulus", "yield_strength", "hardening_modulus"]


def _offset_yield_stress(strains, stresses, elastic_modulus: float,
                         offset: float = 0.002) -> Optional[float]:
    """Offset yield stress: where the curve meets ``E * (strain - offset)``.

    The offset line runs parallel to the elastic line and crosses zero stress
    at ``strain = offset`` (0.2 % proof stress, #6316). The crossing is
    interpolated linearly between the two samples that bracket it (a sample
    lying on the line is returned as is). When no pair of samples brackets
    the crossing, for example a curve that stops before the line or an
    elastic-only curve, there is no proof stress in the data and None is
    returned.
    """
    strains = np.asarray(strains, dtype=float)
    stresses = np.asarray(stresses, dtype=float)
    gap = stresses - elastic_modulus * (strains - offset)
    for i in range(1, len(gap)):
        if gap[i - 1] > 0 and gap[i] <= 0:
            frac = gap[i - 1] / (gap[i - 1] - gap[i])
            return float(stresses[i - 1] + frac * (stresses[i] - stresses[i - 1]))
    return None


# Provenance strings that fit_ramberg_osgood() returns with its parameters.
YIELD_STRENGTH_SOURCES = ("offset_0.2pct", "max_sampled_stress")


def _model_parameter(key: str, value: object) -> object:
    """Check one keyword of generate_curve().

    ``yield_strength_source`` is fit metadata: it must be one of
    ``YIELD_STRENGTH_SOURCES`` (or None) and is passed on unchanged.  Every
    other keyword is a numeric model parameter: None (not supplied) or a real,
    finite scalar, checked with ``digitalmodel.common.validate.finite``.
    """
    if value is None:
        return None
    if key == "yield_strength_source":
        if not isinstance(value, str) or value not in YIELD_STRENGTH_SOURCES:
            raise ValueError(
                f"yield_strength_source must be one of {YIELD_STRENGTH_SOURCES}, "
                f"got {value!r}"
            )
        return value
    return finite(key, value)


class StressStrainAnalyzer:
    """
    Comprehensive stress-strain analyzer

    Provides methods for analyzing stress-strain behavior using various models
    and fitting experimental data.
    """

    def __init__(self, material: Optional[MaterialProperties] = None):
        """Initialize analyzer with optional material properties"""
        self.material = material
        self.models = {
            MaterialModel.LINEAR_ELASTIC: LinearElasticModel(),
            MaterialModel.RAMBERG_OSGOOD: RambergOsgoodModel(),
            MaterialModel.BILINEAR: BilinearModel()
        }

    def generate_curve(self, model: MaterialModel, strain_range: np.ndarray,
                      **parameters) -> StressStrainCurve:
        """
        Generate stress-strain curve using specified model

        Args:
            model: Material model to use
            strain_range: Array of strain values
            **parameters: Model parameters

        Returns:
            StressStrainCurve object
        """
        if model not in self.models:
            raise ValueError(f"Unsupported model: {model}")

        stress_model = self.models[model]
        parameters = {key: _model_parameter(key, value)
                      for key, value in parameters.items()}
        strains = [finite("strain", x) for x in strain_range]
        stresses = [
            finite("stress", stress_model.calculate_stress(strain, **parameters))
            for strain in strains
        ]

        curve = StressStrainCurve(
            strains=strains,
            stresses=stresses,
            material_model=model,
            fitted_parameters=parameters
        )

        return curve

    def fit_ramberg_osgood(self, experimental_data: StressStrainCurve) -> Dict[str, float]:
        """
        Fit Ramberg-Osgood parameters to experimental data

        Based on legacy code implementation

        Args:
            experimental_data: Experimental stress-strain data

        Returns:
            Dictionary of fitted parameters
        """
        strains = np.array(experimental_data.strains)
        stresses = np.array(experimental_data.stresses)

        # Estimate initial parameters
        elastic_modulus = experimental_data.get_elastic_modulus()

        # Estimate yield strength as stress at 0.2% offset
        yield_strength = _offset_yield_stress(strains, stresses, elastic_modulus)
        yield_strength_source = "offset_0.2pct"
        if yield_strength is None:
            # No 0.2 % proof stress in the data: use the largest sampled
            # stress as the Ramberg-Osgood reference stress and say so.
            yield_strength = float(np.nanmax(np.abs(stresses)))
            yield_strength_source = "max_sampled_stress"
            logger.warning(
                "Curve does not reach the 0.2 % offset line; Ramberg-Osgood "
                "reference stress set to the largest sampled stress"
            )

        if not HAS_SCIPY:
            raise RuntimeError("Ramberg-Osgood fitting requires SciPy")

        def residual(params):
            k, n = params
            return stresses / elastic_modulus + k * (stresses / yield_strength) ** n - strains

        result = least_squares(residual, [0.002, 18.85], bounds=([1e-6, 1], [1, 50]),
                               x_scale="jac", gtol=1e-13)
        if not result.success or not np.isfinite(result.fun).all():
            raise RuntimeError("Ramberg-Osgood fitting did not converge")
        k_fitted, n_fitted = result.x

        return {
            'elastic_modulus': elastic_modulus,
            'yield_strength': yield_strength,
            'yield_strength_source': yield_strength_source,
            'k': k_fitted,
            'n': n_fitted
        }

    def calculate_engineering_properties(self, curve: StressStrainCurve) -> Dict[str, float]:
        """
        Calculate engineering properties from stress-strain curve

        Args:
            curve: At least two finite real stress-strain pairs with strictly
                increasing strain and a finite positive first slope. Stress
                may fall after the first segment.

        Returns:
            Dictionary of engineering properties.  ``proportional_limit`` is
            the stress where the sampled curve crosses the line 1 % off the
            initial-slope line ``E * strain``; it is None when no crossing is
            bracketed by two samples (no sample deviates, or the first sample
            that deviates follows one that already deviates).
        """
        if not isinstance(curve, StressStrainCurve):
            raise ValueError("curve must be a StressStrainCurve")
        # The modulus check validates both original columns before conversion.
        # Interpolate in float so a stress drop cannot wrap in unsigned data.
        properties = {"elastic_modulus": curve.get_elastic_modulus()}
        strains = np.asarray(curve.strains, dtype=float)
        stresses = np.asarray(curve.stresses, dtype=float)

        # Yield strength (0.2% offset method)
        if max(strains) >= 0.002:
            try:
                properties['yield_strength_02'] = _offset_yield_stress(
                    strains, stresses, properties['elastic_modulus']
                )
            except:
                properties['yield_strength_02'] = None

        # Ultimate tensile strength
        properties['ultimate_strength'] = max(stresses)
        properties['fracture_strain'] = strains[-1]

        # Intersect the piecewise linear curve with the 1% deviation lines.
        properties["proportional_limit"] = None
        error = properties["elastic_modulus"] * strains - stresses
        for i in range(1, len(strains)):
            if abs(error[i]) > 0.01 * abs(stresses[i]):
                sign = math.copysign(1.0, error[i])
                before = sign * error[i - 1] - 0.01 * abs(stresses[i - 1])
                after = abs(error[i]) - 0.01 * abs(stresses[i])
                if before > 0:
                    # Both samples already lie beyond the 1 % line: no
                    # bracketed crossing, so the limit is not established.
                    break
                fraction = -before / (after - before)
                properties["proportional_limit"] = stresses[i - 1] + fraction * (stresses[i] - stresses[i - 1])
                break

        return properties

    def compare_models(self, experimental_data: StressStrainCurve,
                      models_to_compare: List[MaterialModel] = None) -> Dict[str, Dict]:
        """
        Compare different material models against experimental data

        Args:
            experimental_data: Experimental stress-strain data
            models_to_compare: List of models to compare

        Returns:
            Dictionary with model comparison results
        """
        if models_to_compare is None:
            models_to_compare = [MaterialModel.LINEAR_ELASTIC,
                               MaterialModel.RAMBERG_OSGOOD,
                               MaterialModel.BILINEAR]

        results = {}

        for model in models_to_compare:
            try:
                if model == MaterialModel.RAMBERG_OSGOOD:
                    params = self.fit_ramberg_osgood(experimental_data)
                elif model == MaterialModel.LINEAR_ELASTIC:
                    params = {'elastic_modulus': experimental_data.get_elastic_modulus()}
                elif model == MaterialModel.BILINEAR:
                    props = self.calculate_engineering_properties(experimental_data)
                    params = {
                        'elastic_modulus': props['elastic_modulus'],
                        'yield_strength': (props.get('yield_strength_02')
                                           if props.get('yield_strength_02') is not None
                                           else props['ultimate_strength'] * 0.8),
                        'hardening_modulus': props['elastic_modulus'] * 0.01  # Assume 1% of E
                    }
                else:
                    continue

                # Generate predicted curve
                strain_range = np.array(experimental_data.strains)
                predicted_curve = self.generate_curve(model, strain_range, **params)

                # Calculate fit quality (R-squared)
                exp_stresses = np.array(experimental_data.stresses)
                pred_stresses = np.array(predicted_curve.stresses)

                ss_res = np.sum((exp_stresses - pred_stresses) ** 2)
                ss_tot = np.sum((exp_stresses - np.mean(exp_stresses)) ** 2)
                r_squared = 1 - (ss_res / ss_tot) if ss_tot > 0 else 0

                results[model.value] = {
                    'parameters': params,
                    'r_squared': r_squared,
                    'predicted_curve': predicted_curve,
                    'rmse': np.sqrt(np.mean((exp_stresses - pred_stresses) ** 2))
                }

            except Exception as e:
                logger.warning(f"Error fitting {model.value}: {e}")
                results[model.value] = {'error': str(e)}

        return results


def calculate_stress_strain_curve(model: MaterialModel, strain_range: Union[List[float], np.ndarray],
                                **parameters) -> StressStrainCurve:
    """
    Convenience function to calculate stress-strain curve

    Args:
        model: Material model to use
        strain_range: Range of strain values
        **parameters: Model parameters

    Returns:
        StressStrainCurve object
    """
    analyzer = StressStrainAnalyzer()
    return analyzer.generate_curve(model, strain_range, **parameters)


def fit_stress_strain_data(strains: List[float], stresses: List[float],
                          model: MaterialModel = MaterialModel.RAMBERG_OSGOOD) -> Dict[str, float]:
    """
    Convenience function to fit stress-strain data

    Args:
        strains: Experimental strain data
        stresses: Experimental stress data
        model: Material model to fit

    Returns:
        Dictionary of fitted parameters
    """
    if not all(math.isfinite(value) for value in (*strains, *stresses)):
        raise ValueError("strains and stresses must be finite")  # #5364
    curve = StressStrainCurve(strains=strains, stresses=stresses)
    analyzer = StressStrainAnalyzer()

    if model == MaterialModel.RAMBERG_OSGOOD:
        return analyzer.fit_ramberg_osgood(curve)
    else:
        raise NotImplementedError(f"Fitting not implemented for {model}")


# Example usage based on legacy code
if __name__ == "__main__":
    # Legacy parameters from the original code
    elastic_modulus = 2.12e8  # Pa
    yield_strength = 8.27e5  # Pa
    k = 0.002
    n = 18.85

    # Create analyzer
    analyzer = StressStrainAnalyzer()

    # Generate strain range
    strain_range = np.linspace(0, 0.1, 100)

    # Generate Ramberg-Osgood curve
    curve = analyzer.generate_curve(
        MaterialModel.RAMBERG_OSGOOD,
        strain_range,
        elastic_modulus=elastic_modulus,
        yield_strength=yield_strength,
        k=k,
        n=n
    )

    print("Generated Ramberg-Osgood stress-strain curve")
    print(f"Number of points: {len(curve.strains)}")
    print(f"Max stress: {max(curve.stresses):.2e} Pa")
    print(f"Max strain: {max(curve.strains):.4f}")

    # Calculate engineering properties
    properties = analyzer.calculate_engineering_properties(curve)
    print("\nEngineering Properties:")
    for prop, value in properties.items():
        if value is not None:
            print(f"{prop}: {value:.2e}")
        else:
            print(f"{prop}: Not available")