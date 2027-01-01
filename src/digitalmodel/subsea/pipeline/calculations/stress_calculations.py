"""
Stress Calculations Module for API STD 2RD Analysis

This module provides functions for calculating burst pressure, collapse pressure,
and stress analysis according to API STD 2RD methods.

Author: Digitally Modernized from Legacy Code
Date: 2025-01-15
"""

import math
from collections.abc import Mapping
from types import EllipsisType
from typing import Dict, Any, Union, Optional
import logging
import numpy as np

from digitalmodel.units import Q_
import pandas as pd

from digitalmodel.common.limits import within_limit
from digitalmodel.common import validate as _v
from digitalmodel.subsea.pipeline.pipeline_pressure import (
    api_collapse_pressure,
    api_elastic_collapse_pressure,
)

logger = logging.getLogger(__name__)


class APISTD2RDCalculations:
    """
    Class for API STD 2RD stress and pressure calculations.
    """

    @staticmethod
    def calculate_burst_pressure(
        outer_diameter: float,
        inner_diameter: float,
        yield_strength: float,
        ultimate_strength: float,
        corrosion_allowance: float = 0.0,
        include_corrosion: bool = True
    ) -> float:
        """
        Calculate burst pressure according to API STD 2RD (2013):
        p_b = 0.45 (S + U) ln(D / D_i), the form of
        ``drilling_riser.postprocess.pressure.burst_pressure_mpa``.

        Args:
            outer_diameter: Outer diameter of pipe
            inner_diameter: Inner diameter of pipe
            yield_strength: Minimum yield strength (SMYS)
            ultimate_strength: Minimum ultimate strength (SMUS)
            corrosion_allowance: Corrosion allowance
            include_corrosion: Whether to include corrosion allowance in calculation

        Returns:
            Burst pressure

        Raises:
            ValueError: If input parameters are invalid
        """
        if outer_diameter <= 0 or inner_diameter <= 0:
            raise ValueError("Diameters must be positive")

        if inner_diameter >= outer_diameter:
            raise ValueError("Inner diameter must be less than outer diameter")

        if yield_strength <= 0 or ultimate_strength <= 0:
            raise ValueError("Strength values must be positive")

        corrosion_allowance = _v.non_negative("corrosion_allowance", corrosion_allowance)
        # Adjust inner diameter for corrosion allowance if required
        id_effective = inner_diameter + (2 * corrosion_allowance if include_corrosion else 0)

        if id_effective >= outer_diameter:
            raise ValueError("Corrosion allowance too large")

        # API STD 2RD burst pressure formula
        burst_pressure = 0.45 * (yield_strength + ultimate_strength) * math.log(outer_diameter / id_effective)

        logger.debug(f"Calculated burst pressure: {burst_pressure} for OD={outer_diameter}, "
                    f"ID_eff={id_effective}, SMYS={yield_strength}, SMUS={ultimate_strength}")

        return burst_pressure

    @staticmethod
    def calculate_design_pressures(
        burst_pressure: float,
        design_factors: Dict[str, Dict[str, float]],
        test_burst_pressure: Optional[float] = None,
    ) -> Dict[str, float]:
        """
        Calculate design pressures based on burst pressure and design factors.

        Args:
            burst_pressure: Burst pressure on the corroded wall (design and
                incidental pressures)
            design_factors: Dictionary containing design factors for different conditions
            test_burst_pressure: Burst pressure on the uncorroded wall, required
                when a ``hydroStaticTest`` factor is given

        Returns:
            Dictionary containing calculated design pressures

        Raises:
            ValueError: If a hydrostatic test factor is given without
                ``test_burst_pressure``
        """
        pressures = {}

        # Design pressure
        if 'internalPressure' in design_factors and 'design' in design_factors['internalPressure']:
            pressures['design'] = design_factors['internalPressure']['design'] * burst_pressure

        # Accidental pressure
        if 'internalPressure' in design_factors and 'incidentalPressure' in design_factors['internalPressure']:
            pressures['accidental'] = design_factors['internalPressure']['incidentalPressure'] * burst_pressure

        # Test pressure (no corrosion allowance): the corroded design burst is
        # not the hydrotest resistance (#4277 item 34).
        if 'internalPressure' in design_factors and 'hydroStaticTest' in design_factors['internalPressure']:
            if test_burst_pressure is None:
                raise ValueError(
                    "hydroStaticTest factor needs test_burst_pressure, the burst "
                    "pressure of the uncorroded wall"
                )
            pressures['test'] = design_factors['internalPressure']['hydroStaticTest'] * test_burst_pressure

        return pressures

    @staticmethod
    def calculate_collapse_pressure(
        outer_diameter: float,
        inner_diameter: float,
        wall_thickness: float,
        yield_strength: float,
        elastic_modulus: float,
        poisson_ratio: float,
        fabrication_factor: float = 1.0
    ) -> Dict[str, float]:
        """
        Calculate collapse pressure components according to API STD 2RD (2013).

        The yield and elastic collapse pressures use the outside diameter,
        p_y = 2 S t / D and p_el = 2 E (t/D)^3 / (1 - nu^2), combined as
        p_c = p_y p_el / sqrt(p_y^2 + p_el^2). This is the form of
        ``drilling_riser.postprocess.pressure.collapse_pressure_mpa`` (API STD
        2RD, 2nd Ed, 2013, 5.3.3) and of API RP 1111 (2009) Eqs. (10) to (12),
        whose Annex D Table D.2 values follow from D = outside diameter. The
        inside diameter was used before and overstated p_c, by 27 % at D/t = 10.
        All inputs must be positive and finite, with Poisson's ratio below
        0.5. The diameters bound the maximum permissible wall thickness.

        Args:
            outer_diameter: Outer diameter
            inner_diameter: Inner diameter
            wall_thickness: Wall thickness
            yield_strength: Minimum yield strength
            elastic_modulus: Elastic modulus
            poisson_ratio: Poisson's ratio
            fabrication_factor: Fabrication factor (alphafab)

        Returns:
            Dictionary containing collapse pressure components
        """
        outer_diameter = _v.positive("outer_diameter", outer_diameter)
        inner_diameter = _v.positive("inner_diameter", inner_diameter)
        wall_thickness = _v.positive("wall_thickness", wall_thickness)
        yield_strength = _v.positive("yield_strength", yield_strength)
        elastic_modulus = _v.positive("elastic_modulus", elastic_modulus)
        fabrication_factor = _v.positive("fabrication_factor", fabrication_factor)
        poisson_ratio = _v.in_range("poisson_ratio", poisson_ratio, 0, 0.5,
                                    low_inclusive=False, high_inclusive=False)

        nominal_wall = (outer_diameter - inner_diameter) / 2
        if not within_limit(wall_thickness, nominal_wall):
            raise ValueError("wall_thickness exceeds the wall implied by the diameters")

        # Yield collapse pressure, on the outside diameter
        py = 2 * yield_strength * (wall_thickness / outer_diameter)

        # Elastic collapse pressure (shared API RP 1111 function)
        pel = api_elastic_collapse_pressure(
            outer_diameter, wall_thickness, elastic_modulus, poisson_ratio
        )

        # Plastic collapse pressure
        pp = 2 * (wall_thickness / outer_diameter) * yield_strength * fabrication_factor

        # Combined collapse pressure (shared API RP 1111 function)
        pc = api_collapse_pressure(
            outer_diameter, wall_thickness, yield_strength, elastic_modulus, poisson_ratio
        )

        collapse_data = {
            "yield_collapse": py,
            "elastic_collapse": pel,
            "plastic_collapse": pp,
            "combined_collapse": pc
        }

        logger.debug(f"Calculated collapse pressures: {collapse_data}")

        return collapse_data

    @staticmethod
    def calculate_method1_limits(
        outer_diameter: float,
        inner_diameter: float,
        wall_thickness: float,
        yield_strength: float,
        burst_pressure: float,
        design_factors: Dict[str, Dict[str, float]],
        limit_state: str,
        internal_pressure: float = 0.0,
        external_pressure: float = 0.0,
        collapse_pressure: float | EllipsisType = ...,
    ) -> Dict[str, Any]:
        """
        Calculate Method 1 limits for API STD 2RD analysis.

        Use positive finite nominal geometry, capacities and strength, and
        nonnegative finite pressures. The selected limit state must name a
        finite design factor in (0, 1]. At the pressure limit the only
        admissible mechanical load is zero. Omit collapse_pressure only for
        zero or net internal pressure.

        Args:
            outer_diameter: Outer diameter
            inner_diameter: Inner diameter
            wall_thickness: Wall thickness
            yield_strength: Minimum yield strength
            burst_pressure: Burst pressure
            design_factors: Design factors dictionary
            limit_state: Limit state for design factor selection
            internal_pressure: Internal pressure
            external_pressure: External pressure
            collapse_pressure: Required for net external pressure, in the same units.

        Returns:
            Dictionary containing Method 1 calculation results
        """
        outer_diameter = _v.positive("outer_diameter", outer_diameter)
        inner_diameter = _v.positive("inner_diameter", inner_diameter)
        wall_thickness = _v.positive("wall_thickness", wall_thickness)
        if not math.isclose(outer_diameter - inner_diameter, 2 * wall_thickness):
            raise ValueError("wall_thickness must match the nominal diameters")
        yield_strength = _v.positive("yield_strength", yield_strength)
        burst_pressure = _v.positive("burst_pressure", burst_pressure)
        if collapse_pressure is not ...:
            collapse_pressure = _v.positive("collapse_pressure", collapse_pressure)
        if not isinstance(design_factors, Mapping) or not isinstance(
            design_factors.get("internalPressure"), Mapping
        ):
            raise ValueError("design_factors must contain an internalPressure mapping")
        factors = design_factors["internalPressure"]
        if not isinstance(limit_state, str) or limit_state not in factors:
            raise ValueError("unknown limit_state")
        design_factor = _v.in_range("design_factor", factors[limit_state], 0, 1, low_inclusive=False)

        # Cross-sectional area
        area = (math.pi / 4) * (outer_diameter**2 - inner_diameter**2)

        # Yield tension
        ty_kn = Q_((yield_strength * area) / 1000, 'kip').to('kN').magnitude  # Convert to kN

        # Yield moment (converted to kN.m)
        my_knm = (math.pi / 4 * (yield_strength * (outer_diameter - wall_thickness)**2 * wall_thickness)
                 / 1000 / 12 * 1.355818)

        # Plastic moment
        mp_knm = (4 / math.pi) * my_knm

        # Pressure corrected design factor
        pressure_diff = _v.non_negative("internal_pressure", internal_pressure) - _v.non_negative(
            "external_pressure", external_pressure
        )
        resistance = collapse_pressure if pressure_diff < 0 else burst_pressure
        if resistance is ...:
            raise ValueError("collapse_pressure is required for net external pressure")
        allowable = design_factor * resistance
        if abs(pressure_diff) > allowable:
            raise ValueError("pressure alone exceeds the factored resistance")
        pressure_ratio = abs(pressure_diff) / resistance
        if abs(pressure_diff) == allowable:
            fd_pressure_corrected = 0.0
        else:
            fd_pressure_corrected = math.sqrt((design_factor - pressure_ratio) *
                                              (design_factor + pressure_ratio))

        # Limiting values
        t_limiting = fd_pressure_corrected * ty_kn
        m_limiting_method1 = fd_pressure_corrected * my_knm
        m_limiting_method2 = fd_pressure_corrected * mp_knm

        # Tension limit check
        tension_check = (math.sqrt(pressure_ratio**2 + (t_limiting / ty_kn)**2) / design_factor)
        tension_check_pass = within_limit(tension_check, 1.0)

        results = {
            "yield_tension": ty_kn,
            "yield_moment": my_knm,
            "plastic_moment": mp_knm,
            "pressure_corrected_factor": fd_pressure_corrected,
            "limiting_tension": t_limiting,
            "limiting_moment_method1": m_limiting_method1,
            "limiting_moment_method2": m_limiting_method2,
            "tension_check": tension_check,
            "tension_check_pass": tension_check_pass
        }

        return results

    @staticmethod
    def generate_interaction_curves(
        yield_tension: float,
        yield_moment: float,
        plastic_moment: float,
        pressure_corrected_factor: float,
        tension_steps: int = 100
    ) -> pd.DataFrame:
        """
        Generate interaction curves for Method 1 and Method 2.

        Capacities must be finite and positive, the corrected factor in
        [0, 1], and the sample count an integer of at least two.

        Args:
            yield_tension: Yield tension capacity
            yield_moment: Yield moment capacity
            plastic_moment: Plastic moment capacity
            pressure_corrected_factor: Pressure corrected design factor
            tension_steps: Number of steps for tension array

        Returns:
            DataFrame containing interaction curve data
        """
        yield_tension = _v.positive("yield_tension", yield_tension)
        yield_moment = _v.positive("yield_moment", yield_moment)
        plastic_moment = _v.positive("plastic_moment", plastic_moment)
        factor = _v.in_range("pressure_corrected_factor", pressure_corrected_factor, 0, 1)
        steps = _v.positive("tension_steps", tension_steps)
        if not steps.is_integer() or steps < 2:
            raise ValueError("tension_steps must be an integer of at least two")

        # Parameterize by normalized tension so that zero remaining capacity
        # collapses both curves to the origin without dividing by the factor.
        fraction = np.linspace(-1.0, 1.0, int(steps))
        linear = yield_moment * factor * (1 - abs(fraction))
        cosine = plastic_moment * factor * np.cos((math.pi / 2) * fraction)
        return pd.DataFrame({
            "tension": yield_tension * factor * fraction,
            "moment_positive_method1": linear,
            "moment_negative_method1": -linear,
            "moment_positive_method2": cosine,
            "moment_negative_method2": -cosine,
        })


def calculate_utilization(
    applied_tension: float,
    applied_moment: float,
    yield_tension: float,
    yield_moment: float,
    pressure_corrected_factor: float,
    method: str = "method1"
) -> float:
    """
    Calculate utilization for finite signed loads and positive finite capacities.

    The corrected factor must be in [0, 1]. Zero means pressure
    alone uses the entire allowance (unity), so any mechanical load exceeds it.

    Args:
        applied_tension: Applied tension force
        applied_moment: Applied bending moment
        yield_tension: Yield tension capacity
        yield_moment: Yield moment capacity
        pressure_corrected_factor: Pressure corrected design factor
        method: Analysis method ("method1" or "method2")

    Returns:
        Utilization ratio. At zero reserve, pressure alone gives unity
        and any nonzero mechanical load gives infinite utilization.

    Raises:
        ValueError: If method is not recognized
    """
    applied_tension = _v.finite("applied_tension", applied_tension)
    applied_moment = _v.finite("applied_moment", applied_moment)
    yield_tension = _v.positive("yield_tension", yield_tension)
    yield_moment = _v.positive("yield_moment", yield_moment)
    pressure_corrected_factor = _v.in_range("pressure_corrected_factor", pressure_corrected_factor, 0, 1)
    if not isinstance(method, str) or method.lower() not in ("method1", "method2"):
        raise ValueError("Method must be 'method1' or 'method2'")
    if pressure_corrected_factor == 0:
        return 1.0 if applied_tension == applied_moment == 0 else math.inf
    if method.lower() == "method1":
        # Linear interaction (Method 1)
        tension_term = abs(applied_tension) / yield_tension
        moment_term = abs(applied_moment) / yield_moment
        lhs = tension_term + moment_term
        utilization = lhs / pressure_corrected_factor
    else:
        # Check the same cosine envelope as generate_interaction_curves.
        tension_ratio = abs(applied_tension) / (yield_tension * pressure_corrected_factor)
        if tension_ratio >= 1.0 or applied_moment == 0:
            return tension_ratio if applied_moment == 0 else math.inf
        plastic_moment = 4 * yield_moment / math.pi
        capacity = pressure_corrected_factor * plastic_moment * math.cos(math.pi * tension_ratio / 2)
        utilization = abs(applied_moment) / capacity

    return utilization


def apply_temperature_derating(
    yield_strength: float,
    ultimate_strength: float,
    temperature_celsius: float
) -> Dict[str, float]:
    """
    Apply temperature derating to material properties.

    Args:
        yield_strength: Original yield strength
        ultimate_strength: Original ultimate strength
        temperature_celsius: Operating temperature in Celsius

    Returns:
        Dictionary with derated strength values

    Note:
        This is a placeholder implementation. Actual derating curves
        should be based on specific material standards.
    """
    _v.positive("yield_strength", yield_strength)
    _v.positive("ultimate_strength", ultimate_strength)
    _v.finite("temperature_celsius", temperature_celsius)
    # Placeholder implementation - actual derating would depend on material type and standard
    if temperature_celsius <= 50:
        # No derating below 50°C
        derating_factor = 1.0
    elif temperature_celsius <= 100:
        # Linear derating between 50-100°C
        derating_factor = 1.0 - 0.1 * (temperature_celsius - 50) / 50
    else:
        # Further derating above 100°C
        derating_factor = 0.9 - 0.2 * (temperature_celsius - 100) / 100
        derating_factor = max(derating_factor, 0.5)  # Minimum 50% of room temperature strength

    derated_yield = yield_strength * derating_factor
    derated_ultimate = ultimate_strength * derating_factor

    logger.info(f"Applied temperature derating at {temperature_celsius}°C: "
               f"factor={derating_factor:.3f}")

    return {
        "yield_strength": derated_yield,
        "ultimate_strength": derated_ultimate,
        "derating_factor": derating_factor,
        "temperature": temperature_celsius
    }
