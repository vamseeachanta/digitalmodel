"""
Stress Calculations Module for API STD 2RD Analysis

This module provides functions for calculating burst pressure, collapse pressure,
and stress analysis according to API STD 2RD methods.

Author: Digitally Modernized from Legacy Code
Date: 2025-01-15
"""

import math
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
        include_corrosion: bool = True,
        *, k: float = 0.45
    ) -> float:
        """
        Use finite positive diameters, strengths and k, with ID below OD.
        Nonnegative finite corrosion must leave positive wall thickness when applied.
        Calculate burst pressure according to API STD 2RD (2013):
        p_b = k (S + U) ln(D / D_i), the form of
        ``drilling_riser.postprocess.pressure.burst_pressure_mpa``.

        Args:
            outer_diameter: Outer diameter of pipe
            inner_diameter: Inner diameter of pipe
            yield_strength: Minimum yield strength (SMYS)
            ultimate_strength: Minimum ultimate strength (SMUS)
            corrosion_allowance: Corrosion allowance
            include_corrosion: Boolean selecting the corroded or new wall
            k: Positive finite wall variability factor (default 0.45)

        Returns:
            Burst pressure

        Raises:
            ValueError: If input parameters are invalid
        """
        outer_diameter = _v.positive("outer_diameter", outer_diameter)
        inner_diameter = _v.in_range("inner_diameter", inner_diameter, 0, outer_diameter,
                                     low_inclusive=False, high_inclusive=False)
        yield_strength = _v.positive("yield_strength", yield_strength)
        ultimate_strength = _v.positive("ultimate_strength", ultimate_strength)
        corrosion_allowance = _v.non_negative("corrosion_allowance", corrosion_allowance)
        k = _v.positive("k", k)
        if type(include_corrosion) is not bool:
            raise TypeError("include_corrosion must be a boolean")

        # Adjust inner diameter for corrosion allowance if required
        id_effective = inner_diameter + (2 * corrosion_allowance if include_corrosion else 0)

        if id_effective >= outer_diameter:
            raise ValueError("Corrosion allowance too large")

        # API STD 2RD burst pressure formula
        burst_pressure = k * (yield_strength + ultimate_strength) * math.log(outer_diameter / id_effective)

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
        fabrication_factor: float = 1.0,
        *, corrosion_allowance: float = 0.0
    ) -> Dict[str, float]:
        """
        Calculate collapse pressure components according to API STD 2RD (2013).

        Require finite positive dimensions, strength, modulus and fabrication
        factor, ID below OD and Poisson ratio strictly between zero and 0.5.
        Here t is the nominal wall less the corrosion allowance.
        The yield and elastic collapse pressures use the outside diameter,
        p_y = 2 S t / D and p_el = 2 E (t/D)^3 / (1 - nu^2), combined as
        p_c = p_y p_el / sqrt(p_y^2 + p_el^2). This is the form of
        ``drilling_riser.postprocess.pressure.collapse_pressure_mpa`` (API STD
        2RD, 2nd Ed, 2013, 5.3.3) and of API RP 1111 (2009) Eqs. (10) to (12),
        whose Annex D Table D.2 values follow from D = outside diameter. The
        inside diameter was used before and overstated p_c, by 27 % at D/t = 10.
        ``inner_diameter`` is still validated but not used.

        Args:
            outer_diameter: Outer diameter
            inner_diameter: Inner diameter
            wall_thickness: Wall thickness
            yield_strength: Minimum yield strength
            elastic_modulus: Elastic modulus
            poisson_ratio: Poisson's ratio
            fabrication_factor: Fabrication factor (alphafab)
            corrosion_allowance: Nonnegative loss strictly below nominal wall

        Returns:
            Dictionary containing collapse pressure components
        """
        outer_diameter = _v.positive("outer_diameter", outer_diameter)
        _v.in_range("inner_diameter", inner_diameter, 0, outer_diameter,
                    low_inclusive=False, high_inclusive=False)
        wall_thickness = _v.positive("wall_thickness", wall_thickness)
        wall_thickness -= _v.in_range("corrosion_allowance", corrosion_allowance, 0,
                                      wall_thickness, high_inclusive=False)
        yield_strength = _v.positive("yield_strength", yield_strength)
        elastic_modulus = _v.positive("elastic_modulus", elastic_modulus)
        poisson_ratio = _v.in_range("poisson_ratio", poisson_ratio, 0, 0.5,
                                    low_inclusive=False, high_inclusive=False)
        fabrication_factor = _v.positive("fabrication_factor", fabrication_factor)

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
        external_pressure: float = 0.0
    ) -> Dict[str, Any]:
        """
        Calculate Method 1 limits for API STD 2RD analysis.

        Dimensions, strength, pressure resistance and the selected design
        factor must be positive finite reals. Use the burst resistance for
        net internal pressure and collapse resistance for net external
        pressure. Both applied pressures must be finite and nonnegative.
        Above the pressure limit there is no admissible tension or moment.
        """
        outer_diameter = _v.positive("outer_diameter", outer_diameter)
        inner_diameter = _v.in_range("inner_diameter", inner_diameter, 0, outer_diameter,
                                     low_inclusive=False, high_inclusive=False)
        wall_thickness = _v.positive("wall_thickness", wall_thickness)
        yield_strength = _v.positive("yield_strength", yield_strength)
        resistance = _v.positive("pressure resistance", burst_pressure)
        internal_pressure = _v.non_negative("internal_pressure", internal_pressure)
        external_pressure = _v.non_negative("external_pressure", external_pressure)
        if not isinstance(limit_state, str) or not limit_state.strip():
            raise ValueError("limit_state must name a design factor")
        design_factor = _v.positive("design factor", design_factors["internalPressure"][limit_state])

        # Cross-sectional area
        area = (math.pi / 4) * (outer_diameter**2 - inner_diameter**2)

        # Yield tension
        ty_kn = Q_((yield_strength * area) / 1000, 'kip').to('kN').magnitude  # Convert to kN

        # Yield moment (converted to kN.m)
        my_knm = (math.pi / 4 * (yield_strength * (outer_diameter - wall_thickness)**2 * wall_thickness)
                 / 1000 / 12 * 1.355818)

        # Plastic moment
        mp_knm = (4 / math.pi) * my_knm

        differential = abs(internal_pressure - external_pressure)
        limit = design_factor * resistance
        results = {
            "yield_tension": ty_kn,
            "yield_moment": my_knm,
            "plastic_moment": mp_knm,
            "pressure_limit": limit,
            "pressure_check_pass": within_limit(differential, limit),
        }
        if not results["pressure_check_pass"]:
            return {
                **results, "pressure_corrected_factor": None, "limiting_tension": None,
                "limiting_moment_method1": None, "limiting_moment_method2": None,
                "tension_check": None, "tension_check_pass": False,
            }

        # Compute the remaining fraction from the pressure margin so that
        # equality gives exactly zero, even if limit / resistance rounds up.
        ratio = differential / resistance
        factor = math.sqrt(max(0.0, limit - differential) / resistance * (design_factor + ratio))
        tension_check = math.hypot(ratio, factor) / design_factor
        return {
            **results,
            "pressure_corrected_factor": factor,
            "limiting_tension": factor * ty_kn,
            "limiting_moment_method1": factor * my_knm,
            "limiting_moment_method2": factor * mp_knm,
            "tension_check": tension_check,
            "tension_check_pass": within_limit(tension_check, 1.0),
        }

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

        Args:
            yield_tension: Yield tension capacity
            yield_moment: Yield moment capacity
            plastic_moment: Plastic moment capacity
            pressure_corrected_factor: Pressure corrected design factor
            tension_steps: Number of steps for tension array

        Returns:
            DataFrame containing interaction curve data
        """
        pressure_corrected_factor = _v.non_negative(
            "pressure_corrected_factor", pressure_corrected_factor
        )
        # Create tension array
        t_array = np.linspace(-pressure_corrected_factor * yield_tension,
                             pressure_corrected_factor * yield_tension,
                             tension_steps)

        # Method 1 curves (linear)
        m_positive_method1 = []
        m_negative_method1 = []

        # Method 2 curves (circular)
        m_positive_method2 = []
        m_negative_method2 = []

        for tension in t_array:
            # Method 1 - Linear interaction
            tension_ratio = abs(tension / yield_tension)
            moment_capacity_1 = yield_moment * (pressure_corrected_factor - tension_ratio)

            m_positive_method1.append(moment_capacity_1)
            m_negative_method1.append(-moment_capacity_1)

            # At the pressure limit the entire envelope reduces to the origin.
            if pressure_corrected_factor == 0:
                m_positive_method2.append(0.0)
                m_negative_method2.append(0.0)
                continue

            # Method 2 - Circular interaction
            normalized_tension = (tension / yield_tension) / pressure_corrected_factor
            cos_term = math.cos((math.pi / 2) * normalized_tension)
            moment_capacity_2 = plastic_moment * pressure_corrected_factor * cos_term

            m_positive_method2.append(moment_capacity_2)
            m_negative_method2.append(-moment_capacity_2)

        # Create DataFrame
        result_df = pd.DataFrame({
            'tension': t_array,
            'moment_positive_method1': m_positive_method1,
            'moment_negative_method1': m_negative_method1,
            'moment_positive_method2': m_positive_method2,
            'moment_negative_method2': m_negative_method2
        })

        return result_df


def calculate_utilization(
    applied_tension: float,
    applied_moment: float,
    yield_tension: float,
    yield_moment: float,
    pressure_corrected_factor: float,
    method: str = "method1"
) -> float:
    """
    Calculate utilization ratio for applied loads.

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
    _v.finite("applied_tension", applied_tension)
    _v.finite("applied_moment", applied_moment)
    _v.positive("yield_tension", yield_tension)
    _v.positive("yield_moment", yield_moment)
    _v.non_negative("pressure_corrected_factor", pressure_corrected_factor)
    if pressure_corrected_factor == 0 and method.lower() in ("method1", "method2"):
        # Pressure alone is at unity. No finite mechanical reserve remains.
        return 1.0 if applied_tension == applied_moment == 0 else math.inf
    if method.lower() == "method1":
        # Linear interaction (Method 1)
        tension_term = abs(applied_tension) / yield_tension
        moment_term = abs(applied_moment) / yield_moment
        lhs = tension_term + moment_term
        utilization = lhs / pressure_corrected_factor
    elif method.lower() == "method2":
        # Circular interaction (Method 2)
        tension_ratio = applied_tension / yield_tension
        moment_ratio = applied_moment / yield_moment
        lhs = math.sqrt(tension_ratio**2 + moment_ratio**2)
        utilization = lhs / pressure_corrected_factor
    else:
        raise ValueError("Method must be 'method1' or 'method2'")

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