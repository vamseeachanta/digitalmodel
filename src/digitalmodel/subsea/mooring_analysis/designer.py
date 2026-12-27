#!/usr/bin/env python3
"""
Mooring system designer with scalar line-strength checks, environmental load
calculations, and intact/damaged condition analysis.
"""

from dataclasses import dataclass, replace
import math
from math import isclose

import numpy as np
from scipy.optimize import brentq
from scipy.special import cosdg, sindg
from typing import List, Dict, Tuple, Optional
import logging

from digitalmodel.citations.registry import MooringCondition, mooring_strength_factor_details
from digitalmodel.common.limits import display_round, within_limit
from digitalmodel.subsea._validation import non_negative, positive

from .models import (
    CatenaryResult,
    MooringSystem,
    MooringLine,
    MooringLineProperties,
    EnvironmentalConditions,
    VesselParticulars,
    DesignLoadCase,
    MooringDesignResult,
    EnvironmentalLoads,
    ConditionType,
    MooringType
)
from .catenary import CatenaryAnalyzer


#: Summary text for a line result that was not evaluated (#5438).
NOT_EVALUATED = "not evaluated"

logger = logging.getLogger(__name__)


@dataclass(frozen=True)
class SurgeState:
    """Mooring force on the vessel, its negative derivative and top tensions."""

    force_kn: float
    stiffness_kn_m: float
    fairlead_tensions_kn: dict[str, float]


class MooringDesigner:
    """
    Check line strength by applying a scalar factor to maximum line tension.

    The intact and damaged factors use the ABS Guide for Position Mooring
    Systems, April 2022, Section 3/7.7, Table 3 (DEC). The table gives one
    factor for a quasi-static analysis and a lower one for a dynamic analysis
    (intact 2.00 and 1.67; one broken line 1.43 and 1.25). API RP 2SK, 3rd
    edition (2005), Sec. 7.2, Table 5, states the same rows as tension limits
    of 50 % / 60 % MBS intact and 70 % / 80 % MBS damaged.

    The designer solves a static catenary, so its tension is quasi-static
    unless the caller applies a dynamic amplification factor. The analysis
    method selects the factor:

    * ``analysis_method="quasi_static"``: the quasi-static factor applies.
      ``dynamic_factor`` shall be at least 1.0.
    * ``analysis_method="dynamic"``: the dynamic factor applies. The caller
      states that ``dynamic_factor`` represents the line dynamics, so it shall
      exceed 1.0; a factor of 1.0 leaves the quasi-static tension and is
      refused (issue #5153).
    * ``analysis_method=None`` (default): a ``dynamic_factor`` of 1.0 selects
      the quasi-static factor; any larger factor selects the dynamic factor.
      Whether a given factor covers the line dynamics is not checked here.

    Each result reports the method and factor used in ``details``.
    """

    ANALYSIS_METHODS = ("quasi_static", "dynamic")

    # The ABS rows cover intact lines and one broken line at new equilibrium.
    SAFETY_FACTORS = {
        ConditionType.INTACT: {
            'quasi_static': 2.0,
            'dynamic': 1.67
        },
        ConditionType.DAMAGED: {
            'quasi_static': 1.43,
            'dynamic': 1.25
        },
        # Retained for compatibility. These values do not qualify a transient.
        ConditionType.TRANSIENT: {
            # Not registered with a citation; transient cases are refused.
            'quasi_static': 1.10,
            'dynamic': 1.05
        }
    }

    def __init__(self, system: MooringSystem):
        """
        Initialize mooring designer.

        Args:
            system: Complete mooring system configuration
        """
        self.system = system
        self.analyzer = CatenaryAnalyzer(system.water_depth)

    def calculate_environmental_loads(
        self,
        environment: EnvironmentalConditions,
        vessel: Optional[VesselParticulars] = None,
        wave_drift_reflection: float = 1.0,
    ) -> EnvironmentalLoads:
        """
        Calculate environmental loads on vessel.

        Uses simplified empirical formulas for wave drift, current, and wind forces.
        For detailed analysis, use diffraction analysis (AQWA/OrcaWave).

        Args:
            environment: Environmental conditions
            vessel: Vessel particulars (defaults to system vessel)
            wave_drift_reflection: Wave reflection coefficient R in [0, 1]
                for the mean wave-drift force. The default 1.0 is full
                reflection, the upper bound for a wall-sided body.

        Returns:
            EnvironmentalLoads with force components
        """
        vessel = vessel or self.system.vessel

        # Constants
        rho_water = 1025  # kg/m³
        rho_air = 1.225   # kg/m³
        g = 9.81          # m/s²

        # Mean wave drift force on a wall-sided body, long-crested irregular sea
        # (#4864). A regular wave of amplitude a that is reflected with
        # coefficient R gives a mean force of 0.5 * rho * g * a² * R² per metre
        # of beam (Faltinsen, Sea Loads on Ships and Offshore Structures,
        # Cambridge University Press, 1990, Ch. 5, mean wave loads on a
        # vertical wall). Summed over the components of a spectrum,
        # sum(a_i² / 2) = m0 = Hs² / 16, so
        #   F_drift = rho * g * Hs² * B * R² / 16.
        # R = 1 is the full-reflection bound. The previous form,
        # 0.5 * rho * g * Hs² * B, used Hs where the amplitude belongs and
        # was 8 times this bound.
        R = float(wave_drift_reflection)
        if not (0.0 <= R <= 1.0):
            raise ValueError(
                f"wave_drift_reflection must be in [0, 1], got {wave_drift_reflection}"
            )
        Hs = non_negative("wave_hs", environment.wave_hs)
        B = vessel.beam
        F_wave_drift = rho_water * g * Hs**2 * B * R**2 / 16.0 / 1000  # kN

        # Current force
        # F_current = 0.5 * rho * Cd * A * V²
        Lpp = vessel.length
        draft = vessel.draft
        A_current = Lpp * draft  # Submerged lateral area
        Cd_current = 1.0         # Current drag coefficient
        V_current = non_negative("current_speed", environment.current_speed)
        F_current = 0.5 * rho_water * Cd_current * A_current * V_current**2 / 1000  # kN

        # Wind force
        # F_wind = 0.5 * rho_air * Cd * A_wind * V²
        A_wind = vessel.windage_area
        Cd_wind = 1.0  # Wind drag coefficient
        V_wind = non_negative("wind_speed", environment.wind_speed)
        F_wind = 0.5 * rho_air * Cd_wind * A_wind * V_wind**2 / 1000  # kN

        headings = [environment.wave_direction, environment.current_direction,
                    environment.wind_direction]
        forces = np.array([F_wave_drift, F_current, F_wind])
        north = forces @ cosdg(headings)
        east = forces @ sindg(headings)
        F_total = np.hypot(north, east)
        if F_total <= np.finfo(float).eps * forces.sum():
            F_total = 0.0
            direction = float("nan")  # Exact cancellation has no bearing.
        else:
            direction = np.degrees(np.arctan2(east, north)) % 360

        logger.info(
            f"Environmental loads: Wave={F_wave_drift:.1f} kN, "
            f"Current={F_current:.1f} kN, Wind={F_wind:.1f} kN, "
            f"Total={F_total:.1f} kN"
        )

        return EnvironmentalLoads(
            wave_drift_force=F_wave_drift,
            current_force=F_current,
            wind_force=F_wind,
            total_force=F_total,
            direction=direction
        )

    def analyze_line_tension(
        self,
        line: MooringLine,
        vessel_offset: Tuple[float, float, float],
        dynamic_factor: float = 1.0
    ) -> float:
        """
        Analyze mooring line tension for given vessel offset.

        Uses catenary analysis to estimate line tension.

        Args:
            line: Mooring line
            vessel_offset: Vessel offset (surge, sway, yaw in deg)
            dynamic_factor: Dynamic amplification factor (DAF)

        Returns:
            Maximum line tension (kN)

        Raises:
            ValueError: If a uniform grounded catenary cannot match the line geometry.
        """
        self.resolve_analysis_method(dynamic_factor)
        result, _, _ = self._grounded_line(line, vessel_offset)
        max_tension = result.fairlead_tension * float(dynamic_factor)
        if not np.isfinite(max_tension):
            raise ValueError(f"Line {line.line_id} returned a nonfinite tension")
        return float(max_tension)

    def surge_restoring(self, vessel_offset: Tuple[float, float, float]) -> SurgeState:
        """Resolve the grounded spread at prescribed surge, sway (m) and yaw (deg).

        The tangent holds sway and yaw fixed. It uses the same inextensible
        geometry as the offset solve, including the change in line direction.
        At lift-off only the grounded side of the derivative applies.
        """
        if not self.system.lines:
            raise ValueError("Surge restoring requires at least one line")
        force = stiffness = 0.0
        tensions = {}
        for line in self.system.lines:
            if line.line_id in tensions:
                raise ValueError("Surge restoring requires unique line IDs")
            result, segment, cosine = self._grounded_line(line, vessel_offset)
            reach = result.horizontal_distance + result.grounded_length
            radial = self.analyzer.calculate_stiffness(segment, result).geometric_stiffness
            # F_x = H*c, c = (anchor_x - fairlead_x)/reach. Differentiating
            # gives -dF_x/dx = (dH/dreach)*c² + H*(1-c²)/reach.
            force += result.horizontal_tension * cosine
            stiffness += radial * cosine**2 + result.horizontal_tension * (1 - cosine**2) / reach
            tensions[line.line_id] = float(result.fairlead_tension)
        if not np.isfinite([force, stiffness, *tensions.values()]).all():
            raise ValueError("Nonfinite surge response")
        return SurgeState(float(force), float(stiffness), tensions)

    def _grounded_line(
        self, line: MooringLine, vessel_offset: Tuple[float, float, float],
    ) -> Tuple[CatenaryResult, MooringLineProperties, float]:
        """Return the solved line, uniform properties and direction cosine toward the anchor."""
        if not line.segments:
            raise ValueError(f"Line {line.line_id} requires at least one segment")

        for part in line.segments:
            positive("segment MBL", part.mbl)
        if not 0 <= line.pretension < line.min_mbl:
            raise ValueError(
                f"Line {line.line_id} pretension {line.pretension:g} kN must be nonnegative "
                f"and below the minimum breaking load {line.min_mbl:g} kN"
            )

        # Calculate fairlead position with vessel offset
        fairlead = np.array(line.fairlead_location)
        anchor = np.array(line.anchor.location)

        offset_x, offset_y, yaw = vessel_offset

        # Rotate the vessel-local fairlead before translating to its global position.
        angle = np.radians(yaw)
        cos_yaw, sin_yaw = np.cos(angle), np.sin(angle)
        x = cos_yaw * fairlead[0] - sin_yaw * fairlead[1] + offset_x
        y = sin_yaw * fairlead[0] + cos_yaw * fairlead[1] + offset_y
        h_dist = np.hypot(x - anchor[0], y - anchor[1])

        # Vertical height
        z = fairlead[2] - anchor[2]

        if not all(np.isfinite(part.length) and part.length > 0 for part in line.segments):
            raise ValueError(
                f"Line {line.line_id} segment lengths must be finite and positive"
            )
        # The grounded branch rests the line on the seabed at the anchor, so the
        # anchor must lie on the modelled bed (z = -water_depth, surface at 0).
        bed = -self.system.water_depth
        if not isclose(anchor[2], bed, rel_tol=1e-9, abs_tol=1e-6):
            raise ValueError(
                f"Line {line.line_id} anchor elevation {anchor[2]:g} m is not on the "
                f"modelled bed at {bed:g} m; a grounded catenary needs bed support"
            )
        segment = replace(line.segments[0], length=line.total_length)
        if any(part.weight_water != segment.weight_water for part in line.segments):
            raise ValueError(f"Line {line.line_id} requires uniform submerged weight")
        if segment.weight_water <= 0:
            raise ValueError("Touchdown catenary requires positive submerged weight")
        length = segment.length
        if not 0 < z < length:
            raise ValueError(f"Line {line.line_id} requires a positive rise below its length")

        # Cable Structures (1981): X = L - s + x. As H tends to zero
        # X tends to L - z. At lift-off s = L and H = w*(L² - z²)/(2*z).
        w = segment.weight_water * self.analyzer.g / 1000
        h_liftoff = w * (length - z) * (length + z) / (2 * z)

        def reach(horizontal_tension):
            if horizontal_tension == 0:
                return length - z
            result = self.analyzer.solve_catenary(segment, horizontal_tension, z)
            return result.grounded_length + result.horizontal_distance

        max_reach = reach(h_liftoff)
        at_liftoff = isclose(h_dist, max_reach)
        if h_dist <= length - z or (h_dist > max_reach and not at_liftoff):
            raise ValueError(
                f"Line {line.line_id} reach {h_dist:g} m is outside the grounded catenary range"
            )
        if at_liftoff:
            horizontal_tension = h_liftoff
        else:
            horizontal_tension = brentq(lambda h: reach(h) - h_dist, 0, h_liftoff)
        result = self.analyzer.solve_catenary(segment, horizontal_tension, z)
        if not isclose(result.grounded_length + result.horizontal_distance, h_dist):
            raise ValueError(f"Line {line.line_id} grounded catenary reach did not close")
        # A stated pretension is the static fairlead load at zero vessel offset.
        # Zero leaves the load to geometry. Check the reference reach even
        # when the prescribed offset changes the operating tension.
        if line.pretension:
            h0 = line.pretension - w * z
            neutral = np.hypot(*(anchor[:2] - fairlead[:2]))
            if not 0 < h0 <= h_liftoff or not isclose(reach(h0), neutral, abs_tol=1e-6):
                raise ValueError(f"Line {line.line_id} pretension conflicts with zero-offset geometry")
        return result, segment, float((anchor[0] - x) / h_dist)

    @classmethod
    def resolve_analysis_method(
        cls, dynamic_factor: float, analysis_method: Optional[str] = None
    ) -> str:
        """Return the analysis method that selects the line-strength factor.

        Raises:
            ValueError: For an unknown method, a nonfinite factor or a factor
                below 1.0, or a dynamic method with a factor of 1.0.
        """
        factor = float(dynamic_factor)
        if not np.isfinite(factor) or factor < 1.0:
            raise ValueError(
                f"dynamic_factor must be finite and at least 1.0, got {dynamic_factor!r}"
            )
        if analysis_method is None:
            return 'quasi_static' if factor == 1.0 else 'dynamic'
        if analysis_method not in cls.ANALYSIS_METHODS:
            raise ValueError(
                f"analysis_method must be one of {cls.ANALYSIS_METHODS}, "
                f"got {analysis_method!r}"
            )
        if analysis_method == 'dynamic' and factor == 1.0:
            raise ValueError(
                "analysis_method='dynamic' needs a dynamic_factor above 1.0: the "
                "designer solves a static catenary, and the dynamic strength "
                "factor does not apply to a quasi-static tension"
            )
        return analysis_method

    def analyze_intact_condition(
        self,
        load_case: DesignLoadCase,
        vessel_offset: Tuple[float, float, float] = (0.0, 0.0, 0.0),
        dynamic_factor: float = 1.5,
        analysis_method: Optional[str] = None,
    ) -> List[MooringDesignResult]:
        """
        Analyze mooring system in intact condition.

        Args:
            load_case: Design load case
            vessel_offset: Vessel offset (surge, sway, yaw)
            dynamic_factor: Dynamic amplification factor
            analysis_method: ``"quasi_static"``, ``"dynamic"`` or None; see
                the class docstring for how it selects the strength factor.

        Returns:
            List of design results per line
        """
        if load_case.condition == ConditionType.TRANSIENT:
            raise self._transient_error(load_case)

        method = self.resolve_analysis_method(dynamic_factor, analysis_method)
        results = []
        sf_required = self.SAFETY_FACTORS[ConditionType.INTACT][method]
        strength_details = mooring_strength_factor_details(
            self._abs_condition(load_case.condition, method),
            sf_required,
        )

        logger.info(f"Analyzing intact condition: {load_case.name}")

        for line in self.system.lines:
            # Calculate line tension
            max_tension = self.analyze_line_tension(
                line,
                vessel_offset,
                dynamic_factor
            )

            # Get minimum MBL
            actual_mbl = line.min_mbl

            # Calculate safety factor
            if max_tension > 0 and max_tension < float('inf'):
                sf_actual = actual_mbl / max_tension
                utilization = max_tension / actual_mbl
                passes = bool(within_limit(sf_required, sf_actual))
            else:
                sf_actual = 0.0
                utilization = 1.0
                passes = False

            min_mbl_required = max_tension * sf_required

            results.append(MooringDesignResult(
                line_id=line.line_id,
                load_case=load_case.name,
                max_tension=max_tension,
                min_mbl_required=min_mbl_required,
                actual_mbl=actual_mbl,
                safety_factor=sf_actual,
                utilization=utilization,
                passes=passes,
                details={
                    'condition': 'intact',
                    **strength_details,
                    'analysis_method': method,
                    'strength_factor': sf_required,
                    'dynamic_factor': dynamic_factor,
                    'vessel_offset': vessel_offset
                }
            ))

        return results

    def analyze_damaged_condition(
        self,
        load_case: DesignLoadCase,
        vessel_offset: Tuple[float, float, float] = (0.0, 0.0, 0.0),
        dynamic_factor: float = 1.5,
        analysis_method: Optional[str] = None,
    ) -> List[MooringDesignResult]:
        """
        Check survivors at the prescribed offset. A new equilibrium is not solved.

        Args:
            load_case: Design load case with damaged_line_id specified
            vessel_offset: Vessel offset (surge, sway, yaw)
            dynamic_factor: Dynamic amplification factor
            analysis_method: ``"quasi_static"``, ``"dynamic"`` or None; see
                the class docstring for how it selects the strength factor.

        Returns:
            List of design results for remaining lines
        """
        if load_case.condition == ConditionType.TRANSIENT:
            raise self._transient_error(load_case)
        if load_case.damaged_line_id is None:
            raise ValueError("damaged_line_id must be specified for damaged condition")

        matches = sum(line.line_id == load_case.damaged_line_id for line in self.system.lines)
        if matches != 1:
            raise ValueError(f"damaged_line_id {load_case.damaged_line_id!r} must match exactly one line")

        method = self.resolve_analysis_method(dynamic_factor, analysis_method)
        results = []
        sf_required = self.SAFETY_FACTORS[ConditionType.DAMAGED][method]
        strength_details = mooring_strength_factor_details(
            self._abs_condition(load_case.condition, method),
            sf_required,
        )

        logger.info(
            f"Analyzing damaged condition: {load_case.name}, "
            f"failed line: {load_case.damaged_line_id}"
        )

        # Remaining lines
        remaining_lines = [
            line for line in self.system.lines
            if line.line_id != load_case.damaged_line_id
        ]

        if not remaining_lines:
            raise ValueError("No remaining lines after damage")

        for line in remaining_lines:
            # At a prescribed offset each survivor retains its own geometry.
            max_tension = self.analyze_line_tension(
                line,
                vessel_offset,
                dynamic_factor
            )

            # Get minimum MBL
            actual_mbl = line.min_mbl

            # Calculate safety factor
            if max_tension > 0 and max_tension < float('inf'):
                sf_actual = actual_mbl / max_tension
                utilization = max_tension / actual_mbl
                passes = bool(within_limit(sf_required, sf_actual))
            else:
                sf_actual = 0.0
                utilization = 1.0
                passes = False

            min_mbl_required = max_tension * sf_required

            results.append(MooringDesignResult(
                line_id=line.line_id,
                load_case=load_case.name,
                max_tension=max_tension,
                min_mbl_required=min_mbl_required,
                actual_mbl=actual_mbl,
                safety_factor=sf_actual,
                utilization=utilization,
                passes=passes,
                details={
                    'condition': 'damaged',
                    **strength_details,
                    'failed_line': load_case.damaged_line_id,
                    'load_increase_factor': 1.0,
                    'analysis_method': method,
                    'strength_factor': sf_required,
                    'dynamic_factor': dynamic_factor,
                    'vessel_offset': vessel_offset
                }
            ))

        return results

    def _abs_condition(
        self, condition: ConditionType, method: str = 'dynamic'
    ) -> Optional[MooringCondition]:
        """Return the registered ABS row, which covers mobile and permanent moorings.

        CALM and SALM systems are mooring terminals, outside the registered rows.
        """
        if self.system.system_type in (MooringType.CALM, MooringType.SALM):
            return None
        return {
            (ConditionType.INTACT, 'dynamic'): MooringCondition.INTACT_DYNAMIC,
            (ConditionType.DAMAGED, 'dynamic'): MooringCondition.DAMAGED_DYNAMIC,
            (ConditionType.INTACT, 'quasi_static'): MooringCondition.INTACT_QUASI_STATIC,
            (ConditionType.DAMAGED, 'quasi_static'): MooringCondition.DAMAGED_QUASI_STATIC,
        }.get((condition, method))

    @staticmethod
    def _transient_error(load_case: DesignLoadCase) -> ValueError:
        message = f"{load_case.name}: an applicable transient strength criterion is required"
        if load_case.damaged_line_id is not None:
            message += (
                f". Loss of line {load_case.damaged_line_id!r} also requires "
                "peak tensions for the surviving lines"
            )
        return ValueError(message)

    def analyze_all_conditions(
        self,
        load_cases: List[DesignLoadCase],
        vessel_offset: Tuple[float, float, float] = (0.0, 0.0, 0.0),
        dynamic_factor: float = 1.5,
        analysis_method: Optional[str] = None,
    ) -> List[MooringDesignResult]:
        """
        Analyze intact and damaged load cases. Transient assessments are unsupported.

        Args:
            load_cases: List of design load cases
            vessel_offset: Vessel offset
            dynamic_factor: Dynamic amplification factor
            analysis_method: ``"quasi_static"``, ``"dynamic"`` or None; see
                the class docstring for how it selects the strength factor.

        Returns:
            Combined list of all design results
        """
        all_results = []

        for load_case in load_cases:
            if load_case.condition == ConditionType.INTACT:
                results = self.analyze_intact_condition(
                    load_case,
                    vessel_offset,
                    dynamic_factor,
                    analysis_method,
                )
            elif load_case.condition == ConditionType.DAMAGED:
                results = self.analyze_damaged_condition(
                    load_case,
                    vessel_offset,
                    dynamic_factor,
                    analysis_method,
                )
            elif load_case.condition == ConditionType.TRANSIENT:
                raise self._transient_error(load_case)
            else:
                raise ValueError(f"Unsupported load condition: {load_case.condition!r}")

            all_results.extend(results)

        return all_results

    def generate_design_summary(
        self,
        results: List[MooringDesignResult]
    ) -> Dict:
        """
        Generate summary of design analysis results.

        Args:
            results: List of design results

        Returns:
            Dictionary with summary statistics
        """
        if not results:
            return {'status': 'No results'}

        # Group by load case
        by_load_case = {}
        for result in results:
            if result.load_case not in by_load_case:
                by_load_case[result.load_case] = []
            by_load_case[result.load_case].append(result)

        # Overall statistics. A result with no finite tension (safety factor
        # 0) was not evaluated: it reads "not evaluated" and is never hidden
        # behind the evaluated minimum or shown with its placeholder
        # utilisation (#5438).
        all_pass = all(r.passes for r in results)
        evaluated = [r for r in results if r.safety_factor > 0]

        def required(r):
            return r.details.get('strength_factor')

        def shown_sf(r):
            if r.safety_factor <= 0:
                return NOT_EVALUATED
            if required(r) is None:
                return round(r.safety_factor, 2)
            # A safety factor below its requirement never reads as it.
            return display_round(r.safety_factor, 2, required(r))

        def demand_ratio(r):
            # Required over actual safety factor; above 1 the line fails.
            if r.safety_factor <= 0:
                return math.inf
            return (required(r) or 1.0) / r.safety_factor

        def least_sf(group):
            rated = [r for r in group if r.safety_factor > 0]
            if not rated:
                return NOT_EVALUATED
            return shown_sf(min(rated, key=lambda r: r.safety_factor))

        # Governing line: the largest required/actual safety factor, which is
        # the case that decides the verdict (#5438).
        critical_result = max(results, key=demand_ratio)
        max_util = (
            round(max(r.utilization for r in evaluated), 3)
            if evaluated else NOT_EVALUATED
        )
        avg_sf = (
            round(float(np.mean([r.safety_factor for r in evaluated])), 2)
            if evaluated else NOT_EVALUATED
        )

        summary = {
            'overall_status': 'PASS' if all_pass else 'FAIL',
            'n_load_cases': len(by_load_case),
            'n_results': len(results),
            'min_safety_factor': least_sf(results),
            'max_utilization': max_util,
            'avg_safety_factor': avg_sf,
            'critical_line': {
                'line_id': critical_result.line_id,
                'load_case': critical_result.load_case,
                'safety_factor': shown_sf(critical_result),
                'utilization': (
                    round(critical_result.utilization, 3)
                    if critical_result.safety_factor > 0 else NOT_EVALUATED
                ),
            },
            'by_load_case': {
                lc: {
                    'n_lines': len(res),
                    'strength_factor_bases': sorted({
                        r.details['strength_factor_basis'] for r in res if 'strength_factor_basis' in r.details
                    }),
                    'analysis_methods': sorted({
                        r.details['analysis_method'] for r in res if 'analysis_method' in r.details
                    }),
                    'all_pass': all(r.passes for r in res),
                    'min_sf': least_sf(res),
                }
                for lc, res in by_load_case.items()
            }
        }

        return summary
