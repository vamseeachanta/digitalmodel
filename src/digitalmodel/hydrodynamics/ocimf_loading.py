#!/usr/bin/env python3
"""
ABOUTME: Screening estimates of wind and current loading on vessels.
"""

import math
from types import EllipsisType
from typing import Dict, Tuple, Optional

import numpy as np
from digitalmodel.common.validate import finite, non_negative, positive
from .models import VesselProperties, EnvironmentalConditions


_ESTIMATED_AREA_BASIS = (
    "estimated: freeboard = 0.3 x beam (no freeboard or wind area supplied)"
)


def _freeboard_and_basis(vessel: VesselProperties) -> Tuple[float, str]:
    """Freeboard used for wind-area estimates, with its basis (HY-06).

    A missing freeboard (None) falls back to 0.3 x beam and the result is
    flagged as estimated; an explicit freeboard must be finite and positive.
    """
    if vessel.freeboard is None:
        return vessel.beam * 0.3, _ESTIMATED_AREA_BASIS
    freeboard = vessel.freeboard
    if isinstance(freeboard, bool) or not np.isfinite(freeboard) or freeboard <= 0:
        raise ValueError(
            f"vessel freeboard must be a finite positive number, got {freeboard!r}"
        )
    return float(freeboard), "freeboard"


class OCIMFLoading:
    """Screen vessel loads using simplified wind and current models."""

    def __init__(self):
        """Initialize OCIMF loading calculator"""
        self.rho_air = 1.225  # kg/m³ (air density at 15°C)
        self.rho_water = 1025.0  # kg/m³ (seawater density)

    def wind_load(
        self,
        vessel: VesselProperties,
        wind_speed: float,
        wind_direction: float = 0.0,
        air_density: Optional[float] = None
    ) -> Dict[str, float]:
        """
        Calculate wind loads on vessel

        F = 0.5 · ρ · V² · A · C

        Args:
            vessel: VesselProperties object
            wind_speed: 1-hour mean wind speed at 10m height (m/s)
            wind_direction: Wind direction from bow (degrees, 0=head wind)
            air_density: Air density (kg/m³), optional

        Returns:
            Dictionary with wind loads:
            - Fx: Surge force (N)
            - Fy: Sway force (N)
            - Mz: Yaw moment (N·m)

        Reference: OCIMF MEG4 Section 3.3
        """
        if air_density is None:
            air_density = self.rho_air

        # Convert direction to radians
        wind_speed = non_negative("wind_speed", wind_speed)
        theta = np.deg2rad(finite("wind_direction", wind_direction))

        # Estimate wind areas if not provided; the basis is reported (HY-06)
        area_basis = "declared wind areas"
        if vessel.frontal_wind_area is None or vessel.lateral_wind_area is None:
            freeboard, area_basis = _freeboard_and_basis(vessel)

        if vessel.frontal_wind_area is None:
            # Frontal area ≈ beam × freeboard
            frontal_area = vessel.beam * freeboard
        else:
            frontal_area = vessel.frontal_wind_area

        if vessel.lateral_wind_area is None:
            # Lateral area ≈ length × freeboard
            lateral_area = vessel.length_overall * freeboard
        else:
            lateral_area = vessel.lateral_wind_area

        # Wind coefficients (simplified empirical formulas)
        # For detailed analysis, use OCIMF wind tunnel data

        # Surge coefficient (longitudinal)
        Cx = 0.85 * np.abs(np.cos(theta))

        # Sway coefficient (lateral)
        Cy = 0.95 * np.abs(np.sin(theta))

        # Yaw moment coefficient
        Cmz = 0.18 * np.sin(theta) * np.cos(theta)

        # Dynamic pressure
        q = 0.5 * air_density * wind_speed**2

        # Calculate forces
        # Surge force (longitudinal)
        Fx = q * frontal_area * Cx * np.sign(np.cos(theta))

        # Sway force (transverse)
        Fy = q * lateral_area * Cy * np.sign(np.sin(theta))

        # Yaw moment (about center)
        # Moment arm ≈ L/2 for distributed lateral loading
        Mz = q * lateral_area * vessel.length_overall * Cmz

        return {
            'Fx_surge_N': float(Fx),
            'Fy_sway_N': float(Fy),
            'Mz_yaw_Nm': float(Mz),
            'wind_speed_m_s': wind_speed,
            'wind_direction_deg': wind_direction,
            'area_basis': area_basis,
            'area_estimated': area_basis == _ESTIMATED_AREA_BASIS,
        }

    def current_load(
        self,
        vessel: VesselProperties,
        current_speed: float,
        current_direction: float = 0.0,
        water_density: float | EllipsisType = ...,
    ) -> Dict[str, float | str | dict[str, float]]:
        """Screen steady current loads on a VesselProperties instance.

        All numeric inputs must be finite real scalars. Length overall L, beam B
        and draft T (m) must be positive. Speed V (m/s) is nonnegative. Heading
        θ is any angle in degrees from the bow, positive toward +sway (default 0°).
        Density ρ (kg/m³) must be positive. Omitting water_density uses
        self.rho_water (initially 1,025 kg/m³). Explicit None raises TypeError.

        With q = 0.5 · ρ · V², c = cos θ and s = sin θ, set c or s to zero
        when its magnitude is at most 1e-12. The signed loads are

        - Fx = q · (B · T) · Cx (N), Cx = 0.55 · c · |c|
        - Fy = q · (L · T) · Cy (N), where Cy is zero for s = 0, otherwise
          Cy = 1.2 · (0.908 · s − 0.116 · sin(3θ) − 0.033 · sin(5θ)) / 0.991
        - Mz = q · (L · T) · L · Cmz (N·m), Cmz = 0.4 · s · (1 + |c|)

        Return the loads, speed, supplied heading, projected areas under
        ``reference_areas_m2`` and their use under ``coefficient_basis``.

        Heading shapes follow TU Delft, Offshore Hydromechanics, §4.9.1,
        Eqs. 4.57 and 4.59 (https://ocw.tudelft.nl/wp-content/uploads/Part_1.pdf).
        Use the signed cosine squared factor only, without a friction fit,
        and normalize the deep-water tanker sway series at beam current.
        The head and beam coefficients (0.55 on B × T and 1.2 on L × T)
        and yaw model are legacy screening assumptions. OCIMF applies its
        longitudinal C_Xc to length between perpendiculars × draft (L_BP × T).
        Do not substitute that coefficient on the B × T basis here. See OCIMF,
        Estimating the Environmental Loads on Anchoring Systems (2010), §4.2.1
        step 5 and Appendix A, B7, and Oh, Ham & Ku (2020), Eq. 7.
        Shallow-water corrections are outside this model.
        """
        if not isinstance(vessel, VesselProperties):
            raise TypeError("vessel must be a VesselProperties instance")
        L = positive("length_overall", vessel.length_overall)
        B = positive("beam", vessel.beam)
        T = positive("draft", vessel.draft)
        current_speed = non_negative("current_speed", current_speed)
        current_direction = finite("current_direction", current_direction)
        density = positive(
            "water_density", self.rho_water if water_density is ... else water_density
        )

        theta = math.radians(math.remainder(current_direction, 360.0))
        c, s = math.cos(theta), math.sin(theta)
        # Suppress roundoff on the axes, including after whole turns.
        if math.isclose(c, 0.0, rel_tol=1e-9, abs_tol=1e-12):
            c = 0.0
        if math.isclose(s, 0.0, rel_tol=1e-9, abs_tol=1e-12):
            s = 0.0

        # Delft measures from astern. The odd sine terms are unchanged
        # under theta -> pi - theta, and this API takes head surge as positive.
        Cx = 0.55 * c * abs(c)
        lateral = 0.908 * s - 0.116 * math.sin(3 * theta) - 0.033 * math.sin(5 * theta)
        Cy = 1.2 * lateral / (0.908 + 0.116 - 0.033) if s else 0.0
        Cmz = 0.4 * s * (1 + abs(c))

        q = 0.5 * density * current_speed**2
        frontal_area = B * T
        lateral_area = L * T
        Fx = q * frontal_area * Cx
        Fy = q * lateral_area * Cy
        Mz = q * lateral_area * L * Cmz

        return {
            'Fx_surge_N': float(Fx),
            'Fy_sway_N': float(Fy),
            'Mz_yaw_Nm': float(Mz),
            'current_speed_m_s': current_speed,
            'current_direction_deg': current_direction,
            'reference_areas_m2': {'Fx_surge_N': frontal_area, 'Fy_sway_N': lateral_area},
            'coefficient_basis': "Fx: B x T; Fy: L x T; Mz: L x T x L",
        }

    def combined_environmental_load(
        self,
        vessel: VesselProperties,
        env: EnvironmentalConditions
    ) -> Dict[str, any]:
        """
        Calculate combined wind and current loads

        Args:
            vessel: VesselProperties object
            env: EnvironmentalConditions with wind and current

        Returns:
            Dictionary with individual and combined loads
        """
        # Wind loads
        wind_loads = self.wind_load(
            vessel,
            env.wind_speed,
            env.wind_direction,
            env.air_density
        )

        # Current loads
        current_loads = self.current_load(
            vessel,
            env.current_speed,
            env.current_direction,
            env.water_density
        )

        # Combined loads (vector sum)
        Fx_total = wind_loads['Fx_surge_N'] + current_loads['Fx_surge_N']
        Fy_total = wind_loads['Fy_sway_N'] + current_loads['Fy_sway_N']
        Mz_total = wind_loads['Mz_yaw_Nm'] + current_loads['Mz_yaw_Nm']

        # Resultant force magnitude and direction
        F_resultant = np.sqrt(Fx_total**2 + Fy_total**2)
        resultant_direction = np.rad2deg(np.arctan2(Fy_total, Fx_total))

        return {
            'wind_loads': wind_loads,
            'current_loads': current_loads,
            'combined_loads': {
                'Fx_surge_N': float(Fx_total),
                'Fy_sway_N': float(Fy_total),
                'Mz_yaw_Nm': float(Mz_total),
                'F_resultant_N': float(F_resultant),
                'resultant_direction_deg': float(resultant_direction),
            },
        }

    def estimate_wind_area(
        self,
        vessel: VesselProperties,
        area_type: str = 'lateral'
    ) -> float:
        """
        Estimate wind exposed area for vessel

        Args:
            vessel: VesselProperties object
            area_type: 'frontal' or 'lateral'

        Returns:
            Estimated wind area (m²)
        """
        # Estimate freeboard (0.3 x beam only when the freeboard is missing)
        freeboard, _ = _freeboard_and_basis(vessel)

        if area_type == 'frontal':
            # Frontal wind area
            return vessel.beam * freeboard
        elif area_type == 'lateral':
            # Lateral wind area
            return vessel.length_overall * freeboard
        else:
            raise ValueError(f"Unknown area_type '{area_type}'. Use 'frontal' or 'lateral'")

    def newman_drift_force(
        self,
        vessel: VesselProperties,
        wave_height: float,
        wave_period: float,
        wave_direction: float = 0.0,
        *,
        accept_period_independent: bool = False,
    ) -> Dict[str, float]:
        """
        Estimate mean drift force due to waves (period-independent placeholder)

        F_drift ≈ 0.5 · ρ · g · B · H² · C_d

        Args:
            vessel: VesselProperties object
            wave_height: Significant wave height (m)
            wave_period: Peak wave period (s); NOT used by the coefficients
            wave_direction: Wave direction from bow (degrees)
            accept_period_independent: must be True to obtain the estimate.
                The fixed coefficients do not depend on the wavelength-to-body
                ratio, so the drift force is the same for every period (HY-05).

        Returns:
            Dictionary with drift forces, flagged ``period_dependent=False``.

        Raises:
            NotImplementedError: unless ``accept_period_independent`` is True.
                Period-dependent mean drift requires QTF data from diffraction
                analysis.
        """
        if accept_period_independent is not True:
            raise NotImplementedError(
                "newman_drift_force does not model the wave-period dependence of "
                "mean drift; use QTF data from diffraction analysis, or pass "
                "accept_period_independent=True for the period-independent "
                "placeholder estimate"
            )
        theta = np.deg2rad(wave_direction)

        # Drift force coefficient (empirical)
        # Beam seas typically have highest drift forces
        Cd_surge = 0.05 * (1 + 0.5 * np.abs(np.cos(theta)))
        Cd_sway = 0.15 * np.abs(np.sin(theta))

        # Mean drift forces
        Fx_drift = 0.5 * self.rho_water * 9.81 * vessel.beam * wave_height**2 * Cd_surge
        Fy_drift = 0.5 * self.rho_water * 9.81 * vessel.length_overall * wave_height**2 * Cd_sway

        return {
            'Fx_drift_N': float(Fx_drift),
            'Fy_drift_N': float(Fy_drift),
            'wave_height_m': wave_height,
            'wave_period_s': wave_period,
            'wave_direction_deg': wave_direction,
            'period_dependent': False,
            'basis': (
                "period-independent placeholder coefficients; wave_period is not "
                "used. Use QTF data from diffraction analysis for design values."
            ),
        }
