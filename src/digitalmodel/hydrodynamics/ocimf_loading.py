#!/usr/bin/env python3
"""
ABOUTME: OCIMF wind and current loading calculations for vessels following
Oil Companies International Marine Forum guidelines.
"""

import numpy as np
from typing import Dict, Tuple, Optional
from digitalmodel.common.validate import finite, non_negative, positive
from .models import VesselProperties, EnvironmentalConditions


_DEFAULT_DENSITY = object()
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


def _sign_or_zero(component: float) -> float:
    """Sign of a direction cosine, 0 where it is zero to rounding."""
    return 0.0 if abs(component) < 1e-12 else float(np.sign(component))


class OCIMFLoading:
    """
    Calculate wind and current loads per OCIMF guidelines

    Implements environmental loading calculations from:
    - OCIMF: Mooring Equipment Guidelines (MEG4)
    - OCIMF: Prediction of Wind and Current Loads on VLCCs

    Reference: OCIMF MEG4 Chapter 3 - Environmental Forces
    """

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
        water_density: object = _DEFAULT_DENSITY
    ) -> Dict[str, float | str | dict[str, float]]:
        """
        Calculate current loads on vessel

        With q = 0.5 · ρ · V², L = length overall, B = beam, T = draft:

        - Fx = q · (B · T) · Cx · sign(cos θ), Cx = 0.45 + 0.1 · |cos θ|,
          times 0.3 when 45° <= |θ| <= 135° (θ wrapped to [-180°, 180°)).
          The reduced band includes headings within 1e-9 relative of either edge.
        - Fy = q · (L · T) · Cy · sign(sin θ), Cy = 1.2 + 0.4 · |cos θ|
        - Mz = q · (L · T) · L · Cmz, Cmz = 0.4 · sin θ · (1 + |cos θ|)

        Zero-component convention: sign(x) = 0 when |x| < 1e-12, so Fy = 0
        at 0° and 180° and Fx = 0 at 90° and 270°. Fx is positive for a head
        current (0°) and negative for a stern current (180°); Fy is positive
        at 90° and negative at 270°.

        The surge coefficient is normalised on the frontal underwater area
        B · T, not on L · T (#8571). These coefficients are uncited empirical
        screening values, not OCIMF tabulated coefficients. OCIMF C_Xc is
        applied to L_BP · T (OCIMF, Estimating the Environmental Loads on
        Anchoring Systems, 2010, §4.2.1 step 5; also Oh, Ham & Ku (2020),
        Eq. 7), so OCIMF C_Xc values must not be used with this B · T
        basis, nor these Cx values with L · T. The
        result reports the areas used under ``reference_areas_m2`` and
        ``coefficient_basis``.

        Args:
            vessel: VesselProperties with real, finite, positive length_overall,
                beam and draft in metres
            current_speed: Current speed (m/s), real, finite, >= 0
            current_direction: Current direction from bow (degrees,
                0=head current), real and finite
            water_density: Water density (kg/m³), real, finite, > 0.
                Omitting this argument uses ``self.rho_water``

        Booleans, masked entries, None, NaN, infinity, complex values,
        dates, durations and text raise TypeError or ValueError.

        Returns:
            Loads under Fx_surge_N, Fy_sway_N and Mz_yaw_Nm, together with
            the input speed and direction, reference areas and coefficient basis.

        Directions that differ by 360 degrees give the same loads, and a load
        component is zero where the current has no component along it (0, 90,
        180 and 270 degrees).

        Reference: OCIMF MEG4 Section 3.2
        """
        if not isinstance(vessel, VesselProperties):
            raise TypeError("vessel must be a VesselProperties instance")
        current_speed = non_negative("current_speed", current_speed)
        current_direction = finite("current_direction", current_direction)
        if water_density is _DEFAULT_DENSITY:
            water_density = self.rho_water
        water_density = positive("water_density", water_density)

        # Wrap to [-180, 180): 270 degrees used to take the head-current branch (HY-16)
        wrapped = (current_direction + 180.0) % 360.0 - 180.0
        theta = np.deg2rad(wrapped)
        # cos(90 deg) and sin(180 deg) are about 1e-16, not 0; np.sign would
        # turn that rounding into a full load component.
        cos_sign = _sign_or_zero(np.cos(theta))
        sin_sign = _sign_or_zero(np.sin(theta))

        # Projected underwater areas for the screening coefficients (#8571)
        L = positive("vessel.length_overall", vessel.length_overall)
        B = positive("vessel.beam", vessel.beam)
        T = positive("vessel.draft", vessel.draft)
        A_long = B * T

        # Lateral projected area
        A_lat = L * T

        # Current coefficients (empirical)
        # Surge coefficient
        Cx = 0.45 + 0.1 * np.abs(np.cos(theta))

        # Sway coefficient
        Cy = 1.2 + 0.4 * np.abs(np.cos(theta))

        # Yaw moment coefficient
        Cmz = 0.4 * np.sin(theta) * (1 + np.abs(np.cos(theta)))

        # Dynamic pressure
        q = 0.5 * water_density * current_speed**2

        # Calculate forces
        # Surge force
        # A heading within rounding of 45 or 135 degrees is on the band edge
        # and takes the reduced branch, as an exact 45 or 135 does.
        on_edge = any(np.isclose(abs(wrapped), edge, rtol=1e-9, atol=0.0)
                      for edge in (45.0, 135.0))
        if not on_edge and (abs(wrapped) < 45.0 or abs(wrapped) > 135.0):
            # More head/stern current
            Fx = q * A_long * Cx * cos_sign
        else:
            # Beam current
            Fx = q * A_long * Cx * 0.3 * cos_sign

        # Sway force
        Fy = q * A_lat * Cy * sin_sign

        # Yaw moment
        Mz = q * A_lat * L * Cmz

        return {
            'Fx_surge_N': float(Fx),
            'Fy_sway_N': float(Fy),
            'Mz_yaw_Nm': float(Mz),
            'current_speed_m_s': current_speed,
            'current_direction_deg': current_direction,
            'reference_areas_m2': {'Fx_surge_N': float(A_long), 'Fy_sway_N': float(A_lat)},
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
