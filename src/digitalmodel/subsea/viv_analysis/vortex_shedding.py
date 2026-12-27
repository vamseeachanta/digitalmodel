#!/usr/bin/env python3
"""
ABOUTME: Vortex shedding frequency calculator using Strouhal number relationship
with current profile handling and Reynolds number effects.
"""

import numbers

import numpy as np
from typing import List, Optional
import logging

from digitalmodel.common import validate as _v

from .models import (
    TubularMember,
    CurrentProfile,
    CurrentProfileType,
    FluidProperties,
    VortexSheddingResult,
    STROUHAL_NUMBERS
)

from .validation import require_positive, require_nonnegative

logger = logging.getLogger(__name__)


class VortexSheddingAnalyzer:
    """
    Analyze vortex shedding frequencies for tubular members.

    Uses Strouhal number relationship: f_s = St * V / D
    """

    def __init__(self, fluid: Optional[FluidProperties] = None):
        """
        Initialize vortex shedding analyzer.

        Args:
            fluid: Fluid properties (defaults to seawater)
        """
        self.fluid = fluid or FluidProperties()

    def shedding_frequency(
        self,
        diameter: float,
        velocity: float,
        strouhal_number: float = 0.2
    ) -> float:
        """
        Calculate vortex shedding frequency.

        f_s = St * V / D

        Args:
            diameter: Cylinder diameter (m)
            velocity: Current velocity (m/s)
            strouhal_number: Strouhal number (dimensionless, typically 0.2)

        Returns:
            Shedding frequency (Hz)
        """
        # Booleans are flags, not lengths, speeds or Strouhal numbers (#7850 F2).
        for label, value in (("diameter", diameter), ("velocity", velocity),
                             ("strouhal_number", strouhal_number)):
            if isinstance(value, (bool, np.bool_)):
                raise ValueError(f"{label} must be a real number, not a boolean")
        require_positive("Diameter", diameter)
        require_nonnegative("Velocity", velocity)
        require_positive("Strouhal number", strouhal_number)

        f_s = strouhal_number * velocity / diameter
        require_nonnegative("Shedding frequency", f_s)
        return f_s

    def reynolds_number(
        self,
        diameter: float,
        velocity: float
    ) -> float:
        """
        Calculate Reynolds number.

        Re = V * D / ν

        Args:
            diameter: Cylinder diameter (m)
            velocity: Flow velocity (m/s)

        Returns:
            Reynolds number (dimensionless)
        """
        require_positive("Diameter", diameter)
        require_nonnegative("Velocity", velocity)
        for name, value in (("diameter", diameter), ("velocity", velocity),
                            ("kinematic_viscosity", self.fluid.kinematic_viscosity)):
            if isinstance(value, (bool, np.bool_)):
                raise ValueError(f"{name} must be a real number, not a boolean")
        require_positive("Kinematic viscosity", self.fluid.kinematic_viscosity)
        Re = velocity * diameter / self.fluid.kinematic_viscosity
        return Re

    def strouhal_from_reynolds(
        self,
        reynolds_number: float,
        surface_roughness: str = 'smooth'
    ) -> float:
        """
        Get Strouhal number based on Reynolds number and surface condition.

        For most offshore applications (Re > 1e5), St ≈ 0.2

        Args:
            reynolds_number: Reynolds number
            surface_roughness: 'smooth', 'rough', 'straked', etc.

        Returns:
            Strouhal number
        """
        if not isinstance(surface_roughness, str) or surface_roughness not in STROUHAL_NUMBERS:
            choices = ", ".join(sorted(STROUHAL_NUMBERS))
            raise ValueError(f"surface_roughness must be one of: {choices}")
        # numbers.Real covers NumPy integer and float scalars (issue 6233);
        # bool and numpy.bool_ are refused as flags, not Reynolds numbers.
        if isinstance(reynolds_number, (bool, np.bool_)) or not isinstance(
            reynolds_number, numbers.Real
        ):
            raise ValueError("reynolds_number must be a real number")
        reynolds_number = float(reynolds_number)
        require_nonnegative("reynolds_number", reynolds_number)
        base_st = STROUHAL_NUMBERS[surface_roughness]

        # For subcritical flow (Re < 2e5), use base value
        # For supercritical (Re > 3.5e6), St can vary
        # For most offshore: 1e5 < Re < 1e7, St ≈ 0.2

        if reynolds_number < 1e3:
            # The existing low-Re warning branch has no qualified coefficient.
            # A single Re=100 benchmark cannot establish a general correlation.
            raise ValueError(
                "reynolds_number below 1000 has no qualified automatic Strouhal "
                "coefficient: the existing low-Re branch carried no qualified coefficient; "
                "the repository Re=100 benchmark (St 0.1655 against reference 0.164) "
                "cannot establish a general correlation"
            )

        return base_st

    def analyze_member(
        self,
        member: TubularMember,
        current_velocity: float,
        strouhal_number: Optional[float] = None,
        depth: Optional[float] = None,
        surface_condition: str = 'smooth'
    ) -> VortexSheddingResult:
        """
        Analyze vortex shedding for a tubular member.

        Args:
            member: Tubular member properties
            current_velocity: Current velocity (m/s)
            strouhal_number: Strouhal number (if None, use Reynolds-dependent)
            depth: Depth for reporting (m, optional)
            surface_condition: Surface condition key for Strouhal selection

        Returns:
            VortexSheddingResult with shedding frequency and Re. Zero current
            gives zero frequency without a lookup. Automatic selection at
            0 < Re < 1000 raises because no general correlation is qualified.
        """
        D = member.outer_diameter

        # Reynolds number
        Re = self.reynolds_number(D, current_velocity)

        # Zero flow establishes f_s=0 without a qualified St correlation.
        # Retain the numeric result schema and validate automatic surface keys.
        if current_velocity == 0 and strouhal_number is None:
            if not isinstance(surface_condition, str) or surface_condition not in STROUHAL_NUMBERS:
                choices = ", ".join(sorted(STROUHAL_NUMBERS))
                raise ValueError(f"surface_roughness must be one of: {choices}")
            strouhal_number = STROUHAL_NUMBERS[surface_condition]

        # Strouhal number
        if strouhal_number is None:
            strouhal_number = self.strouhal_from_reynolds(
                Re,
                surface_roughness=surface_condition
            )

        # Shedding frequency
        f_s = self.shedding_frequency(D, current_velocity, strouhal_number)

        return VortexSheddingResult(
            diameter=D,
            current_velocity=current_velocity,
            strouhal_number=strouhal_number,
            shedding_frequency=f_s,
            reynolds_number=Re,
            depth=depth
        )

    def analyze_with_profile(
        self,
        member: TubularMember,
        current_profile: CurrentProfile,
        n_points: int = 20,
        strouhal_number: Optional[float] = None,
        surface_condition: str = 'smooth'
    ) -> List[VortexSheddingResult]:
        """
        Analyze vortex shedding along member length with current profile.

        Args:
            member: Tubular member
            current_profile: Current velocity profile
            n_points: Uniform grid size, an integer >= 2 (NumPy integers
                accepted; booleans, timedelta, text and fractions raise).
                In-range custom knots off the grid are added with
                ``peak_only=True``: they count for the maximum, not the RMS.
            strouhal_number: Strouhal number (if None, use Re-dependent)
            surface_condition: Surface condition key for the automatic
                Strouhal selection, passed to ``analyze_member`` (#7850 F1)

        Returns:
            List of VortexSheddingResult at different depths. The depth is the
            distance along the member from its top, which is taken at the
            surface (0 to ``member.length``); a vertical member is assumed.
        """
        results = []

        # Depths along member (assuming vertical or near-vertical)
        length = _v.positive("Length", member.length)
        try:
            _v.real("n_points", n_points)  # refuses bool, timedelta, text, complex
        except TypeError as exc:
            raise ValueError("n_points must be an integer of at least two") from exc
        if not isinstance(n_points, numbers.Integral) or n_points < 2:
            raise ValueError("n_points must be an integer of at least two")
        grid = np.linspace(0, length, int(n_points))
        depths = grid
        if current_profile.profile_type == CurrentProfileType.CUSTOM:
            knots, speeds = current_profile.custom_points()
            depths = np.union1d(grid, knots[(knots >= 0) & (knots <= length)])
            velocities = np.interp(depths, knots, speeds)
        else:
            velocities = map(current_profile.velocity_at_depth, depths)
        # union1d returns the grid values unchanged, so exact matching is valid.
        on_grid = np.isin(depths, grid)

        for depth, velocity, uniform in zip(depths, velocities, on_grid):
            result = self.analyze_member(
                member,
                velocity,
                strouhal_number=strouhal_number,
                depth=depth,
                surface_condition=surface_condition
            )
            result.peak_only = not bool(uniform)
            results.append(result)

        return results

    def dominant_shedding_frequency(
        self,
        shedding_results: List[VortexSheddingResult]
    ) -> float:
        """
        Get dominant shedding frequency from profile analysis.

        Uses maximum frequency (highest current) as representative.

        Args:
            shedding_results: List of shedding results along length

        Returns:
            Dominant shedding frequency (Hz)
        """
        return max(self._frequencies(shedding_results))

    @staticmethod
    def _frequencies(results):
        """Finite, non-negative frequencies of a non-empty list of results."""
        if not results:
            raise ValueError("No shedding results provided")
        try:
            return _v.non_negative_values(
                "Shedding frequency", [r.shedding_frequency for r in results])
        except TypeError as exc:
            raise ValueError(f"Shedding frequency must be finite and nonnegative: {exc}") from exc

    def rms_shedding_frequency(
        self,
        shedding_results: List[VortexSheddingResult]
    ) -> float:
        """
        Calculate RMS shedding frequency along length.

        Args:
            shedding_results: List of shedding results

        Returns:
            RMS frequency (Hz) over the results not marked ``peak_only``.
            ``analyze_with_profile`` marks custom knots added off its uniform
            grid that way, so redundant knots cannot reweight the RMS; they
            still count for ``dominant_shedding_frequency``.

        Accepted inputs: a non-empty list of results whose frequencies are
        finite reals >= 0 (NaN, None, booleans, complex and time values
        raise), with at least one result not marked ``peak_only``.
        """
        frequencies = self._frequencies(shedding_results)
        keep = np.array([not getattr(r, "peak_only", False) for r in shedding_results])
        if not keep.any():
            raise ValueError("RMS needs at least one result on the uniform grid")
        return np.sqrt(np.mean(frequencies[keep]**2))
