#!/usr/bin/env python3
"""
ABOUTME: Natural frequency calculator for tubular members using beam vibration
theory with added mass effects and different boundary conditions.
"""

import math

import numpy as np
from typing import List, Optional
import logging

from digitalmodel.common import validate as _v
from digitalmodel.common.limits import within_limit

from .models import (
    TubularMember,
    FluidProperties,
    NaturalFrequencyResult,
    BoundaryCondition,
    canonical_boundary_condition,
)

from .validation import require_positive, require_nonnegative

logger = logging.getLogger(__name__)


def validate_section(member: TubularMember) -> None:
    require_positive("Diameter", member.outer_diameter)
    require_positive("Wall thickness", member.wall_thickness)
    if member.wall_thickness >= member.outer_diameter / 2:
        raise ValueError("Wall thickness must be less than the radius")
    require_positive("Young's modulus", member.material.youngs_modulus)


def beam_modal_length(member: TubularMember) -> float:
    """Beam span in metres. The eigenvalues already account for the end conditions."""
    # Only an explicit override scales the span, including for cantilevers.
    factor = (
        member.effective_length_factor
        if not getattr(member.effective_length_factor, "_viv_default_length_factor", False)
        else 1.0
    )
    require_positive("Effective length factor", factor)
    length = member.length * factor
    require_positive("Beam modal length", length)
    return length


class FrequencyCalculator:
    """
    Calculate natural frequencies for tubular members.

    Implements beam vibration equations for different boundary conditions
    with added mass effects from surrounding fluid.
    """

    # Eigenvalues (λL) for different boundary conditions and modes
    # Source: Blevins "Flow-Induced Vibration"
    EIGENVALUES = {
        BoundaryCondition.PINNED_PINNED: [
            np.pi, 2*np.pi, 3*np.pi, 4*np.pi, 5*np.pi, 6*np.pi
        ],
        BoundaryCondition.FIXED_FIXED: [
            4.730, 7.853, 10.996, 14.137, 17.279, 20.420
        ],
        BoundaryCondition.FIXED_PINNED: [
            3.927, 7.069, 10.210, 13.352, 16.493, 19.635
        ],
        BoundaryCondition.FREE_FREE: [
            4.730, 7.853, 10.996, 14.137, 17.279, 20.420
        ],
        BoundaryCondition.CANTILEVER: [
            1.875, 4.694, 7.855, 10.996, 14.137, 17.279
        ],
    }

    def __init__(self, fluid: Optional[FluidProperties] = None):
        """
        Initialize frequency calculator.

        Args:
            fluid: Fluid properties for added mass (defaults to seawater)
        """
        self.fluid = fluid or FluidProperties()
        self.g = 9.81  # m/s²

    def calculate_natural_frequency(
        self,
        member: TubularMember,
        mode: int = 1,
        include_added_mass: bool = True
    ) -> NaturalFrequencyResult:
        """
        Calculate natural frequency for a tubular member.

        Uses Euler-Bernoulli beam theory:
        f_n = (λ_n/L)² / (2π) * sqrt(EI / (m + m_a))

        For tension-controlled (risers):
        f_n = (n / 2L) * sqrt(T / (m + m_a))

        Args:
            member: Tubular member properties
            mode: Mode number (1 = fundamental, 2 = second, etc.)
            include_added_mass: Include fluid added mass effect

        Returns:
            NaturalFrequencyResult with frequency and properties
        """
        if isinstance(mode, (bool, np.timedelta64)) or not isinstance(mode, (int, np.integer)):
            raise ValueError("Mode number must be an integer")
        mode = int(mode)
        if mode < 1 or mode > 6:
            raise ValueError("Mode number must be between 1 and 6")

        require_positive("Length", member.length)
        validate_section(member)
        require_positive("Material density", member.material.density)
        require_positive("Effective length factor", member.effective_length_factor)
        if include_added_mass:
            require_positive("Fluid density", self.fluid.density)
            require_nonnegative("Added mass coefficient", self.fluid.added_mass_coefficient)

        boundary = canonical_boundary_condition(member.boundary_condition)
        # Tension-controlled (riser with axial tension)
        if boundary == BoundaryCondition.TENSION_CONTROLLED:
            if member.top_tension is None:
                raise ValueError("top_tension must be specified for tension-controlled member")
            require_positive("top_tension", member.top_tension)
            return self._frequency_tension_controlled(member, mode, include_added_mass)

        # Standard beam vibration
        eigenvalues = self.EIGENVALUES.get(boundary)
        if eigenvalues is None:
            raise ValueError(f"Unsupported boundary condition: {member.boundary_condition}")
        return self._frequency_beam_vibration(member, mode, include_added_mass, eigenvalues[mode - 1])

    def _frequency_beam_vibration(
        self,
        member: TubularMember,
        mode: int,
        include_added_mass: bool,
        lambda_n: float,
    ) -> NaturalFrequencyResult:
        """Calculate frequency using beam vibration equations."""

        L_eff = beam_modal_length(member)

        # Material properties
        E = member.material.youngs_modulus_pa
        I = member.second_moment_of_area

        # Mass per unit length
        m_struct = member.mass_per_length

        # Added mass from fluid
        if include_added_mass:
            # Added mass: m_a = ρ_fluid * C_a * π * D² / 4
            D = member.outer_diameter
            m_added = (
                self.fluid.density *
                self.fluid.added_mass_coefficient *
                np.pi * D**2 / 4
            )
            m_total = m_struct + m_added
            mass_ratio = m_total / m_struct
        else:
            m_total = m_struct
            mass_ratio = 1.0

        # Natural frequency (Hz)
        # f_n = (λ_n / L)² / (2π) * sqrt(EI / m_total)
        omega_n = (lambda_n / L_eff)**2 * np.sqrt(E * I / m_total)
        f_n = omega_n / (2 * np.pi)

        require_positive("Natural frequency", f_n)
        # Period
        T_n = 1 / f_n

        # Oscillatory component has wavenumber lambda_n / L_eff.
        wavelength = 2 * np.pi * L_eff / lambda_n

        return NaturalFrequencyResult(
            member_name=member.name,
            mode_number=mode,
            frequency=f_n,
            period=T_n,
            angular_frequency=omega_n,
            wavelength=wavelength,
            boundary_condition=member.boundary_condition.value,
            includes_added_mass=include_added_mass,
            effective_mass_ratio=mass_ratio
        )

    def _frequency_tension_controlled(
        self,
        member: TubularMember,
        mode: int,
        include_added_mass: bool
    ) -> NaturalFrequencyResult:
        """
        Calculate frequency for tension-controlled member (riser).

        For a string under tension: f_n = (n / 2L) * sqrt(T / m)
        """
        L = member.length
        T = member.top_tension  # type: ignore

        # Mass per unit length
        m_struct = member.mass_per_length

        # Added mass
        if include_added_mass:
            D = member.outer_diameter
            m_added = (
                self.fluid.density *
                self.fluid.added_mass_coefficient *
                np.pi * D**2 / 4
            )
            m_total = m_struct + m_added
            mass_ratio = m_total / m_struct
        else:
            m_total = m_struct
            mass_ratio = 1.0

        # Natural frequency
        # f_n = (n / 2L) * sqrt(T / m_total)
        f_n = (mode / (2 * L)) * np.sqrt(T / m_total)

        # Angular frequency
        omega_n = 2 * np.pi * f_n

        require_positive("Natural frequency", f_n)
        # Period
        T_n = 1 / f_n

        # Wavelength
        wavelength = 2 * L / mode

        return NaturalFrequencyResult(
            member_name=member.name,
            mode_number=mode,
            frequency=f_n,
            period=T_n,
            angular_frequency=omega_n,
            wavelength=wavelength,
            boundary_condition="tension-controlled",
            includes_added_mass=include_added_mass,
            effective_mass_ratio=mass_ratio
        )

    def calculate_multiple_modes(
        self,
        member: TubularMember,
        n_modes: int = 5,
        include_added_mass: bool = True
    ) -> List[NaturalFrequencyResult]:
        """
        Calculate natural frequencies for multiple modes.

        Args:
            member: Tubular member
            n_modes: Number of modes to calculate
            include_added_mass: Include added mass effect

        Returns:
            List of NaturalFrequencyResult for each mode
        """
        results = []
        for mode in range(1, n_modes + 1):
            result = self.calculate_natural_frequency(
                member,
                mode=mode,
                include_added_mass=include_added_mass
            )
            results.append(result)

        return results

    def calculate_effective_tension(
        self,
        top_tension: float,
        member: TubularMember,
        depth: float,
        include_weight: bool = True
    ) -> float:
        """
        Calculate effective tension at given depth along riser.

        T_eff(z) = T_top - w_eff * z

        Args:
            top_tension: Tension at top (N)
            member: Tubular member properties
            depth: Depth below top (m, positive down)
            include_weight: Include weight in water

        Returns:
            Effective tension (N)

        Raises:
            ValueError: top_tension is not finite, or depth is not finite
                and within [0, member.length].
        """
        if not math.isfinite(top_tension):
            raise ValueError('top_tension must be finite')
        if not math.isfinite(depth) or not 0.0 <= depth <= member.length:
            raise ValueError(
                f'depth must be finite and within [0, {member.length}] m'
            )
        if not include_weight:
            return top_tension

        # Weight per unit length in water
        # w = (ρ_steel * A_steel - ρ_water * A_displaced) * g
        A_steel = member.cross_sectional_area
        D_outer = member.outer_diameter
        A_displaced = np.pi * D_outer**2 / 4

        w_eff = (
            member.material.density * A_steel -
            self.fluid.density * A_displaced
        ) * self.g

        # Effective tension decreases with depth
        T_eff = top_tension - w_eff * depth

        return T_eff

    def check_stability(
        self,
        member: TubularMember,
        min_tension: float = 0.0
    ) -> bool:
        """
        Check if member has positive tension throughout (for risers).

        Args:
            member: Tubular member
            min_tension: Minimum required tension (N)

        Returns:
            True if tension is positive throughout

        Accepted inputs, tension-controlled members only: min_tension a finite
        real >= 0 N; top_tension a finite real N (None returns False); length,
        outer diameter, material density and fluid density finite and > 0;
        wall thickness finite, > 0 and below the radius. Booleans, NaN,
        infinities, complex, timedelta and text raise. Both endpoint tensions
        must be finite before the check can pass.
        """
        boundary = canonical_boundary_condition(member.boundary_condition)
        if boundary is None:
            raise ValueError(f"Unsupported boundary condition: {member.boundary_condition}")
        if boundary != BoundaryCondition.TENSION_CONTROLLED:
            return True

        min_tension = _v.non_negative("min_tension", min_tension)
        if member.top_tension is None:
            return False
        top = _v.finite("top_tension", member.top_tension)
        _v.positive("Length", member.length)
        diameter = _v.positive("Diameter", member.outer_diameter)
        wall = _v.positive("Wall thickness", member.wall_thickness)
        if wall >= diameter / 2:
            raise ValueError("Wall thickness must be less than the radius")
        _v.positive("Material density", member.material.density)
        _v.positive("Fluid density", self.fluid.density)

        # With uniform submerged weight either endpoint can govern.
        # min() would drop a NaN, so both endpoints must be finite first.
        T_bottom = _v.finite("bottom tension", self.calculate_effective_tension(
            top,
            member,
            depth=member.length
        ))

        return within_limit(min_tension, min(top, T_bottom))
