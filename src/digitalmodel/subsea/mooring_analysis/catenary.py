#!/usr/bin/env python3
"""
ABOUTME: Catenary analysis for mooring lines including geometry calculations,
tension distribution, and horizontal/vertical stiffness per DNV-OS-E301.
"""

import numpy as np
from typing import Dict, Optional
import logging

from .models import (
    MooringLineProperties,
    CatenaryResult,
    StiffnessResult
)

logger = logging.getLogger(__name__)


def _grounded_reach_derivative(r: float) -> float:
    """Return D(r) = acosh(1 + r) - 2r/sqrt(r² + 2r) for r = z/a > 0.

    D is dX/da at fixed z and L for the grounded catenary reach
    X = L - s + a*acosh(1 + z/a). The two terms agree to leading order
    sqrt(2r), so small r uses the series
    D = sqrt(2r)*r*(1/6 - 3r/40 + 15r²/448 - 35r³/2304 + O(r⁴)).
    """
    if r <= 1e-3:
        return np.sqrt(2 * r) * r * (
            1 / 6 - 3 * r / 40 + 15 * r**2 / 448 - 35 * r**3 / 2304
        )
    # acosh(1 + r) = 2*asinh(sqrt(r/2)) avoids rounding 1 + r.
    return 2 * np.arcsinh(np.sqrt(r / 2)) - 2 * r / np.sqrt(r * (r + 2))


class CatenaryAnalyzer:
    """
    Analyze catenary mooring line geometry and tensions.

    Implements analytical catenary equations for suspended mooring lines.
    Assumes catenary shape with uniform weight per unit length.
    """

    def __init__(self, water_depth: float):
        """
        Initialize catenary analyzer.

        Args:
            water_depth: Water depth in meters
        """
        self.water_depth = water_depth
        self.g = 9.81  # Gravity acceleration (m/s²)

    def solve_catenary(
        self,
        line: MooringLineProperties,
        horizontal_tension: float,
        vertical_height: Optional[float] = None
    ) -> CatenaryResult:
        """
        Solve catenary equations for mooring line.

        Uses analytical catenary equations to determine line geometry and tension
        distribution. The catenary equation relates the horizontal tension H,
        line weight w, and geometry.

        Assumes a uniform, inextensible, positively weighted line starting at
        a horizontal touchdown tangent, with sufficient length for the span.
        This is not a general solution for two fully suspended endpoints.

        Args:
            line: Mooring line properties
            horizontal_tension: Horizontal tension component (kN)
            vertical_height: Vertical span (m). If None, uses water_depth.

        Returns:
            CatenaryResult with geometry and tensions

        Raises:
            ValueError: If tension or weight is invalid or the suspended arc exceeds line length.
        """
        if horizontal_tension <= 0:
            raise ValueError("Horizontal tension must be positive")

        # Line weight per unit length in water (kN/m)
        w = line.weight_water * self.g / 1000.0

        if w < 0:
            raise ValueError("Touchdown catenary requires positive submerged weight")

        if abs(w) < 1e-6:
            raise ValueError("Line weight too close to zero for catenary analysis")

        # Catenary parameter a = H/w (m)
        H = horizontal_tension
        a = H / w

        # Vertical height (default to water depth)
        z = vertical_height if vertical_height is not None else self.water_depth

        # General Physics I: Classical Mechanics, section 19.3, The Catenary
        # (2024 web edition), https://phys.libretexts.org/@go/page/92208:
        # z=a*(cosh(x/a)-1), s=a*sinh(x/a). Eliminating x gives
        # s²=z²+2az; z is a vertical span, never the horizontal argument.
        s = np.sqrt(z * (z + 2 * a))
        x = a * np.arccosh(1 + z / a)

        # Tension at fairlead (top of catenary)
        # T = sqrt(H² + (w*s)²)
        T_fairlead = np.sqrt(H**2 + (w * s)**2)

        # Tension at touchdown point (vertical component = 0)
        T_touchdown = H

        # Angle at fairlead (degrees)
        # tan(θ) = w*s / H
        angle_fairlead = np.degrees(np.arctan2(w * s, H))

        # Grounded length (line lying on seabed)
        if line.length < s:
            raise ValueError(f"line length {line.length} m is shorter than the suspended arc {s} m")
        grounded_length = line.length - s

        return CatenaryResult(
            horizontal_tension=H,
            fairlead_tension=T_fairlead,
            touchdown_tension=T_touchdown,
            arc_length=s,
            horizontal_distance=x,
            fairlead_angle=angle_fairlead,
            catenary_parameter=a,
            grounded_length=grounded_length,
            vertical_height=z
        )

    def solve_for_horizontal_tension(
        self,
        line: MooringLineProperties,
        target_fairlead_tension: float,
        vertical_height: Optional[float] = None,
        max_iterations: int = 100,
        tolerance: float = 0.01
    ) -> CatenaryResult:
        """
        Solve for horizontal tension given target fairlead tension.

        Uses iterative Newton-Raphson method to find H that produces
        the desired fairlead tension.

        Args:
            line: Mooring line properties
            target_fairlead_tension: Desired tension at fairlead (kN)
            vertical_height: Vertical span (m). If None, uses water_depth.
            max_iterations: Maximum iterations for convergence
            tolerance: Convergence tolerance (kN)

        Returns:
            CatenaryResult with converged solution

        Raises:
            RuntimeError: If solution doesn't converge
        """
        z = vertical_height if vertical_height is not None else self.water_depth
        w = line.weight_water * self.g / 1000.0
        # Start at the analytical solution (LibreTexts §19.3). An arbitrary
        # trial tension can require more line than the actual solution.
        H = target_fairlead_tension - w * z

        for iteration in range(max_iterations):
            # Calculate fairlead tension with current H
            result = self.solve_catenary(line, H, z)
            T_current = result.fairlead_tension

            # Check convergence
            error = T_current - target_fairlead_tension
            if abs(error) < tolerance:
                logger.debug(f"Converged in {iteration + 1} iterations")
                return result

            # Section 19.3 cited in solve_catenary: s²=z²+2Hz/w gives
            # T²=H²+(ws)²=(H+wz)². At fixed z and w, dT/dH=1.
            H -= error

            # Ensure H stays positive
            H = max(0.1, H)

        raise RuntimeError(
            f"Failed to converge after {max_iterations} iterations. "
            f"Last error: {error:.2f} kN"
        )

    def calculate_stiffness(
        self,
        line: MooringLineProperties,
        catenary_result: CatenaryResult
    ) -> StiffnessResult:
        """
        Calculate horizontal and vertical stiffness of mooring line.

        Horizontal stiffness combines geometric and elastic components in
        series. Vertical stiffness is the exact inextensible dV/dz at fixed
        anchor reach and total line length; it excludes elastic coupling.
        Both derivatives assume a grounded line, including the lift-off limit.
        A relative arc-length allowance of 1e-12 covers roundoff at lift-off.

        Args:
            line: Line properties
            catenary_result: Result from solve_catenary

        Returns:
            StiffnessResult with stiffness components

        Raises:
            ValueError: If the grounded configuration is outside its domain,
                including an unset or nonpositive line length, or a suspended
                arc longer than the total line beyond the rounding allowance.
        """
        w = line.weight_water * self.g / 1000.0
        a = catenary_result.catenary_parameter
        s = catenary_result.arc_length
        z = catenary_result.vertical_height

        if w <= 0:
            raise ValueError("Touchdown catenary requires positive submerged weight")
        if not (z > 0 and a > 0 and s > 0):
            raise ValueError(
                "Geometric stiffness requires a positive vertical span, "
                "catenary parameter and suspended length"
            )

        if not line.length > 0:
            raise ValueError(
                "Line length is not set: specify a positive total line length"
            )

        if s > line.length * (1 + 1e-12):
            raise ValueError(
                "Grounded stiffness is undefined: suspended arc exceeds line length"
            )

        # Geometric stiffness of the grounded line at fixed rise z and total
        # length L. Section 19.3 cited in solve_catenary gives the reach from
        # the anchor X = L - s + a*acosh(1 + z/a) with s = sqrt(z*(z + 2a)),
        # so dX/da = acosh(1 + z/a) - 2z/s and, with H = w*a,
        #   k_geom = dH/dX = w / [acosh(1 + z/a) - 2z/s].
        # z is the vertical span; the horizontal coordinate never enters as z.
        k_geom = w / _grounded_reach_derivative(z / a)

        # Elastic stiffness (due to material stretch)
        # k_elastic = EA / s
        k_elastic = line.ea / s if s > 0 else 0.0

        # Combined horizontal stiffness (series combination)
        # 1/k_total = 1/k_geom + 1/k_elastic
        if k_geom > 0 and k_elastic > 0:
            k_horizontal = 1 / (1/k_geom + 1/k_elastic)
        elif k_geom > 0:
            k_horizontal = k_geom
        else:
            k_horizontal = 0.0

        # At fixed anchor reach X and length L, dX/dz = -z/s at fixed a,
        # hence da/dz = z/(s*D), where D = dX/da. Differentiating V = w*s
        # gives dV/dz = w*(z+a)/s + (w/D)*(z/s)**2. This is inextensible;
        # the series-combined horizontal stiffness does not enter here.
        k_vertical = w * (z + a) / s + k_geom * (z / s)**2

        return StiffnessResult(
            horizontal_stiffness=k_horizontal,
            vertical_stiffness=k_vertical,
            geometric_stiffness=k_geom,
            elastic_stiffness=k_elastic
        )

    def check_touchdown(
        self,
        line: MooringLineProperties,
        horizontal_distance: float
    ) -> Dict:
        """
        Check if line touches down on seabed for given horizontal distance.

        The vertical span is the analyzer's water depth; this method has no
        vertical_height override. The touchdown limit is
        lift-off, where the whole line is suspended (s = L).

        Args:
            line: Line properties
            horizontal_distance: Horizontal anchor-to-fairlead separation (m)

        Returns:
            Dictionary with touchdown status, the lift-off horizontal tension
            ('liftoff_horizontal_tension'; deprecated 'min_horizontal_tension' carries the
            same value for compatibility and is the largest H that keeps
            touchdown) and the maximum reach with touchdown.

        Raises:
            ValueError: If the line is buoyant or not longer than the span,
                or the horizontal distance is negative.
        """
        w = line.weight_water * self.g / 1000.0
        z = self.water_depth
        L = line.length

        if horizontal_distance < 0:
            raise ValueError("Horizontal distance must be non-negative")
        if w <= 0:
            raise ValueError("Touchdown catenary requires positive submerged weight")
        if not z > 0:
            raise ValueError("Touchdown check requires a positive water depth")
        if not L > z:
            raise ValueError(
                f"Line length {L:.3f} m does not exceed the vertical span "
                f"{z:.3f} m; no grounded configuration exists"
            )

        # Section 19.3 cited in solve_catenary: s² = z² + 2az. At lift-off
        # s = L, so a = (L² - z²)/(2z) and the reach is x = a*acosh(1 + z/a).
        # Any smaller reach leaves line on the seabed.
        a_critical = (L**2 - z**2) / (2 * z)
        H_liftoff = a_critical * w
        x_max = a_critical * np.arccosh(1 + z / a_critical)

        has_touchdown = bool(horizontal_distance <= x_max)

        return {
            'has_touchdown': has_touchdown,
            'min_horizontal_tension': H_liftoff,
            'liftoff_horizontal_tension': H_liftoff,
            'max_horizontal_reach': x_max,
            'required_horizontal_distance': horizontal_distance,
            'margin': x_max - horizontal_distance if has_touchdown else None
        }
