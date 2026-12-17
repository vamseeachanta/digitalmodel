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


class LiftOffError(ValueError):
    """The suspended arc exceeds the line: the grounded catenary does not apply."""


def _check_line(line: MooringLineProperties) -> None:
    """Reject nonfinite or negative line inputs (zero length means unspecified)."""
    if not np.isfinite(line.length) or line.length < 0:
        raise ValueError("Line length must be finite and nonnegative")
    if not np.isfinite(line.weight_water):
        raise ValueError("Line submerged weight must be finite")


def _check_height(z: float) -> None:
    """A grounded catenary needs a positive, finite vertical span."""
    if not np.isfinite(z) or z <= 0:
        raise ValueError("Vertical height must be positive and finite")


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
            ValueError: If horizontal tension is too low for catenary solution
        """
        if not np.isfinite(horizontal_tension) or horizontal_tension <= 0:
            # A zero horizontal tension is a vertical line, which has no catenary.
            raise ValueError("Horizontal tension must be positive and finite")
        _check_line(line)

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
        _check_height(z)

        # General Physics I: Classical Mechanics, section 19.3, The Catenary
        # (2024 web edition), https://phys.libretexts.org/@go/page/92208:
        # z=a*(cosh(x/a)-1), s=a*sinh(x/a). Eliminating x gives
        # s²=z²+2az; z is a vertical span, never the horizontal argument.
        s = np.sqrt(z * (z + 2 * a))
        x = a * np.arccosh(1 + z / a)

        # The grounded model needs the suspended arc to fit on the line; a
        # longer arc means the line lifts off the anchor (#4278 item 5).
        # Length 0 marks a library record with the length unspecified.
        if line.length > 0 and s > line.length * (1 + 1e-12):
            raise LiftOffError(
                f"Suspended arc length {s:.3f} m exceeds the available line length "
                f"{line.length:.3f} m; the line lifts off and the grounded catenary "
                "model does not apply"
            )

        # Tension at fairlead (top of catenary)
        # T = sqrt(H² + (w*s)²)
        T_fairlead = np.sqrt(H**2 + (w * s)**2)

        # Tension at touchdown point (vertical component = 0)
        T_touchdown = H

        # Angle at fairlead (degrees)
        # tan(θ) = w*s / H
        angle_fairlead = np.degrees(np.arctan2(w * s, H))

        # Grounded length (line lying on seabed)
        grounded_length = max(0.0, line.length - s)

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
        if not np.isfinite(target_fairlead_tension):
            raise ValueError("Target fairlead tension must be finite")
        _check_line(line)
        _check_height(z)
        w = line.weight_water * self.g / 1000.0

        # Section 19.3 cited in solve_catenary: in the grounded model
        # T_top = H + w*z exactly, so H follows directly; any positive H is
        # admissible (no lower clamp).
        H = target_fairlead_tension - w * z
        if H > 0:
            return self.solve_catenary(line, H, z)
        if w > 0:
            raise ValueError(
                f"Target fairlead tension {target_fairlead_tension:.3f} kN does not "
                f"exceed the suspended weight w*z = {w * z:.3f} kN; no positive "
                "horizontal tension exists in the grounded model"
            )
        H = 0.8 * target_fairlead_tension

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

        Stiffness includes both geometric (catenary shape change) and
        elastic (material stretch) components.

        Args:
            line: Line properties
            catenary_result: Result from solve_catenary

        Returns:
            StiffnessResult with stiffness components
        """
        H = catenary_result.horizontal_tension
        w = line.weight_water * self.g / 1000.0
        a = catenary_result.catenary_parameter
        s = catenary_result.arc_length
        z = catenary_result.vertical_height
        _check_line(line)
        _check_height(z)
        if w <= 0:
            raise ValueError("Touchdown catenary requires positive submerged weight")
        if not np.all(np.isfinite([H, a, s, line.ea, catenary_result.fairlead_angle])):
            raise ValueError("Catenary stiffness inputs must be finite")
        if a <= 0 or s <= 0:
            raise ValueError("Catenary parameter and suspended arc length must be positive")

        # Geometric stiffness (due to catenary shape change). At fixed rise z
        # and total length L the grounded reach is X = L - s + a*acosh(1 + z/a)
        # with s = sqrt(z*(z + 2a)) and a = H/w, so
        #   dH/dX = w / [acosh(1 + z/a) - 2z/s]
        # (the same grounded reach equation as marine_ops/fowt_quasi_static/mooring.py).
        r = z / a
        if r <= 1e-3:
            # D(0) = 0 and D'(r) = sqrt(r)/(2+r)^(3/2). Integrating its
            # expansion avoids subtracting two nearly equal terms of order sqrt(r).
            denom = r * np.sqrt(r / 2) / 3 * (1 - 9 * r / 20 + 45 * r**2 / 224)
        else:
            # acosh(1+r) = 2 asinh(sqrt(r/2)) without rounding 1+r.
            denom = 2 * np.arcsinh(np.sqrt(r / 2)) - 2 * z / s
        k_geom = w / denom

        # Elastic stiffness (due to material stretch)
        # k_elastic = EA / s
        k_elastic = line.ea / s

        # Combined horizontal stiffness (series combination)
        # 1/k_total = 1/k_geom + 1/k_elastic
        if k_geom > 0 and k_elastic > 0:
            k_horizontal = 1 / (1/k_geom + 1/k_elastic)
        elif k_geom > 0:
            k_horizontal = k_geom
        else:
            k_horizontal = 0.0

        # At fixed reach, X_z = -z/s and X_a = denom give da/dz = z/(s*denom).
        # Differentiate V = w*s using s_z = (z+a)/s and s_a = z/s.
        k_vertical = w * ((z + a) / s) + k_geom * (z / s)**2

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

        Args:
            line: Line properties
            horizontal_distance: Horizontal separation (m)

        Returns:
            Dictionary with touchdown status and minimum tension required
        """
        w = line.weight_water * self.g / 1000.0
        z = self.water_depth

        # Lift-off boundary (section 19.3 cited in solve_catenary): at lift-off
        # the whole line is suspended, s = L, so s^2 = z^2 + 2*a*z gives
        # a = (L^2 - z^2) / (2z), and the reach is x = a*acosh(1 + z/a). Any
        # smaller reach leaves grounded length, so the line touches down.
        _check_line(line)
        _check_height(z)
        if w <= 0:
            raise ValueError("Touchdown catenary requires positive submerged weight")
        if not np.isfinite(horizontal_distance) or horizontal_distance < 0:
            raise ValueError("Horizontal distance must be finite and nonnegative")
        L = line.length
        if L <= z:
            raise ValueError(
                f"Line length {L:.3f} m does not exceed the vertical span {z:.3f} m; "
                "no grounded configuration exists"
            )
        a_critical = (L**2 - z**2) / (2 * z)
        H_liftoff = a_critical * w
        H_min = H_liftoff  # historical key; this is the lift-off threshold
        x_max = a_critical * np.arccosh(1 + z / a_critical)

        has_touchdown = bool(horizontal_distance <= x_max)

        return {
            'has_touchdown': has_touchdown,
            'min_horizontal_tension': H_min,
            'liftoff_horizontal_tension': H_liftoff,
            'max_horizontal_reach': x_max,
            'required_horizontal_distance': horizontal_distance,
            'margin': x_max - horizontal_distance if has_touchdown else None
        }
