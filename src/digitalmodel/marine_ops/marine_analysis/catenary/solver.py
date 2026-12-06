"""
Catenary Solver for Mooring Line Analysis - FINAL CORRECT VERSION

Implements the proper 2D catenary boundary value problem solver.

For a mooring line with:
  - Length L (unstretched)
  - Horizontal span X (anchor to fairlead)
  - Vertical span Y (fairlead elevation above anchor)
  - Weight per length w
  - Axial stiffness EA

Find horizontal tension H such that the catenary:
  1. Passes through anchor at (0, 0)
  2. Passes through fairlead at (X, Y)
  3. Has unstretched length L; for finite EA, stretch is the integral of
     T/EA over unstretched arclength (NREL/TP-500-41958, Eqs. 2-35a,b)

This solver uses the general catenary formulation where both anchor and fairlead
may be above the catenary's low point.

Author: Digital Model Project
"""

from dataclasses import dataclass
from typing import Optional, Tuple
import numpy as np
from scipy.optimize import brentq


@dataclass
class CatenaryInput:
    """Input parameters for catenary analysis."""
    length: float              # Unstretched line length [m]
    horizontal_span: float     # Horizontal distance [m]
    vertical_span: float       # Vertical distance (+ = fairlead higher) [m]
    weight_per_length: float   # Submerged weight [N/m]
    ea_stiffness: float        # Axial stiffness EA [N]; inf means inextensible
    water_depth: Optional[float] = None
    seabed_friction: float = 0.0


@dataclass
class CatenaryResults:
    """Results from catenary analysis."""
    horizontal_tension: float
    vertical_tension_fairlead: float
    total_tension_fairlead: float
    total_tension_anchor: float
    elongation: float
    touchdown_distance: Optional[float]
    catenary_parameter: float
    shape_x: np.ndarray
    shape_y: np.ndarray
    tension_distribution: np.ndarray
    converged: bool
    iterations: int


class CatenarySolver:
    """
    Catenary solver using general 2D boundary value problem formulation.

    Solves for horizontal tension H and catenary geometry such that
    the line passes through both specified endpoints with correct length.
    """

    def __init__(self, tolerance: float = 1e-6, max_iterations: int = 200):
        """Initialize the catenary solver.

        Args:
            tolerance: Convergence tolerance for the iterative solver.
            max_iterations: Maximum number of Newton-Raphson iterations.
        """
        self.tolerance = tolerance
        self.max_iterations = max_iterations

    def solve(self, params: CatenaryInput) -> CatenaryResults:
        """
        Solve 2D catenary boundary value problem.

        Parameters
        ----------
        params : CatenaryInput
            Catenary input parameters

        Returns
        -------
        results : CatenaryResults
            Complete catenary solution

        Raises
        ------
        ValueError
            If inputs are invalid or solution cannot be found
        """
        # Validate
        if params.length <= 0:
            raise ValueError("Length must be positive")
        if params.horizontal_span <= 0:
            raise ValueError("Horizontal span must be positive")
        if params.weight_per_length <= 0:
            raise ValueError("Weight per length must be positive")
        if params.ea_stiffness <= 0:
            raise ValueError("EA stiffness must be positive")

        straight_dist = np.sqrt(params.horizontal_span**2 + params.vertical_span**2)
        if params.length < straight_dist:
            raise ValueError(f"Length {params.length}m < straight distance {straight_dist:.2f}m")
        if np.isinf(params.ea_stiffness) and params.length == straight_dist:
            raise ValueError(
                "Length must exceed straight distance for an inextensible catenary"
            )

        if np.isfinite(params.ea_stiffness):
            # L is unstretched; stretch follows the tension along the line.
            H_solution, V_anchor, converged, iterations = (
                self._solve_elastic_catenary(params)
            )
            return self._compute_elastic_results(
                params, H_solution, V_anchor, converged, iterations
            )

        # Inextensible: solve for H and signed low-point geometry.
        H_solution, u_anchor, u_fairlead, converged, iterations = (
            self._solve_general_catenary(params)
        )

        # Compute all results
        return self._compute_results(
            params, H_solution, u_anchor, u_fairlead, converged, iterations
        )

    def _solve_general_catenary(
        self, params: CatenaryInput
    ) -> Tuple[float, float, float, bool, int]:
        """
        Solve the general catenary BVP for H and endpoint positions.

        Coordinates are signed distances from the catenary low point. This
        allows the low point to lie left of the anchor, between endpoints, or
        right of the fairlead.

        Midpoint identities reduce the geometry to a one-variable solve in
        ``a = H / w``. Used for inextensible lines only (EA = inf); finite EA
        is solved by ``_solve_elastic_catenary``.

        Returns
        -------
        H : float
            Horizontal tension
        u_anchor : float
            Signed coordinate of the anchor from the low point.
        u_fairlead : float
            Signed coordinate of the fairlead from the low point.
        converged : bool
            Convergence flag
        iterations : int
            Number of iterations
        """
        scale = max(
            params.length,
            params.horizontal_span,
            abs(params.vertical_span),
            1.0
        )
        a_low = max(scale * 1e-3, 1e-9)
        f_low = self._length_error_for_a(a_low, params)
        iterations = 1
        while np.isfinite(f_low) and f_low < 0.0:
            a_low *= 0.5
            f_low = self._length_error_for_a(a_low, params)
            iterations += 1

        a_high = a_low
        f_high = f_low
        for _ in range(max(self.max_iterations, 200)):
            a_high *= 2.0
            f_high = self._length_error_for_a(a_high, params)
            iterations += 1
            if np.isfinite(f_low) and np.isfinite(f_high) and f_low * f_high <= 0:
                break
            a_low = a_high
            f_low = f_high
        else:
            raise ValueError("Failed to bracket catenary solution")

        root, result = brentq(
            lambda a: self._length_error_for_a(a, params),
            a_low,
            a_high,
            xtol=self.tolerance,
            maxiter=self.max_iterations,
            full_output=True
        )

        _, u_anchor, u_fairlead = self._geometry_for_a(root, params)
        H_sol = root * params.weight_per_length
        return (
            H_sol,
            u_anchor,
            u_fairlead,
            result.converged,
            iterations + result.iterations
        )

    def _solve_elastic_catenary(
        self, params: CatenaryInput
    ) -> Tuple[float, float, bool, int]:
        """
        Solve the fully suspended elastic catenary for H and V_anchor.

        Unknowns are H and the signed fairlead vertical component V_f, with
        V_a = V_f - w L on unstretched arclength L (NREL/TP-500-41958, 2007,
        Eqs. 2-35a,b; transcribed in
        tests/fixtures/test_vectors/mooring_risers/mooring_catenary_solver.yaml):

          X = (H/w)[asinh(V_f/H) - asinh(V_a/H)] + H L / EA
          z = (T_f - T_a)/w + (V_a + w L/2) L / EA

        For fixed H the z residual increases monotonically with V_f, so V_f(H)
        is a bracketed root; H then solves the X residual.

        Returns
        -------
        H, V_anchor, converged, iterations
        """
        w = params.weight_per_length
        L = params.length
        EA = params.ea_stiffness
        X = params.horizontal_span
        z = params.vertical_span
        def vf_for_h(H: float) -> float:
            def z_error(Vf: float) -> float:
                Va = Vf - w * L
                return (
                    (np.hypot(H, Vf) - np.hypot(H, Va)) / w
                    + (Va + 0.5 * w * L) * L / EA
                    - z
                )

            step = max(w * L, H, 1.0)
            lo, hi = -step, step
            for _ in range(200):
                if z_error(lo) <= 0.0:
                    break
                lo -= step
                step *= 2.0
            step = max(w * L, H, 1.0)
            for _ in range(200):
                if z_error(hi) >= 0.0:
                    break
                hi += step
                step *= 2.0
            return brentq(
                z_error, lo, hi, xtol=1e-12 * max(w * L, H, 1.0),
                rtol=4.0 * np.finfo(float).eps, maxiter=500,
            )

        def x_error(H: float) -> float:
            Vf = vf_for_h(H)
            Va = Vf - w * L
            return (
                (H / w) * (np.arcsinh(Vf / H) - np.arcsinh(Va / H))
                + H * L / EA
                - X
            )

        # Bracket H outward from the inextensible estimate; iterations count
        # outer (H) evaluations only.
        iterations = 0
        try:
            H_guess = self._solve_general_catenary(params)[0]
        except (ValueError, RuntimeError):
            H_guess = max(w * L, 1.0)
        H_low = H_high = H_guess
        while x_error(H_low) > 0.0 and H_low > 1e-300:
            H_low *= 0.5
            iterations += 1
        for _ in range(max(self.max_iterations, 200)):
            iterations += 1
            if x_error(H_high) >= 0.0:
                break
            H_low = H_high
            H_high *= 2.0
        else:
            raise ValueError("Failed to bracket elastic catenary solution")

        H_sol, result = brentq(
            x_error, H_low, H_high,
            # Bounded by self.tolerance on a = H/w; tightened to round-off,
            # which costs a few extra iterations near the root.
            xtol=min(self.tolerance * w, 1e-12 * H_guess),
            rtol=4.0 * np.finfo(float).eps,
            maxiter=max(self.max_iterations, 200), full_output=True,
        )
        Vf = vf_for_h(H_sol)
        Va = Vf - w * L
        scale = max(abs(X), abs(z), L, 1.0)
        residual_ok = (
            abs(x_error(H_sol)) <= 1e-6 * scale
        )
        return (
            H_sol, Va, bool(result.converged and residual_ok),
            iterations + result.iterations,
        )

    def _compute_elastic_results(
        self,
        params: CatenaryInput,
        H: float,
        V_anchor: float,
        converged: bool,
        iterations: int,
    ) -> CatenaryResults:
        """Results for a finite-EA line, parameterised by unstretched arclength."""
        w = params.weight_per_length
        L = params.length
        EA = params.ea_stiffness
        a = H / w
        V_fairlead = V_anchor + w * L
        T_anchor = np.hypot(H, V_anchor)
        T_fairlead = np.hypot(H, V_fairlead)

        # Elongation = (1/EA) * integral of T over unstretched length.
        elongation = (
            V_fairlead * T_fairlead
            - V_anchor * T_anchor
            + H**2 * (np.arcsinh(V_fairlead / H) - np.arcsinh(V_anchor / H))
        ) / (2.0 * w * EA)

        u_anchor = a * np.arcsinh(V_anchor / H)
        u_fairlead = a * np.arcsinh(V_fairlead / H)

        def x_at(s):
            V = V_anchor + w * s
            return a * (np.arcsinh(V / H) - np.arcsinh(V_anchor / H)) + H * s / EA

        def y_at(s):
            V = V_anchor + w * s
            return (np.hypot(H, V) - T_anchor) / w + (V_anchor * s + 0.5 * w * s**2) / EA

        # Touchdown: horizontal distance from the anchor to the first point
        # where the elastic line reaches water_depth above the anchor (same
        # criterion as the inextensible path). y(s) is convex with its minimum
        # where V = 0, and x(s) increases with s.
        touchdown = None
        if params.water_depth is not None:
            depth = params.water_depth
            tol = 1e-9 * max(L, abs(params.vertical_span), 1.0)
            s_low = min(max(-V_anchor / w, 0.0), L)
            for s_a, s_b in ((0.0, s_low), (s_low, L)):
                if s_b <= s_a:
                    continue
                g_a, g_b = y_at(s_a) - depth, y_at(s_b) - depth
                if g_a * g_b <= 0.0:
                    s_td = brentq(lambda s: y_at(s) - depth, s_a, s_b,
                                  xtol=1e-12 * L)
                    touchdown = x_at(s_td)
                    break
                if abs(g_b) <= tol:
                    touchdown = x_at(s_b)
                    break

        # Sample uniformly in the low-point coordinate, as the inextensible
        # path does, then map each sample to unstretched arclength s.
        u = np.linspace(u_anchor, u_fairlead, 100)
        V = H * np.sinh(u / a)
        V[0], V[-1] = V_anchor, V_fairlead
        s = (V - V_anchor) / w
        x =a * (np.arcsinh(V / H) - np.arcsinh(V_anchor / H)) + H * s / EA
        y = (np.hypot(H, V) - T_anchor) / w + (V_anchor * s + 0.5 * w * s**2) / EA

        return CatenaryResults(
            horizontal_tension=H,
            vertical_tension_fairlead=V_fairlead,
            total_tension_fairlead=T_fairlead,
            total_tension_anchor=T_anchor,
            elongation=elongation,
            touchdown_distance=touchdown,
            catenary_parameter=a,
            shape_x=x,
            shape_y=y,
            tension_distribution=np.hypot(H, V),
            converged=converged,
            iterations=iterations,
        )

    def _length_error_for_a(self, a: float, params: CatenaryInput) -> float:
        """Return length error for a catenary parameter."""
        arc_length, _, _ = self._geometry_for_a(a, params)
        if not np.isfinite(arc_length):
            return np.inf

        horizontal_tension = a * params.weight_per_length
        elongation = horizontal_tension * params.length / params.ea_stiffness
        return arc_length + elongation - params.length

    def _geometry_for_a(
        self, a: float, params: CatenaryInput
    ) -> Tuple[float, float, float]:
        """Return arc length and signed endpoint coordinates for ``a``."""
        half_span_over_a = params.horizontal_span / (2.0 * a)
        if half_span_over_a > 350.0:
            return np.inf, -np.inf, np.inf

        sinh_half_span = np.sinh(half_span_over_a)
        midpoint_sinh = params.vertical_span / (2.0 * a * sinh_half_span)
        midpoint = np.arcsinh(midpoint_sinh)
        midpoint_cosh = np.sqrt(1.0 + midpoint_sinh**2)

        arc_length = 2.0 * a * midpoint_cosh * sinh_half_span
        u_anchor = a * (midpoint - half_span_over_a)
        u_fairlead = a * (midpoint + half_span_over_a)
        return arc_length, u_anchor, u_fairlead

    def _solve_simplified(self, params: CatenaryInput) -> Tuple[float, bool, int]:
        """
        Simplified solver assuming low point at anchor.

        For catenary with low point at anchor (0,0):
          y(x) = a*(cosh(x/a) - 1)
          s(x) = a*sinh(x/a)

        Solve for H such that arc length + elongation = L.

        This may NOT satisfy the vertical span constraint exactly.
        """

        def length_error(H):
            """Compute arc length error for a given horizontal tension.

            Args:
                H: Horizontal tension [N or consistent force unit].

            Returns:
                Difference between computed arc length (with elongation)
                and the specified line length.
            """
            if H <= 0:
                return 1e10

            a = H / params.weight_per_length
            x_a = params.horizontal_span / a

            if x_a > 700:  # Avoid overflow
                return 1e10

            s = a * np.sinh(x_a)
            elong = H * params.length / params.ea_stiffness

            return (s + elong) - params.length

        # Bounds for H
        H_min = 100.0
        H_max = params.weight_per_length * params.length * 100

        try:
            H_sol = brentq(
                length_error,
                H_min,
                H_max,
                xtol=self.tolerance,
                maxiter=self.max_iterations
            )
            return H_sol, True, 0

        except (ValueError, RuntimeError) as e:
            raise ValueError(f"Failed to solve catenary: {e}")

    def _compute_results(
        self,
        params: CatenaryInput,
        H: float,
        u_anchor: float,
        u_fairlead: float,
        converged: bool,
        iterations: int
    ) -> CatenaryResults:
        """Compute all catenary results from solved H."""

        a = H / params.weight_per_length

        # Endpoint tensions from signed low-point coordinates.
        V_fairlead = H * np.sinh(u_fairlead / a)
        V_anchor = H * np.sinh(u_anchor / a)
        T_fairlead = np.sqrt(H**2 + V_fairlead**2)
        T_anchor = np.sqrt(H**2 + V_anchor**2)

        # Elongation
        elongation = H * params.length / params.ea_stiffness

        # Touchdown
        touchdown = None
        if params.water_depth is not None:
            target = params.water_depth / a + np.cosh(u_anchor / a)
            if target >= 1.0:
                root = a * np.arccosh(target)
                candidates = []
                for u_touchdown in (-root, root):
                    if u_anchor <= u_touchdown <= u_fairlead:
                        candidates.append(u_touchdown - u_anchor)
                touchdown = min(candidates) if candidates else None

        # Line shape
        n_points = 100
        u = np.linspace(u_anchor, u_fairlead, n_points)
        x = u - u_anchor
        y = a * (np.cosh(u / a) - np.cosh(u_anchor / a))

        # Tension distribution
        vertical_tension = H * np.sinh(u / a)
        tension_dist = np.sqrt(H**2 + vertical_tension**2)

        return CatenaryResults(
            horizontal_tension=H,
            vertical_tension_fairlead=V_fairlead,
            total_tension_fairlead=T_fairlead,
            total_tension_anchor=T_anchor,
            elongation=elongation,
            touchdown_distance=touchdown,
            catenary_parameter=a,
            shape_x=x,
            shape_y=y,
            tension_distribution=tension_dist,
            converged=converged,
            iterations=iterations
        )
