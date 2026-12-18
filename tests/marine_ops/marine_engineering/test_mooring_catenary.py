"""
Test suite for mooring catenary solver validation.

Validates Python implementation against Excel "Poly Mooring" sheet
reference calculations with 695 array formulas.

Test Coverage:
- Catenary solver convergence
- Horizontal tension accuracy (±1% tolerance vs Excel)
- Elongation calculations
- Tension distribution along line
- Edge cases (shallow/steep lines)
"""

import pytest
import numpy as np
from dataclasses import dataclass
from typing import Optional, Tuple
from scipy.optimize import newton, brentq


# ============================================================================
# CATENARY SOLVER IMPLEMENTATION (FROM SPECIFICATION)
# ============================================================================

@dataclass
class CatenaryInput:
    """Input parameters for catenary analysis."""
    length: float              # Unstretched line length [m]
    horizontal_span: float     # Horizontal distance [m]
    vertical_span: float       # Vertical distance (+ down) [m]
    weight_per_length: float   # Submerged weight [N/m]
    ea_stiffness: float        # Axial stiffness EA [N]
    water_depth: Optional[float] = None  # Optional for touchdown analysis [m]
    seabed_friction: float = 0.0  # Seabed friction coefficient [-]


@dataclass
class CatenaryResults:
    """Results from catenary analysis."""
    horizontal_tension: float       # H at anchor [N]
    vertical_tension_fairlead: float  # V at fairlead [N]
    total_tension_fairlead: float    # T at fairlead [N]
    total_tension_anchor: float      # T at anchor [N]
    elongation: float                # Elastic stretch [m]
    touchdown_distance: Optional[float]  # Distance to touchdown [m]
    catenary_parameter: float        # a = H/w [m]
    shape_x: np.ndarray             # Line shape coordinates
    shape_y: np.ndarray
    tension_distribution: np.ndarray  # Tension along line
    converged: bool                  # Solver convergence flag
    iterations: int                  # Solver iteration count


class CatenarySolver:
    """
    Advanced catenary solver for mooring line analysis.

    Implements analytical catenary equations with numerical
    iteration for boundary value problems. Handles elastic
    elongation and multi-segment lines.
    """

    def __init__(self, tolerance: float = 1e-6, max_iterations: int = 100):
        """
        Initialize catenary solver.

        Parameters
        ----------
        tolerance : float
            Convergence tolerance for length error [m]
        max_iterations : int
            Maximum iterations for Newton-Raphson solver
        """
        self.tolerance = tolerance
        self.max_iterations = max_iterations
        self.gravity = 9.8065  # m/s²

    def solve(self, params: CatenaryInput) -> CatenaryResults:
        """
        Solve catenary boundary value problem.

        Finds horizontal tension H that satisfies length constraint
        using Newton-Raphson iteration.

        Parameters
        ----------
        params : CatenaryInput
            Catenary input parameters

        Returns
        -------
        results : CatenaryResults
            Complete catenary solution
        """
        # Define length error function
        def length_error(H: float) -> float:
            """Difference between calculated and target length."""
            a = H / params.weight_per_length

            # Arc length from catenary equation
            s = a * np.sinh(params.horizontal_span / a)

            # Elastic elongation
            elongation = H * params.length / params.ea_stiffness

            # Total length error
            return (s + elongation) - params.length

        # Define derivative for Newton-Raphson (improves convergence)
        def length_error_derivative(H: float) -> float:
            """Derivative of length error w.r.t. H."""
            a = H / params.weight_per_length
            x = params.horizontal_span

            # d(arc_length)/dH
            ds_dH = (x / params.weight_per_length) * (
                np.cosh(x/a) - (x/(2*a)) * np.sinh(x/a)
            )

            # d(elongation)/dH
            de_dH = params.length / params.ea_stiffness

            return ds_dH + de_dH

        # Initial guess for horizontal tension
        # Use simple estimation: H ≈ w * X_span / 2
        H_initial = params.weight_per_length * params.horizontal_span / 2

        # Solve using Newton-Raphson
        converged = False
        iterations = 0

        try:
            H_solution = newton(
                length_error,
                x0=H_initial,
                fprime=length_error_derivative,
                tol=self.tolerance,
                maxiter=self.max_iterations,
                full_output=False
            )
            converged = True

        except RuntimeError:
            # Fallback to Brent's method if Newton fails
            # Brent's method is more robust but slower
            H_min = 1.0  # Minimum realistic tension
            H_max = params.length * params.weight_per_length * 10

            H_solution, result = brentq(
                length_error,
                a=H_min,
                b=H_max,
                xtol=self.tolerance,
                maxiter=self.max_iterations,
                full_output=True
            )
            converged = result.converged
            iterations = result.iterations

        # Calculate all results from solution
        return self._compute_results(params, H_solution, converged, iterations)

    def _compute_results(
        self,
        params: CatenaryInput,
        H: float,
        converged: bool,
        iterations: int
    ) -> CatenaryResults:
        """Compute all catenary results from horizontal tension."""

        # Catenary parameter
        a = H / params.weight_per_length

        # Vertical tension at fairlead
        V_fairlead = H * np.tanh(params.horizontal_span / a)

        # Total tension at fairlead
        T_fairlead = np.sqrt(H**2 + V_fairlead**2)

        # Total tension at anchor (just horizontal component)
        T_anchor = H

        # Elastic elongation
        elongation = H * params.length / params.ea_stiffness

        # Touchdown distance (if line reaches seabed)
        if params.water_depth is not None:
            touchdown = self._calculate_touchdown(
                H, params.weight_per_length, params.water_depth
            )
        else:
            touchdown = None

        # Calculate line shape
        n_points = 100
        x = np.linspace(0, params.horizontal_span, n_points)
        y = a * (np.cosh(x / a) - 1)

        # Tension distribution along line
        tension_dist = np.sqrt(H**2 + (params.weight_per_length * y)**2)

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

    def _calculate_touchdown(
        self,
        H: float,
        w: float,
        water_depth: float
    ) -> float:
        """
        Calculate horizontal distance to seabed touchdown point.

        Solves for x where y(x) = water_depth
        """
        a = H / w

        # Invert catenary equation: x = a * acosh(y/a + 1)
        if water_depth / a + 1 > 1:
            x_touchdown = a * np.arccosh(water_depth / a + 1)
            return x_touchdown
        else:
            return 0.0  # Line doesn't reach seabed


from digitalmodel.marine_ops.marine_analysis.catenary.solver import (  # noqa: E402
    CatenaryInput,
    CatenaryResults,
    CatenarySolver,
)


def _signed_anchor_coordinate(a: float, params: CatenaryInput) -> float:
    """Return anchor coordinate from the catenary low point."""
    half_span_over_a = params.horizontal_span / (2.0 * a)
    midpoint_sinh = params.vertical_span / (
        2.0 * a * np.sinh(half_span_over_a)
    )
    midpoint = np.arcsinh(midpoint_sinh)
    return a * (midpoint - half_span_over_a)


# ============================================================================
# TEST SUITE
# ============================================================================

class TestCatenarySolver:
    """Test suite for catenary solver validation against Excel."""

    @pytest.fixture
    def solver(self):
        """Create solver instance with tight tolerances."""
        return CatenarySolver(tolerance=1e-8, max_iterations=100)

    def test_excel_reference_case_1(self, solver):
        """
        Test Case 1: Single Chain Segment (Excel "Poly Mooring" reference)

        Elastic catenary values for the stated inputs (the reconciled fixture
        tests/fixtures/test_vectors/mooring_risers/mooring_catenary_solver.yaml):
        - Input: L=1000m, span=800m, w=1962 N/m, EA=64e9 N
        - Expected H_tension ≈ 671,447 N (±1% tolerance)
        - Expected V_tension ≈ 1,100,067 N
        - Expected Total_tension ≈ 1,288,794 N
        - Expected elongation ≈ 0.0136 m (integral of T/EA over unstretched length)
        """
        params = CatenaryInput(
            length=1000,
            horizontal_span=800,
            vertical_span=100,
            weight_per_length=1962,
            ea_stiffness=64e9
        )

        results = solver.solve(params)

        # Validate convergence
        assert results.converged, "Solver failed to converge"

        expected_H_tension = 671_447.4424  # N
        expected_V_tension = 1_100_067.3633  # N
        expected_total_tension = 1_288_793.9602  # N
        expected_elongation = 0.0135918220  # m

        # Horizontal tension validation (±1%)
        H_error = (
            abs(results.horizontal_tension - expected_H_tension)
            / expected_H_tension
        )
        assert H_error < 0.01, (
            f"Horizontal tension error {H_error*100:.2f}% exceeds 1% tolerance. "
            f"Got {results.horizontal_tension:.0f} N, expected {expected_H_tension:.0f} N"
        )

        # Vertical tension validation (±1%)
        V_error = (
            abs(results.vertical_tension_fairlead - expected_V_tension)
            / expected_V_tension
        )
        assert V_error < 0.01, (
            f"Vertical tension error {V_error*100:.2f}% exceeds 1% tolerance"
        )

        # Total tension validation (±1%)
        T_error = (
            abs(results.total_tension_fairlead - expected_total_tension)
            / expected_total_tension
        )
        assert T_error < 0.01, (
            f"Total tension error {T_error*100:.2f}% exceeds 1% tolerance"
        )

        # Elongation validation (±5% - more tolerance due to EA uncertainty)
        E_error = abs(results.elongation - expected_elongation) / expected_elongation
        assert E_error < 0.05, (
            f"Elongation error {E_error*100:.2f}% exceeds 5% tolerance"
        )

    def test_tension_distribution(self, solver):
        """Validate tension distribution along catenary line."""
        params = CatenaryInput(
            length=1000,
            horizontal_span=800,
            vertical_span=100,
            weight_per_length=1962,
            ea_stiffness=64e9
        )

        results = solver.solve(params)

        # Tension should match the endpoint totals.
        assert results.tension_distribution[0] == pytest.approx(
            results.total_tension_anchor, rel=1e-6
        )
        assert results.tension_distribution[-1] == pytest.approx(
            results.total_tension_fairlead, rel=1e-6
        )

        # For this geometry the low point lies between endpoints.
        min_index = int(np.argmin(results.tension_distribution))
        assert 0 < min_index < len(results.tension_distribution) - 1
        assert results.tension_distribution[min_index] == pytest.approx(
            results.horizontal_tension, rel=1e-4
        )
        assert np.all(np.diff(results.tension_distribution[:min_index + 1]) <= 0)
        assert np.all(np.diff(results.tension_distribution[min_index:]) >= 0)

    def test_catenary_parameter(self, solver):
        """Validate catenary parameter a = H/w calculation."""
        params = CatenaryInput(
            length=1000,
            horizontal_span=800,
            vertical_span=100,
            weight_per_length=1962,
            ea_stiffness=64e9
        )

        results = solver.solve(params)

        # Catenary parameter should equal H/w
        expected_a = results.horizontal_tension / params.weight_per_length
        assert results.catenary_parameter == pytest.approx(expected_a, rel=1e-8)

    def test_shape_coordinates(self, solver):
        """Validate line shape follows the catenary equation (inextensible limit)."""
        params = CatenaryInput(
            length=500,
            horizontal_span=400,
            vertical_span=50,
            weight_per_length=1000,
            ea_stiffness=np.inf
        )

        results = solver.solve(params)

        # Shape should start at origin
        assert results.shape_x[0] == pytest.approx(0.0, abs=1e-8)
        assert results.shape_y[0] == pytest.approx(0.0, abs=1e-8)

        # Shape should end at horizontal span
        assert results.shape_x[-1] == pytest.approx(params.horizontal_span, rel=1e-6)
        assert results.shape_y[-1] == pytest.approx(params.vertical_span, rel=1e-6)

        # Verify general catenary equation from the signed low-point coordinate.
        a = results.catenary_parameter
        u_anchor = _signed_anchor_coordinate(a, params)
        for x, y in zip(results.shape_x, results.shape_y):
            u = x + u_anchor
            expected_y = a * (np.cosh(u / a) - np.cosh(u_anchor / a))
            assert y == pytest.approx(expected_y, rel=1e-6)

    def test_convergence_iterations(self, solver):
        """Validate solver converges within iteration limits."""
        params = CatenaryInput(
            length=1000,
            horizontal_span=800,
            vertical_span=100,
            weight_per_length=1962,
            ea_stiffness=64e9
        )

        results = solver.solve(params)

        # Should converge in reasonable iterations (<20 typical)
        assert results.converged, "Solver did not converge"
        # Newton-Raphson should be very fast
        assert results.iterations < 20 or results.iterations == 0, (
            f"Solver took {results.iterations} iterations (expected <20)"
        )

    def test_edge_case_shallow_line(self, solver):
        """Test edge case: shallow catenary (large horizontal span)."""
        params = CatenaryInput(
            length=1100,
            horizontal_span=1000,
            vertical_span=50,
            weight_per_length=1500,
            ea_stiffness=60e9
        )

        results = solver.solve(params)

        assert results.converged, "Failed on shallow line case"
        assert results.horizontal_tension > 0
        assert results.elongation > 0

    def test_edge_case_steep_line(self, solver):
        """Test edge case: steep catenary (large vertical span)."""
        params = CatenaryInput(
            length=600,
            horizontal_span=200,
            vertical_span=500,
            weight_per_length=2000,
            ea_stiffness=70e9
        )

        results = solver.solve(params)

        assert results.converged, "Failed on steep line case"
        assert results.horizontal_tension > 0
        assert results.vertical_tension_fairlead > results.horizontal_tension, (
            "Vertical tension should dominate in steep configuration"
        )

    def test_zero_elongation_limit(self, solver):
        """Test limit case: infinite stiffness (no elongation)."""
        params = CatenaryInput(
            length=1000,
            horizontal_span=800,
            vertical_span=100,
            weight_per_length=1962,
            ea_stiffness=1e15  # Very high stiffness
        )

        results = solver.solve(params)

        # Elongation should be negligible
        assert results.elongation < 1e-3, (
            f"Elongation {results.elongation} should be negligible for high EA"
        )

    def test_energy_balance(self, solver):
        """Balance fairlead and gravity work along a proportional elastic load path."""
        length, ea = 1000.0, 64e9  # unstretched m, axial stiffness N
        a = 800.0  # constant H/w [m]; level supports, fixed anchor, no seabed
        w0, w1 = 1962.0, 2 * 1962.0  # quasi-static submerged load ramp [N/m]

        # For material coordinate s from midspan, V=w*s and H=w*a. Tangent
        # angles stay fixed; horizontal stretch per unstretched metre is H/EA.
        unstrained_span = 2 * a * np.arcsinh(length / (2 * a))

        def fairlead_force(w):
            span = unstrained_span + w * a * length / ea
            params = CatenaryInput(length, span, 0.0, w, ea)
            return solver.solve(params).horizontal_tension

        # H is linear in w, so the trapezoid gives exact horizontal fairlead work.
        delta_span = (w1 - w0) * a * length / ea
        fairlead_work = 0.5 * (fairlead_force(w0) + fairlead_force(w1)) * delta_span
        # Vertical stretch gradient is V/EA. With the ends at y=0, average
        # (w1-w0)*((L/2)^2-s^2)/(2*EA) over s to get the mean downward motion.
        mean_drop = (w1 - w0) * length**2 / (12 * ea)
        gravity_work = 0.5 * (w0 + w1) * length * mean_drop
        work = fairlead_work + gravity_work

        # U = integral[(H^2 + V^2)/(2*EA)] ds over -L/2 <= s <= L/2.
        delta_energy = (w1**2 - w0**2) * length * (a**2 + length**2 / 12) / (2 * ea)
        residual = work - delta_energy
        # Closed-form path and exact quadrature; 1 ppm allows for solver root tolerance.
        assert abs(residual) <= 1e-6 * abs(delta_energy), (
            f"external work {work:.6f} J, elastic energy change {delta_energy:.6f} J, "
            f"residual {residual:.6f} J"
        )


class TestCatenaryPerformance:
    """Performance and robustness tests."""

    def test_solution_speed(self):
        """Validate solution time < 10ms."""
        import time

        solver = CatenarySolver()
        params = CatenaryInput(
            length=1000,
            horizontal_span=800,
            vertical_span=100,
            weight_per_length=1962,
            ea_stiffness=64e9
        )

        start = time.perf_counter()
        results = solver.solve(params)
        duration = (time.perf_counter() - start) * 1000  # ms

        assert duration < 10, (
            f"Solution took {duration:.2f}ms (requirement: <10ms)"
        )
        assert results.converged

    def test_batch_processing(self):
        """Test batch processing of multiple configurations."""
        solver = CatenarySolver()

        # Test 50 different configurations
        configurations = []
        for i in range(50):
            params = CatenaryInput(
                length=1000 + i*10,
                horizontal_span=800 + i*5,
                vertical_span=100,
                weight_per_length=1962,
                ea_stiffness=64e9
            )
            configurations.append(params)

        # Solve all
        results = [solver.solve(p) for p in configurations]

        # All should converge
        assert all(r.converged for r in results), "Not all configurations converged"

        # Tensions should be reasonable
        for r in results:
            assert 100_000 < r.horizontal_tension < 2_000_000, (
                "Horizontal tension outside expected range"
            )


class TestCatenaryBracketRegression:
    """Regression guards for issue #554 (bracketing + sinh overflow).

    Pins the inputs that previously produced a non-converged solve
    (H_solution = 793941.6, "Failed to converge after 100 iterations") and an
    ``overflow encountered in sinh`` warning. The production solver must now
    bracket the physical root (sign change on the length-error) and return a
    finite, converged solution rather than crashing or diverging.
    """

    @pytest.fixture
    def solver(self):
        return CatenarySolver(tolerance=1e-8, max_iterations=100)

    def test_excel_reference_brackets_and_converges(self, solver):
        """The Excel reference case must bracket and converge (no overflow)."""
        params = CatenaryInput(
            length=1000,
            horizontal_span=800,
            vertical_span=100,
            weight_per_length=1962,
            ea_stiffness=64e9,
        )

        # Sanity: the length-error function changes sign across the physical
        # bracket, so a sign-guarded solve has a valid root to find.
        f_low = solver._length_error_for_a(256.0, params)
        f_high = solver._length_error_for_a(512.0, params)
        assert np.isfinite(f_low) and np.isfinite(f_high)
        assert f_low * f_high < 0, "Bracket endpoints must straddle the root"

        results = solver.solve(params)

        assert results.converged, "Solver must converge on the reference case"
        # Previously-divergent value was ~793,941 N; the correct physical root
        # is ~671,495 N (a = H/w = 342.24 m).
        assert np.isfinite(results.horizontal_tension)
        assert abs(results.horizontal_tension - 671_494.5846) / 671_494.5846 < 0.01
        assert results.catenary_parameter == pytest.approx(342.24, rel=1e-2)

    def test_small_catenary_parameter_no_sinh_overflow(self, solver):
        """A small a = H/w (long shallow line) must not overflow sinh."""
        # Large horizontal span relative to length drives a small catenary
        # parameter, the regime that previously triggered
        # ``overflow encountered in sinh``.
        params = CatenaryInput(
            length=1100,
            horizontal_span=1000,
            vertical_span=50,
            weight_per_length=1500,
            ea_stiffness=60e9,
        )

        with np.errstate(over="raise"):
            results = solver.solve(params)

        assert results.converged
        assert np.isfinite(results.horizontal_tension)
        assert results.horizontal_tension > 0
        assert np.all(np.isfinite(results.tension_distribution))


if __name__ == "__main__":
    # Run tests with verbose output
    pytest.main([__file__, "-v", "--tb=short"])
