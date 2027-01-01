"""
Test suite for unified catenary module.

Verifies that Phase 1 solver works correctly in new location.
"""

import sys
from pathlib import Path

# Add src to Python path
sys.path.insert(0, str(Path(__file__).parent.parent / 'src'))

import numpy as np
import pytest
from digitalmodel.marine_ops.marine_analysis.catenary import CatenarySolver, CatenaryInput, CatenaryResults


def test_import():
    """Test that module imports correctly."""
    from digitalmodel.marine_ops.marine_analysis.catenary import CatenarySolver, CatenaryInput, CatenaryResults
    assert CatenarySolver is not None
    assert CatenaryInput is not None
    assert CatenaryResults is not None


def test_excel_validation_case():
    """
    Test Excel validation case from Phase 1.

    Mooring Line Configuration:
    - Length: 1120.0m
    - Horizontal span: 900.0m
    - Vertical span: 320.0m
    - Weight: 1600 N/m
    - EA: 1.1e9 N

    Expected: H ≈ 860,000 N
    """
    # Setup
    solver = CatenarySolver(tolerance=1e-6, max_iterations=200)

    params = CatenaryInput(
        length=1120.0,
        horizontal_span=900.0,
        vertical_span=320.0,
        weight_per_length=1600.0,
        ea_stiffness=1.1e9
    )

    # Solve
    results = solver.solve(params)

    # Verify convergence
    assert results.converged, "Solver should converge"

    # Verify horizontal tension
    # Note: Correct inextensible catenary BVP solution is H ≈ 688,000 N
    # (Excel value of 860,000 N used incorrect formulation)
    expected_H = 688_000.0
    tolerance = 0.02  # 2% tolerance
    assert abs(results.horizontal_tension - expected_H) / expected_H < tolerance, \
        f"H = {results.horizontal_tension:.0f} N, expected ≈ {expected_H:.0f} N"

    # Verify result structure
    assert results.vertical_tension_fairlead > 0
    assert results.total_tension_fairlead > results.horizontal_tension
    assert results.catenary_parameter > 0
    assert len(results.shape_x) == len(results.shape_y)
    assert len(results.tension_distribution) == len(results.shape_x)


def test_simple_catenary():
    """Test simple horizontal catenary case."""
    solver = CatenarySolver()

    params = CatenaryInput(
        length=110.0,
        horizontal_span=100.0,
        vertical_span=0.0,
        weight_per_length=100.0,
        ea_stiffness=1e8
    )

    results = solver.solve(params)

    assert results.converged
    assert results.horizontal_tension > 0
    assert results.total_tension_anchor > 0


def test_input_validation():
    """Test that invalid inputs raise errors."""
    solver = CatenarySolver()

    # Length too short for an inextensible line. A finite-EA line may stretch
    # past its unstretched length (#4278 item 2), so the rejection applies to
    # EA = inf; see test_finite_ea_chord_longer_than_length_is_solved.
    with pytest.raises(ValueError, match="Length.*straight distance"):
        params = CatenaryInput(
            length=50.0,  # Too short for 100m span
            horizontal_span=100.0,
            vertical_span=0.0,
            weight_per_length=100.0,
            ea_stiffness=float("inf")
        )
        solver.solve(params)

    # Negative weight
    with pytest.raises(ValueError, match="Weight per length"):
        params = CatenaryInput(
            length=110.0,
            horizontal_span=100.0,
            vertical_span=0.0,
            weight_per_length=-100.0,
            ea_stiffness=1e8
        )
        solver.solve(params)

    # Zero EA
    with pytest.raises(ValueError, match="EA stiffness"):
        params = CatenaryInput(
            length=110.0,
            horizontal_span=100.0,
            vertical_span=0.0,
            weight_per_length=100.0,
            ea_stiffness=0.0
        )
        solver.solve(params)


def test_utils_module():
    """Test utility functions."""
    from digitalmodel.marine_ops.marine_analysis.catenary.utils import (
        safe_sinh, safe_cosh, validate_catenary_inputs,
        catenary_parameter, estimate_initial_tension
    )

    # Safe hyperbolic functions
    assert abs(safe_sinh(1.0) - np.sinh(1.0)) < 1e-10
    assert abs(safe_cosh(1.0) - np.cosh(1.0)) < 1e-10

    # Large argument handling
    large_x = 800.0
    result = safe_sinh(large_x)
    assert np.isfinite(result)
    assert result > 0

    # Validation
    valid, msg = validate_catenary_inputs(
        length=110.0,
        horizontal_span=100.0,
        vertical_span=0.0,
        weight_per_length=100.0,
        ea_stiffness=1e8
    )
    assert valid
    assert msg == ""

    # Catenary parameter
    a = catenary_parameter(1000.0, 100.0)
    assert a == 10.0

    # Initial tension estimate
    H_init = estimate_initial_tension(110.0, 100.0, 100.0)
    assert H_init > 0


if __name__ == "__main__":
    # Run tests
    print("Testing catenary module import...")
    test_import()
    print("[PASS] Import test passed")

    print("\nTesting Excel validation case...")
    test_excel_validation_case()
    print("[PASS] Excel validation test passed")

    print("\nTesting simple catenary...")
    test_simple_catenary()
    print("[PASS] Simple catenary test passed")

    print("\nTesting input validation...")
    test_input_validation()
    print("[PASS] Input validation test passed")

    print("\nTesting utilities...")
    test_utils_module()
    print("[PASS] Utilities test passed")

    print("\n" + "="*50)
    print("ALL TESTS PASSED - Phase 1 solver working in new location!")
    print("="*50)


def test_finite_ea_chord_longer_than_length_is_solved():
    """Level ends, L = 100 m, H = 10 kN, w = 10 N/m, EA = 1 MN (#4278 item 2).

    NREL/TP-500-41958 (2007) Eq. 2-35a for a symmetric line:
    X = 2 (H/w) asinh(w L / (2 H)) + H L / EA
      = 2000 asinh(0.05) + 1 = 100.958380 m > L.
    """
    import math

    from digitalmodel.marine_ops.marine_analysis.catenary.utils import (
        validate_catenary_inputs,
    )

    span = 2.0 * 1000.0 * math.asinh(0.05) + 1.0
    assert span == pytest.approx(100.958380, abs=5e-7)
    params = CatenaryInput(
        length=100.0,
        horizontal_span=span,
        vertical_span=0.0,
        weight_per_length=10.0,
        ea_stiffness=1.0e6,
    )
    assert validate_catenary_inputs(100.0, span, 0.0, 10.0, 1.0e6)[0]
    results = CatenarySolver(tolerance=1e-10).solve(params)
    assert results.converged
    assert results.horizontal_tension == pytest.approx(10000.0, rel=1e-6)
    assert not validate_catenary_inputs(100.0, span, 0.0, 10.0, float("inf"))[0]


@pytest.mark.parametrize("field", ["max_iterations", "tolerance"])
@pytest.mark.parametrize("bad", [np.nan, np.inf, None, True, np.bool_(False), "1", "", [], 0, -1])
def test_solver_controls_refuse_invalid_values(field, bad):
    with pytest.raises(ValueError, match=field):
        CatenarySolver(**{field: bad})


@pytest.mark.parametrize("bad", [1.5, np.iinfo(np.intc).max + 1, np.timedelta64(1, "D")])
def test_solver_iteration_limit_fits_brentq(bad):
    with pytest.raises(ValueError, match="max_iterations"):
        CatenarySolver(max_iterations=bad)


def test_solver_refuses_unbounded_endpoint_error():
    line = CatenaryInput(100, 80, 0, 1, np.inf)
    with pytest.raises(ValueError, match="tolerance"):
        CatenarySolver(tolerance=1e308).solve(line)


@pytest.mark.parametrize("field", [
    "length", "horizontal_span", "vertical_span", "weight_per_length",
    "ea_stiffness", "water_depth", "seabed_friction",
])
def test_catenary_rejects_boolean_line_inputs(field):
    line = CatenaryInput(100, 99.5, 1, 1, np.inf)
    setattr(line, field, field != "seabed_friction")
    with pytest.raises(ValueError, match=field):
        CatenarySolver().solve(line)
