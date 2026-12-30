"""
Validation script for catenary solver implementation.

Validates the "Poly Mooring" input set against the independent elastic fixture and
demonstrates basic usage.
"""

import sys


import numpy as np
try:
    from digitalmodel.marine_ops.marine_analysis.catenary import (
        CatenaryInput,
        CatenarySolver
    )
except ImportError:
    # Fallback - module not available
    CatenaryInput = None
    CatenarySolver = None


def validate_excel_reference_case():
    """
    Validate the "Poly Mooring" input set against the independent elastic answer.

    Inputs (tests/fixtures/test_vectors/mooring_risers/mooring_catenary_solver.yaml):
    L = 1000 m, horizontal span 800 m, vertical span 100 m, w = 1962 N/m,
    EA = 64e9 N. Targets are that fixture's worked example (NREL/TP-500-41958
    Eqs. 2-35, 2-41): H = 671,447.442 N, V_fairlead = 1,100,067.363 N,
    T_fairlead = 1,288,793.960 N. The former spreadsheet answers (785,000 N,
    196,200 N, 809,000 N) are superseded there: 196,200 N is w times the rise,
    not V_anchor + wL. Tolerance: 1% per tension component.

    Elongation is printed but not compared here; the solver integrates T/EA
    and reports 0.0135918 m, the fixture value (issue 4278 items 1 and 52).

    Returns True when all three tensions are within 1% of the targets.
    """
    print("=" * 70)
    print("CATENARY SOLVER VALIDATION - Independent Elastic Reference Case")
    print("=" * 70)

    # Input parameters of the reconciled reference fixture
    params = CatenaryInput(
        length=1000,           # m
        horizontal_span=800,   # m
        vertical_span=100,     # m
        weight_per_length=1962,  # N/m, analytical fixture
        ea_stiffness=64e9      # N, analytical fixture
    )

    print("\nInput Parameters:")
    print(f"  Length:              {params.length:>10.1f} m")
    print(f"  Horizontal span:     {params.horizontal_span:>10.1f} m")
    print(f"  Vertical span:       {params.vertical_span:>10.1f} m")
    print(f"  Weight per length:   {params.weight_per_length:>10.1f} N/m")
    print(f"  EA stiffness:        {params.ea_stiffness:>10.2e} N")

    # Solve catenary
    solver = CatenarySolver(tolerance=1e-6)
    results = solver.solve(params)

    print("\nSolver Results:")
    print(f"  Converged:           {results.converged}")
    print(f"  Iterations:          {results.iterations}")

    print("\nTension Results:")
    print(f"  Horizontal tension (H):        {results.horizontal_tension:>12,.0f} N")
    print(f"  Vertical tension (V):          {results.vertical_tension_fairlead:>12,.0f} N")
    print(f"  Total tension (fairlead):      {results.total_tension_fairlead:>12,.0f} N")
    print(f"  Total tension (anchor):        {results.total_tension_anchor:>12,.0f} N")

    print("\nLine Properties:")
    print(f"  Catenary parameter (a):        {results.catenary_parameter:>12.2f} m")
    print(f"  Elastic elongation:            {results.elongation:>12.2f} m")
    print(f"  Touchdown distance:            {results.touchdown_distance if results.touchdown_distance else 'N/A'}")

    # Independent elastic answer (fixture worked example, use_as_test: true)
    ref_H = 671_447.442408
    ref_V = 1_100_067.363321
    ref_T = 1_288_793.960166

    print("\n" + "=" * 70)
    print("VALIDATION AGAINST INDEPENDENT REFERENCE (±1% tolerance)")
    print("=" * 70)

    H_error = abs(results.horizontal_tension - ref_H) / ref_H * 100
    V_error = abs(results.vertical_tension_fairlead - ref_V) / ref_V * 100
    T_error = abs(results.total_tension_fairlead - ref_T) / ref_T * 100

    print(f"\nHorizontal Tension:")
    print(f"  Python:    {results.horizontal_tension:>12,.0f} N")
    print(f"  Reference: {ref_H:>12,.0f} N")
    print(f"  Error:     {H_error:>12.3f}%  {'✓ PASS' if H_error < 1.0 else '✗ FAIL'}")

    print(f"\nVertical Tension:")
    print(f"  Python:    {results.vertical_tension_fairlead:>12,.0f} N")
    print(f"  Reference: {ref_V:>12,.0f} N")
    print(f"  Error:     {V_error:>12.3f}%  {'✓ PASS' if V_error < 1.0 else '✗ FAIL'}")

    print(f"\nTotal Tension:")
    print(f"  Python:    {results.total_tension_fairlead:>12,.0f} N")
    print(f"  Reference: {ref_T:>12,.0f} N")
    print(f"  Error:     {T_error:>12.3f}%  {'✓ PASS' if T_error < 1.0 else '✗ FAIL'}")

    # Overall validation
    all_pass = H_error < 1.0 and V_error < 1.0 and T_error < 1.0

    print("\n" + "=" * 70)
    if all_pass:
        print("✓ VALIDATION SUCCESSFUL - All tensions within ±1% of reference")
    else:
        print("✗ VALIDATION FAILED - Results exceed ±1% tolerance")
    print("=" * 70)

    return all_pass


def demonstrate_usage():
    """Demonstrate basic catenary solver usage."""
    print("\n\n" + "=" * 70)
    print("CATENARY SOLVER USAGE DEMONSTRATION")
    print("=" * 70)

    # Example: moderate mooring line with the anchor on the seabed. The span
    # exceeds length - rise (1080 m), the reach of a slack line (#4278 item 3).
    params = CatenaryInput(
        length=1200,
        horizontal_span=1100,
        vertical_span=120,
        weight_per_length=2000,
        ea_stiffness=80e9,
        water_depth=150
    )

    print("\nExample Mooring Line:")
    print(f"  Length:           {params.length} m")
    print(f"  Horizontal span:  {params.horizontal_span} m")
    print(f"  Vertical span:    {params.vertical_span} m")
    print(f"  Weight/length:    {params.weight_per_length} N/m")
    print(f"  Water depth:      {params.water_depth} m")

    solver = CatenarySolver()
    results = solver.solve(params)

    print("\nSolution:")
    print(f"  H tension:        {results.horizontal_tension:,.0f} N")
    print(f"  V tension:        {results.vertical_tension_fairlead:,.0f} N")
    print(f"  Total tension:    {results.total_tension_fairlead:,.0f} N")
    print(f"  Elongation:       {results.elongation:.2f} m")
    print(f"  Touchdown:        {results.touchdown_distance:.2f} m" if results.touchdown_distance else "  No touchdown")

    # Plot line shape (text-based)
    print("\nLine Shape (simplified):")
    n_plot = 20
    indices = np.linspace(0, len(results.shape_x) - 1, n_plot, dtype=int)

    print(f"  {'X (m)':>10} {'Y (m)':>10} {'T (N)':>12}")
    print("  " + "-" * 34)
    for i in indices:
        x = results.shape_x[i]
        y = results.shape_y[i]
        t = results.tension_distribution[i]
        print(f"  {x:>10.1f} {y:>10.2f} {t:>12,.0f}")


def test_physical_properties():
    """Test fundamental physical properties."""
    print("\n\n" + "=" * 70)
    print("PHYSICAL PROPERTY TESTS")
    print("=" * 70)

    params = CatenaryInput(
        length=900,
        horizontal_span=750,
        vertical_span=95,
        weight_per_length=1800,
        ea_stiffness=70e9
    )

    solver = CatenarySolver()
    results = solver.solve(params)

    tests_passed = []

    # Test 1: Pythagorean theorem
    calc_total = np.sqrt(
        results.horizontal_tension**2 + results.vertical_tension_fairlead**2
    )
    pythagorean_ok = abs(calc_total - results.total_tension_fairlead) / calc_total < 1e-6
    tests_passed.append(pythagorean_ok)
    print(f"\n1. Pythagorean Theorem (T² = H² + V²):  {'✓ PASS' if pythagorean_ok else '✗ FAIL'}")

    # Test 2: Catenary parameter
    calc_a = results.horizontal_tension / params.weight_per_length
    catenary_ok = abs(calc_a - results.catenary_parameter) / calc_a < 1e-6
    tests_passed.append(catenary_ok)
    print(f"2. Catenary Parameter (a = H/w):        {'✓ PASS' if catenary_ok else '✗ FAIL'}")

    # Test 3: Elongation is the integral of T/EA along the line (#4587), not H*L/EA,
    # which drops the vertical tension. Integrate the returned tension over the
    # returned shape (trapezoid, so the tolerance allows its discretisation error).
    seg = np.hypot(np.diff(results.shape_x), np.diff(results.shape_y))
    tens = results.tension_distribution
    calc_elong = float(np.sum(0.5 * (tens[1:] + tens[:-1]) * seg)) / params.ea_stiffness
    elongation_ok = abs(calc_elong - results.elongation) / calc_elong < 1e-4
    tests_passed.append(elongation_ok)
    print(f"3. Elastic Elongation (e = int T/EA ds): {'✓ PASS' if elongation_ok else '✗ FAIL'}")

    # Test 4: Arc length between the endpoints, low point anywhere:
    # s = sqrt(Y^2 + (2a sinh(X/(2a)))^2); a*sinh(X/a) holds only with the low point at the anchor
    a = results.catenary_parameter
    compliance = params.length / params.ea_stiffness
    span = params.horizontal_span - results.horizontal_tension * compliance
    rise = params.vertical_span - compliance * (
        results.vertical_tension_fairlead - params.weight_per_length * params.length / 2
    )
    arc_length = np.hypot(rise, 2.0 * a * np.sinh(span / (2.0 * a)))
    length_ok = abs(arc_length - params.length) / params.length < 1e-6
    tests_passed.append(length_ok)
    print(f"4. Unstretched arc length {arc_length:.6f} m: {'✓ PASS' if length_ok else '✗ FAIL'}")

    # Test 5: T = H cosh(u/a) is convex on the uniform u grid (an interior low point is allowed);
    # samples run anchor to fairlead, so the end samples must equal the end tensions
    T = results.tension_distribution
    monotonic_ok = bool(np.all(np.diff(T, 2) >= -1e-9 * results.horizontal_tension)) and bool(
        np.isclose(T[0], results.total_tension_anchor, rtol=1e-9)
        and np.isclose(T[-1], results.total_tension_fairlead, rtol=1e-9))
    tests_passed.append(monotonic_ok)
    print(f"5. Tension Convex (min at low point):   {'✓ PASS' if monotonic_ok else '✗ FAIL'}")

    all_tests_pass = all(tests_passed)
    print("\n" + "=" * 70)
    if all_tests_pass:
        print(f"✓ ALL {len(tests_passed)} PHYSICAL PROPERTY TESTS PASSED")
    else:
        print(f"✗ {sum(tests_passed)}/{len(tests_passed)} TESTS PASSED")
    print("=" * 70)

    return all_tests_pass


def main():
    """Run all validation tests."""
    print("\n")
    print("+" + "=" * 68 + "+")
    print("|" + " " * 68 + "|")
    print("|" + "    CATENARY SOLVER VALIDATION SUITE".center(68) + "|")
    print("|" + "    Marine Engineering Module".center(68) + "|")
    print("|" + " " * 68 + "|")
    print("+" + "=" * 68 + "+")

    try:
        # Run validation tests
        excel_pass = validate_excel_reference_case()
        demonstrate_usage()
        physics_pass = test_physical_properties()

        # Final summary
        print("\n\n" + "+" + "=" * 68 + "+")
        print("|" + " " * 68 + "|")
        print("|" + "    VALIDATION SUMMARY".center(68) + "|")
        print("|" + " " * 68 + "|")
        print("+" + "=" * 68 + "+")

        print("\nTest Results:")
        print(f"  Reference Case Validation:   {'PASS' if excel_pass else 'FAIL'}")
        print(f"  Physical Property Tests:     {'PASS' if physics_pass else 'FAIL'}")

        if excel_pass and physics_pass:
            print("\n>> ALL VALIDATIONS SUCCESSFUL")
            print("  Implementation meets specification requirements")
            print("  Tensions within +-1% of the independent reference")
            return 0
        else:
            print("\n>> VALIDATION FAILED")
            return 1

    except Exception as e:
        print(f"\n✗ ERROR: {e}")
        import traceback
        traceback.print_exc()
        return 1


if __name__ == "__main__":
    sys.exit(main())
