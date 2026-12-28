"""Hand-worked checks for the simple catenary and the Hetenyi seabed zone."""

import math

import pytest

from digitalmodel.riser import catenary_touchdown as ct


def test_touchdown_geometry_at_45_degrees():
    # alpha = 45 deg, y_A = 100: cos = 0.70711, tan = 1, asinh(1) = 0.88137
    # S = 100 (1 + sqrt 2) = 241.421356; x = S ln(1 + sqrt 2) = 212.782407
    a = math.radians(45.0)
    assert ct.catenary_span_to_touchdown(100.0, a) == pytest.approx(212.78240673, rel=1e-10, abs=0)
    assert ct.catenary_length_to_touchdown(100.0, a) == pytest.approx(241.421356, rel=1e-9, abs=0)


def test_geometry_is_consistent_with_the_catenary_shape():
    a = math.radians(80.0)
    y_a, w = 1000.0, 500.0
    s = ct.catenary_length_to_touchdown(y_a, a)
    x = ct.catenary_span_to_touchdown(y_a, a)
    h = ct.catenary_horizontal_tension(w, s, a)
    assert ct.catenary_height(h, w, x) == pytest.approx(y_a, rel=1e-12, abs=0)
    assert ct.catenary_arc_length(h, w, x) == pytest.approx(s, rel=1e-12, abs=0)
    # T_top = H / cos(alpha) = H + w y_A
    assert ct.catenary_top_tension(h, a) == pytest.approx(ct.catenary_effective_tension(h, w, y_a), rel=1e-12, abs=0)


@pytest.mark.parametrize("angle", [1e-299, 1e-170, 1e-110, 1e-12, 1e-8, 1e-4, 1e-2, math.radians(1.0), math.radians(10.0),
                                   math.radians(45.0), math.radians(60.0), math.radians(75.0),
                                   math.radians(82.0), math.radians(88.0), math.radians(89.9)])
def test_top_angle_inversion_round_trip(angle):
    r = ct.length_minus_span_ratio(angle)
    assert ct.top_angle_from_length_ratio(r) == pytest.approx(angle, rel=1e-12, abs=0)


def test_ratio_at_small_angles():
    # 50-digit reference values (mpmath) of cos a (tan a - asinh tan a) / (1 - cos a)
    assert ct.length_minus_span_ratio(1e-8) == pytest.approx(3.3333333333333334e-9, rel=1e-14, abs=0)
    assert ct.length_minus_span_ratio(1e-4) == pytest.approx(3.3333333377777778e-5, rel=1e-14, abs=0)
    assert ct.length_minus_span_ratio(0.01) == pytest.approx(0.003333377778650814, rel=1e-13, abs=0)
    assert ct.length_minus_span_ratio(0.1) == pytest.approx(0.033377865283602564, rel=1e-13, abs=0)
    assert ct.length_minus_span_ratio(math.pi / 4) == pytest.approx(0.28638949507309099, rel=1e-13, abs=0)
    # far below 1e-100 rad the scaled series never forms t^3 and the denominator never vanishes
    assert ct.length_minus_span_ratio(1e-110) == pytest.approx(3.3333333333333335e-111, rel=1e-14, abs=0)
    assert ct.length_minus_span_ratio(1e-170) == pytest.approx(3.3333333333333333e-171, rel=1e-14, abs=0)
    assert ct.length_minus_span_ratio(1e-300) == pytest.approx(3.3333333333333334e-301, rel=1e-14, abs=0)


def test_small_angle_domain_is_bounded_in_both_directions():
    # below the documented bounds (a safety margin; the ratio stays normal binary64 down to
    # about 6.7e-308 rad) refuse, do not return 0
    assert ct.SMALLEST_TOP_ANGLE == 1e-300 and ct.SMALLEST_LENGTH_RATIO == 1e-300
    with pytest.raises(ValueError, match="at least"):
        ct.length_minus_span_ratio(1e-301)
    with pytest.raises(ValueError, match="at least"):
        ct.top_angle_from_length_ratio(9e-301)
    # the smallest supported ratio inverts to about 3e-300 rad, inside the forward domain
    assert ct.top_angle_from_length_ratio(1e-300) == pytest.approx(3e-300, rel=1e-12, abs=0)


def test_inverting_a_tiny_ratio():
    # the ratio tends to alpha / 3, so 1e-8 inverts to 3e-8 rad (was ~1e-6 rad before the fix)
    assert ct.top_angle_from_length_ratio(1e-8) == pytest.approx(3e-8, rel=1e-12, abs=0)
    # the ratio tends to alpha / 3, so 1e-150 inverts to 3e-150 rad (first head: 1.0000000028e-6 rad)
    assert ct.top_angle_from_length_ratio(1e-150) == pytest.approx(3e-150, rel=1e-14, abs=0)
    # 50-digit root of ratio(alpha) = 1e-5: 2.99999999964000002e-5 rad
    assert ct.top_angle_from_length_ratio(1e-5) == pytest.approx(2.99999999964000002e-5, rel=1e-14, abs=0)
    # the geometry stays finite at a 1e-8 rad top angle: S and x_TDP ~ 2 y_A / alpha.
    # 50-digit values: S = 1.99999999999999994e10 m, x_TDP = 1.99999999999999991e10 m
    assert ct.catenary_length_to_touchdown(100.0, 1e-8) == pytest.approx(1.99999999999999994e10, rel=1e-14, abs=0)
    assert ct.catenary_span_to_touchdown(100.0, 1e-8) == pytest.approx(1.99999999999999991e10, rel=1e-14, abs=0)
    # even at 1e-170 rad the denominator no longer vanishes: 2 y_A / alpha = 2e172 m
    assert ct.catenary_span_to_touchdown(100.0, 1e-170) == pytest.approx(2e172, rel=1e-14, abs=0)


def test_height_is_recovered_at_a_shallow_top_angle():
    # 100 m rise at 1e-8 rad: a = H / w = 2e18 m and x / a = 1e-8, so cosh(x/a) - 1
    # rounds to 0. The 2 a sinh^2(x / 2a) form recovers the 100 m rise.
    w = 500.0
    s = ct.catenary_length_to_touchdown(100.0, 1e-8)
    x = ct.catenary_span_to_touchdown(100.0, 1e-8)
    h = ct.catenary_horizontal_tension(w, s, 1e-8)
    assert ct.catenary_height(h, w, x) == pytest.approx(100.0, rel=1e-14, abs=0)
    assert ct.catenary_arc_length(h, w, x) == pytest.approx(s, rel=1e-14, abs=0)


def test_inversion_rejects_out_of_range_ratio():
    for bad in (0.0, -0.1, 1.0, 1.5):
        with pytest.raises(ValueError):
            ct.top_angle_from_length_ratio(bad)


def test_curvature_and_touchdown_moment():
    # At x = 0 the curvature is w/H; M_TDP = -EI w/H = -1e7 * 500 / 1e5 = -50 000
    assert ct.catenary_curvature(1e5, 500.0, 0.0) == pytest.approx(5e-3, rel=1e-15, abs=0)
    assert ct.touchdown_moment(1e7, 1e5, 500.0) == pytest.approx(-5e4)
    assert ct.catenary_bending_moment(1e7, 1e5, 500.0, 0.0) == pytest.approx(-5e4)
    # away from the TDP the curvature falls as 1 / (a cosh^2(x/a)): a = 200, x = 100 -> 0.00393224
    assert ct.catenary_curvature(1e5, 500.0, 100.0) == pytest.approx(0.003932238664829638, rel=1e-12, abs=0)
    assert ct.catenary_bending_moment(1e7, 1e5, 500.0, 100.0) == pytest.approx(-39322.38664829638, rel=1e-12, abs=0)


def test_hetenyi_terms():
    # k = 4e5, EI = 1e7: lambda = (4e5 / 4e7)^0.25 = 0.01^0.25 = 0.316228
    lam = ct.winkler_characteristic(4e5, 1e7)
    assert lam == pytest.approx(0.316227766, rel=1e-9, abs=0)
    assert ct.seabed_moment(-100.0, lam, 0.0) == pytest.approx(-100.0)
    assert ct.touchdown_shear(-100.0, lam) == pytest.approx(31.622777, rel=1e-7, abs=0)
    assert ct.reverse_moment_distance(lam) == pytest.approx(3 * math.pi / 4 / lam)
    # exp(-3 pi/4) cos(3 pi/4) = 0.094780 * -0.707107 = -0.067020
    assert ct.max_reverse_moment(-100.0) == pytest.approx(6.7020, rel=1e-4, abs=0)
    # exp(-pi/4) sin(pi/4) / 2 = 0.455938 * 0.707107 / 2 = 0.161198
    z = ct.max_seabed_deflection(-100.0, 1e7, lam)
    assert z == pytest.approx(-1.6119847097241723e-05, rel=1e-12, abs=0)


def test_hetenyi_terms_away_from_the_touchdown_point():
    lam = ct.winkler_characteristic(4e5, 1e7)
    # xi = 2 m: -100 exp(-0.632456) cos(0.632456) = -42.85235; z = -1.570287e-5
    assert ct.seabed_moment(-100.0, lam, 2.0) == pytest.approx(-42.8523501809293, rel=1e-12, abs=0)
    assert ct.seabed_deflection(-100.0, 1e7, lam, 2.0) == pytest.approx(-1.5702866527237117e-05, rel=1e-12, abs=0)
    # the reverse extremum at 3 pi / (4 lambda) = 7.450941 m is +6.701974 N m
    xi_r = ct.reverse_moment_distance(lam)
    assert xi_r == pytest.approx(7.450941199347075, rel=1e-12, abs=0)
    assert ct.seabed_moment(-100.0, lam, xi_r) == pytest.approx(6.701973970827336, rel=1e-12, abs=0)
    assert ct.seabed_moment(-100.0, lam, xi_r) == pytest.approx(ct.max_reverse_moment(-100.0), rel=1e-12, abs=0)
    # deflection there: -100 / (2e7 * 0.1) exp(-3 pi/4) sin(3 pi/4) = -3.35098699e-6 m
    assert ct.seabed_deflection(-100.0, 1e7, lam, xi_r) == pytest.approx(-3.3509869854136684e-06, rel=1e-12, abs=0)
    # xi = 10 m: past the reverse extremum, +4.232016 N m and the deflection has changed sign
    assert ct.seabed_moment(-100.0, lam, 10.0) == pytest.approx(4.232016425513061, rel=1e-12, abs=0)
    assert ct.seabed_deflection(-100.0, 1e7, lam, 10.0) == pytest.approx(4.377588743495911e-08, rel=1e-10, abs=0)


def test_bending_stress_and_pressure():
    assert ct.bending_stress(1e4, 0.3, 1e-4) == pytest.approx(1.5e7)
    assert ct.hydrostatic_pressure(1025.0, 100.0) == pytest.approx(1005525.0)


def test_rejects_bad_angle():
    with pytest.raises(ValueError):
        ct.catenary_length_to_touchdown(100.0, math.pi / 2)


def test_hanging_weight_sign():
    with pytest.raises(ValueError, match="submerged_weight"):
        ct.catenary_effective_tension(500000, -400, 1000)
    assert ct.catenary_effective_tension(500000, 400, 1000) == 900000
