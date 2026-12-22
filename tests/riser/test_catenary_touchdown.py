"""Hand-worked checks for the simple catenary and the Hetenyi seabed zone."""

import math

import pytest

from digitalmodel.riser import catenary_touchdown as ct


def test_touchdown_geometry_at_45_degrees():
    # alpha = 45 deg, y_A = 100: cos = 0.70711, tan = 1, asinh(1) = 0.88137
    # x = 100 * 0.707107 * 0.881374 / 0.292893 = 212.784; S = 100 * 0.70711 / 0.29289 = 241.42
    a = math.radians(45.0)
    assert ct.catenary_span_to_touchdown(100.0, a) == pytest.approx(212.7838, rel=1e-5)
    assert ct.catenary_length_to_touchdown(100.0, a) == pytest.approx(241.4214, rel=1e-6)


def test_geometry_is_consistent_with_the_catenary_shape():
    a = math.radians(80.0)
    y_a, w = 1000.0, 500.0
    s = ct.catenary_length_to_touchdown(y_a, a)
    x = ct.catenary_span_to_touchdown(y_a, a)
    h = ct.catenary_horizontal_tension(w, s, a)
    assert ct.catenary_height(h, w, x) == pytest.approx(y_a, rel=1e-12)
    assert ct.catenary_arc_length(h, w, x) == pytest.approx(s, rel=1e-12)
    # T_top = H / cos(alpha) = H + w y_A
    assert ct.catenary_top_tension(h, a) == pytest.approx(ct.catenary_effective_tension(h, w, y_a), rel=1e-12)


def test_top_angle_inversion_round_trip():
    for deg in (60.0, 75.0, 82.0, 88.0):
        a = math.radians(deg)
        r = ct.length_minus_span_ratio(a)
        assert ct.top_angle_from_length_ratio(r) == pytest.approx(a, abs=1e-10)


def test_curvature_and_touchdown_moment():
    # At x = 0 the curvature is w/H; M_TDP = -EI w/H = -1e7 * 500 / 1e5 = -50 000
    assert ct.catenary_curvature(1e5, 500.0, 0.0) == pytest.approx(5e-3)
    assert ct.touchdown_moment(1e7, 1e5, 500.0) == pytest.approx(-5e4)
    assert ct.catenary_bending_moment(1e7, 1e5, 500.0, 0.0) == pytest.approx(-5e4)


def test_hetenyi_terms():
    # k = 4e5, EI = 1e7: lambda = (4e5 / 4e7)^0.25 = 0.01^0.25 = 0.316228
    lam = ct.winkler_characteristic(4e5, 1e7)
    assert lam == pytest.approx(0.316227766, rel=1e-9)
    assert ct.seabed_moment(-100.0, lam, 0.0) == pytest.approx(-100.0)
    assert ct.touchdown_shear(-100.0, lam) == pytest.approx(31.622777, rel=1e-7)
    assert ct.reverse_moment_distance(lam) == pytest.approx(3 * math.pi / 4 / lam)
    # exp(-3 pi/4) cos(3 pi/4) = 0.094780 * -0.707107 = -0.067020
    assert ct.max_reverse_moment(-100.0) == pytest.approx(6.7020, rel=1e-4)
    # exp(-pi/4) sin(pi/4) / 2 = 0.455938 * 0.707107 / 2 = 0.161198
    z = ct.max_seabed_deflection(-100.0, 1e7, lam)
    assert z == pytest.approx(-100.0 * 0.161198 / (1e7 * lam**2), rel=1e-5)


def test_bending_stress_and_pressure():
    assert ct.bending_stress(1e4, 0.3, 1e-4) == pytest.approx(1.5e7)
    assert ct.hydrostatic_pressure(1025.0, 100.0) == pytest.approx(1005525.0)


def test_rejects_bad_angle():
    with pytest.raises(ValueError):
        ct.catenary_length_to_touchdown(100.0, math.pi / 2)
