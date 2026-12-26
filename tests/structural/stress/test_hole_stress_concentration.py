"""Hole stress concentration screen: Inglis (1913) ellipse, Kirsch (1898) circle.

Golden values are hand evaluations of the closed forms, not tool output:
- circle, uniaxial: Kt = 3.0 at the edge normal to the load, -1.0 on the load axis
  (Kirsch 1898);
- ellipse, load normal to the a-axis: Kt = 1 + 2a/b at the end of the a-axis
  (Inglis 1913): a/b = 2 gives 5.0, a/b = 0.5 gives 2.0;
- load parallel to the a-axis: Kt = 1 + 2b/a at the end of the b-axis.
The general-angle expression is checked by superposition: equal biaxial
tension gives a peak 2a/b, and pure shear tau gives a peak |stress| of
tau (a + b)^2 / (a b) (derived in ``test_pure_shear_superposition``).
"""

import math

import pytest

from digitalmodel.structural.stress.hole_stress_concentration import (
    hole_stress_concentration,
    tangential_stress_ratio,
)


def test_circle_kirsch_kt_three():
    r = hole_stress_concentration("circle", 10.0, None, 90.0, 100.0)
    assert r.kt == pytest.approx(3.0, rel=1e-12)
    assert r.peak_stress_mpa == pytest.approx(300.0, rel=1e-12)
    assert r.kt_min == pytest.approx(-1.0, rel=1e-12)
    # Peak at the edge normal to the load: load along y, peak on the x-axis.
    assert abs(r.peak_point_mm[1]) == pytest.approx(0.0, abs=1e-9)
    assert abs(r.peak_point_mm[0]) == pytest.approx(10.0, rel=1e-12)


@pytest.mark.parametrize("a, b, expected", [(20.0, 10.0, 5.0), (10.0, 20.0, 2.0), (10.0, 10.0, 3.0)])
def test_inglis_load_normal_to_a_axis(a, b, expected):
    r = hole_stress_concentration("ellipse", a, b, 90.0, 50.0)
    assert r.kt == pytest.approx(expected, rel=1e-12)
    assert r.peak_stress_mpa == pytest.approx(50.0 * expected, rel=1e-12)
    assert abs(r.peak_point_mm[0]) == pytest.approx(a, rel=1e-12)
    assert r.peak_point_mm[1] == pytest.approx(0.0, abs=1e-9)


def test_inglis_load_parallel_to_a_axis():
    r = hole_stress_concentration("ellipse", 20.0, 10.0, 0.0, 1.0)
    assert r.kt == pytest.approx(1.0 + 2.0 * 10.0 / 20.0, rel=1e-12)
    assert abs(r.peak_point_mm[1]) == pytest.approx(10.0, rel=1e-12)


def test_kirsch_distribution_at_the_edge():
    # Kirsch: sigma_theta / sigma = 1 - 2 cos 2(theta - beta) round a circle.
    for beta in (0.0, 30.0, 90.0):
        for theta in (0.0, 0.4, 1.3, 2.9):
            ratio = tangential_stress_ratio(theta, 1.0, 1.0, math.radians(beta))
            assert ratio == pytest.approx(1.0 - 2.0 * math.cos(2.0 * (theta - math.radians(beta))), abs=1e-12)


def test_equal_biaxial_superposition():
    a, b = 30.0, 10.0
    peak = max(
        tangential_stress_ratio(t, a, b, 0.0) + tangential_stress_ratio(t, a, b, math.pi / 2)
        for t in [i * math.pi / 2000 for i in range(2001)]
    )
    assert peak == pytest.approx(2.0 * a / b, rel=1e-9)


def test_pure_shear_superposition():
    # Pure shear tau = uniaxial +tau at 45 deg plus -tau at -45 deg. The sum is
    # -4 tau sin 2t / (1 + m^2 - 2 m cos 2t), whose largest magnitude is
    # 4 tau / (1 - m^2) = tau (a + b)^2 / (a b), with m = (a - b) / (a + b).
    a, b = 25.0, 10.0
    q = math.pi / 4
    peak = max(
        abs(tangential_stress_ratio(t, a, b, q) - tangential_stress_ratio(t, a, b, -q))
        for t in [i * math.pi / 20000 for i in range(20001)]
    )
    assert peak == pytest.approx((a + b) ** 2 / (a * b), rel=1e-7)


def test_inclined_load_peak_is_the_boundary_maximum():
    a, b, beta = 20.0, 8.0, 40.0
    r = hole_stress_concentration("ellipse", a, b, beta, 10.0)
    grid = max(
        tangential_stress_ratio(t, a, b, math.radians(beta))
        for t in [i * math.pi / 100000 for i in range(100001)]
    )
    assert r.kt == pytest.approx(grid, rel=1e-9)
    assert 1.0 + 2.0 * b / a < r.kt < 1.0 + 2.0 * a / b


def test_compressive_remote_stress_reports_both_extremes():
    r = hole_stress_concentration("circle", 5.0, None, 90.0, -100.0)
    assert r.peak_stress_mpa == pytest.approx(-300.0, rel=1e-12)
    assert r.max_tensile_stress_mpa == pytest.approx(100.0, rel=1e-12)


def test_finite_width_warning():
    # Load normal to the a-axis: the hole spans 2a = 40 mm across the plate.
    narrow = hole_stress_concentration("ellipse", 20.0, 10.0, 90.0, 1.0, plate_width_mm=150.0)
    wide = hole_stress_concentration("ellipse", 20.0, 10.0, 90.0, 1.0, plate_width_mm=250.0)
    assert narrow.hole_width_across_load_mm == pytest.approx(40.0, rel=1e-12)
    assert any("infinite-plate" in w for w in narrow.warnings)
    assert not any("infinite-plate" in w for w in wide.warnings)


@pytest.mark.parametrize(
    "args",
    [
        ("square", 10.0, None, 90.0, 1.0),
        ("circle", 10.0, 12.0, 90.0, 1.0),
        ("ellipse", 10.0, None, 90.0, 1.0),
        ("ellipse", -1.0, 2.0, 90.0, 1.0),
        ("ellipse", 1.0, 0.0, 90.0, 1.0),
        ("circle", 10.0, None, float("nan"), 1.0),
        ("circle", 10.0, None, 90.0, float("inf")),
    ],
)
def test_invalid_inputs_are_refused(args):
    with pytest.raises(ValueError):
        hole_stress_concentration(*args)


def test_plate_narrower_than_hole_is_refused():
    with pytest.raises(ValueError):
        hole_stress_concentration("circle", 10.0, None, 90.0, 1.0, plate_width_mm=15.0)


# Heywood (1952) finite-width fit for a central circular hole in a strip in
# tension, as given by the Hong Kong Polytechnic University AAE Virtual Lab page
# "Stress concentration" (section "Why the edge works hardest", item 3):
# Kt,net = 2 + (1 - d/W)^3 on the net-section stress, Kt = Kt,net / (1 - d/W) on
# the remote (gross) stress. Hand values:
# d/W = 0.5: Kt,net = 2 + 0.125 = 2.125, Kt = 2.125 / 0.5 = 4.25;
# d/W = 0.2: Kt,net = 2 + 0.512 = 2.512, Kt = 2.512 / 0.8 = 3.14.
@pytest.mark.parametrize("radius, width, kt_net, kt_gross", [(10.0, 40.0, 2.125, 4.25), (10.0, 100.0, 2.512, 3.14)])
def test_circle_heywood_finite_width_hand_values(radius, width, kt_net, kt_gross):
    r = hole_stress_concentration("circle", radius, None, 90.0, 100.0, plate_width_mm=width)
    assert r.kt_net_finite_width == pytest.approx(kt_net, rel=1e-12)
    assert r.kt_finite_width == pytest.approx(kt_gross, rel=1e-12)
    assert r.peak_stress_finite_width_mpa == pytest.approx(100.0 * kt_gross, rel=1e-12)
    # The infinite-plate Kirsch value is kept unchanged beside it.
    assert r.kt == pytest.approx(3.0, rel=1e-12)


def test_heywood_limits_small_hole_and_full_strip():
    # Small hole: the gross-stress Kt tends to the Kirsch 3; hole filling the
    # strip: the net-section Kt tends to 2 (limits stated by the same source).
    small = hole_stress_concentration("circle", 0.001, None, 90.0, 1.0, plate_width_mm=1000.0)
    assert small.kt_finite_width == pytest.approx(3.0, rel=1e-5)
    full = hole_stress_concentration("circle", 49.999, None, 90.0, 1.0, plate_width_mm=100.0)
    assert full.kt_net_finite_width == pytest.approx(2.0, rel=1e-9)


def test_heywood_beyond_stated_accuracy_range_warns():
    # The source states agreement within about 2 % of Howland up to d/W = 0.7.
    within = hole_stress_concentration("circle", 35.0, None, 90.0, 1.0, plate_width_mm=100.0)
    beyond = hole_stress_concentration("circle", 40.0, None, 90.0, 1.0, plate_width_mm=100.0)
    assert not any("Heywood" in w and "0.7" in w for w in within.warnings)
    assert any("Heywood" in w and "0.7" in w for w in beyond.warnings)


def test_ellipse_finite_width_is_not_established():
    r = hole_stress_concentration("ellipse", 20.0, 10.0, 90.0, 1.0, plate_width_mm=150.0)
    assert r.kt_finite_width is None
    assert r.kt_net_finite_width is None
    assert r.peak_stress_finite_width_mpa is None
    assert any("not established" in w for w in r.warnings)


def test_no_plate_width_gives_no_finite_width_values():
    r = hole_stress_concentration("circle", 10.0, None, 90.0, 1.0)
    assert r.kt_finite_width is None


def test_narrow_circle_warning_points_to_the_finite_width_value():
    r = hole_stress_concentration("circle", 10.0, None, 90.0, 1.0, plate_width_mm=60.0)
    assert any("kt_finite_width" in w for w in r.warnings)
