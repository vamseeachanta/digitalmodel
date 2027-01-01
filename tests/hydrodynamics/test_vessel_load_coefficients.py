"""Hand-worked checks for quadratic wind/current load coefficients."""

import math

import pytest

from digitalmodel.hydrodynamics import vessel_load_coefficients as vl


def test_force_and_yaw_coefficients():
    # wind: 0.5 * 0.9 * 1.225 * 1000 m^2 = 551.25 N/(m/s)^2
    assert vl.force_coefficient(0.9, 1.225, 1000.0) == pytest.approx(551.25)
    assert vl.wind_yaw_coefficient(0.1, 1.225, 1000.0, 200.0) == pytest.approx(12250.0)
    # current: 0.5 * 0.05 * 1025 * 200 * 10 = 51 250
    assert vl.current_force_coefficient(0.05, 1025.0, 200.0, 10.0) == pytest.approx(51250.0)
    assert vl.current_yaw_coefficient(0.05, 1025.0, 200.0, 10.0) == pytest.approx(51250.0 * 200.0)


def test_heading_components():
    cx, cy = vl.heading_force_coefficients(1.2, 1000.0, 2.0, 30.0)
    # 0.5 * 1.2 * 1000 * 2 = 1200; cos 30 = 0.866025, sin 30 = 0.5
    assert cx == pytest.approx(1200.0 * math.sqrt(3) / 2)
    assert cy == pytest.approx(600.0)


def test_lever_moment():
    assert vl.lever_moment(100.0, 12.0, 5.0) == pytest.approx(700.0)


def test_signed_yaw_moment_is_the_cross_product():
    # (3, 4) N at x = 2 m on the centreline: N = x Fy - y Fx = 2 * 4 = 8 N m
    assert vl.offset_yaw_moment(3.0, 4.0, 2.0) == pytest.approx(8.0)
    # reversing the force reverses the moment
    assert vl.offset_yaw_moment(-3.0, -4.0, 2.0) == pytest.approx(-8.0)
    # an offset aft of midships reverses it too
    assert vl.offset_yaw_moment(3.0, 4.0, -2.0) == pytest.approx(-8.0)
    # a purely axial force on the centreline gives no yaw
    assert vl.offset_yaw_moment(3.0, 0.0, 2.0) == 0.0
    # transverse offset: at (2, 1) m, N = 2 * 4 - 1 * 3 = 5 N m
    assert vl.offset_yaw_moment(3.0, 4.0, 2.0, 1.0) == pytest.approx(5.0)
    # a force whose line passes through midships gives no yaw: (2, 1) N at (4, 2) m
    assert vl.offset_yaw_moment(2.0, 1.0, 4.0, 2.0) == pytest.approx(0.0, abs=1e-12)


def test_radii_of_gyration_and_inertia():
    kxx, kyy, kzz = vl.radii_of_gyration(50.0, 300.0)
    assert (kxx, kyy, kzz) == pytest.approx((17.0, 75.0, 78.0))
    assert vl.mass_moment_of_inertia(1.0e8, 17.0) == pytest.approx(2.89e10)


@pytest.mark.parametrize("fn,args", [
    (vl.current_force_coefficient, (1, 1025, 100, -8)),
    (vl.mass_moment_of_inertia, (1e7, False)),
    (vl.force_coefficient, (1, math.inf, 100)),
    (vl.radii_of_gyration, (True, 100)),
])
def test_invalid_physical_load_inputs(fn, args):
    with pytest.raises((TypeError, ValueError)):
        fn(*args)
    assert vl.current_force_coefficient(-1, 1025, 100, 8) == -410000
    assert vl.mass_moment_of_inertia(1e7, 10) == 1e9
