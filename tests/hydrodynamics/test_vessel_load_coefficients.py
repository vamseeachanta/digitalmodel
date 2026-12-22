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


def test_moments():
    assert vl.lever_moment(100.0, 12.0, 5.0) == pytest.approx(700.0)
    assert vl.offset_yaw_moment(3.0, 4.0, 2.0) == pytest.approx(10.0)


def test_radii_of_gyration_and_inertia():
    kxx, kyy, kzz = vl.radii_of_gyration(50.0, 300.0)
    assert (kxx, kyy, kzz) == pytest.approx((17.0, 75.0, 78.0))
    assert vl.mass_moment_of_inertia(1.0e8, 17.0) == pytest.approx(2.89e10)
