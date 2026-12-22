"""Hand-worked checks for oilfield-unit riser weight build-up."""

import math

import pytest

from digitalmodel.drilling_riser import oilfield_weight_buildup as ow


def test_barrel_constant():
    # 42 gal * 231 in^3/gal / 1728 in^3/ft^3 = 5.614583 ft^3
    assert ow.FT3_PER_BBL == pytest.approx(5.614583, rel=1e-7)


def test_steel_weight_per_foot_is_3_4_times_area():
    # 490 lb/ft^3 * 12 in / 1728 in^3/ft^3 = 3.4028 lb/ft per in^2
    assert ow.steel_weight_per_foot(10.0) == pytest.approx(34.0278, rel=1e-5)


def test_fluid_column_weight():
    # 12 in bore, 1000 ft: pi/4 * 1 ft^2 * 1000 ft = 785.398 ft^3 = 139.885 bbl;
    # at 10 ppg: 139.885 * 42 * 10 = 58 751.7 lb
    assert ow.fluid_column_weight(12.0, 0.0, 1000.0, 10.0) == pytest.approx(58751.7, rel=1e-5)
    assert ow.displaced_seawater_weight(12.0, 0.0, 1000.0, 10.0) == pytest.approx(-58751.7, rel=1e-5)


def test_buoyancy_modules():
    # 24 in module on 12 in pipe, 10 ft: V = pi/4 (4 - 1) * 10 = 23.562 ft^3
    v = math.pi / 4 * 3.0 * 10.0
    assert ow.buoyancy_module_weight(24.0, 12.0, 10.0, 30.0, 2) == pytest.approx(2 * 30 * v)
    assert ow.buoyancy_module_net_upthrust(24.0, 12.0, 10.0, 30.0) == pytest.approx(-34 * v)


def test_tension_and_pressures():
    assert ow.top_tension(1.0e6, 1.25) == pytest.approx(1.25e6)
    assert ow.buoyancy_compensation(-2.0e5, 1.0e6) == pytest.approx(0.2)
    # 20 000 psi - 0.1 psi/ft * 30 000 ft = 17 000 psi
    assert ow.shut_in_surface_pressure(20000.0, 30000.0, 0.1) == pytest.approx(17000.0)
    assert ow.hydrostatic_head_pressure(1000.0) == pytest.approx(433.0)
