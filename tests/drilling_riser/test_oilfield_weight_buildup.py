"""Hand-worked checks for oilfield-unit riser weight build-up."""

import math

import pytest

from digitalmodel.drilling_riser import oilfield_weight_buildup as ow


def test_barrel_constant():
    # 42 gal * 231 in^3/gal / 1728 in^3/ft^3 = 5.614583 ft^3
    assert ow.FT3_PER_BBL == pytest.approx(5.614583, rel=1e-7, abs=0)


def test_steel_weight_per_foot_is_3_4_times_area():
    # 490 lb/ft^3 * 12 in / 1728 in^3/ft^3 = 3.4028 lb/ft per in^2
    assert ow.steel_weight_per_foot(10.0) == pytest.approx(34.0278, rel=1e-5, abs=0)


def test_fluid_column_weight():
    # 12 in bore, 1000 ft: pi/4 * 1 ft^2 * 1000 ft = 785.398163 ft^3 = 139.885387 bbl;
    # at 10 ppg: 139.885387 * 42 * 10 = 58 751.8626 lb (barrels not rounded)
    assert ow.fluid_column_weight(12.0, 0.0, 1000.0, 10.0) == pytest.approx(58751.8626, rel=1e-9, abs=0)


def test_closed_end_pipe_displaces_full_outside_volume():
    # 12 in OD, 10 in ID, 1000 ft, 8.55 ppg: 785.398 ft^3 / 5.614583 * 42 * 8.55 = 50 232.84 lb
    closed = ow.displaced_seawater_weight(12.0, 10.0, 1000.0, 8.55)
    assert closed == pytest.approx(-50232.8425, rel=1e-9, abs=0)
    # the bore does not change a closed-end displacement
    assert closed == pytest.approx(ow.displaced_seawater_weight(12.0, 0.0, 1000.0, 8.55), rel=1e-15, abs=0)


def test_flooded_pipe_displaces_wall_only():
    # pi/4 (1 - (10/12)^2) * 1000 = 239.983 ft^3 -> 15 348.92 lb at 8.55 ppg
    flooded = ow.displaced_seawater_weight(12.0, 10.0, 1000.0, 8.55, flooded=True)
    assert flooded == pytest.approx(-15348.9241, rel=1e-9, abs=0)
    # closed-end buoyancy = flooded buoyancy + seawater that would fill the bore
    bore = ow.fluid_column_weight(10.0, 0.0, 1000.0, 8.55)
    assert ow.displaced_seawater_weight(12.0, 10.0, 1000.0, 8.55) == pytest.approx(flooded - bore, rel=1e-12, abs=0)
    # a solid bar is the same either way
    assert ow.displaced_seawater_weight(12.0, 0.0, 1000.0, 8.55, flooded=True) == pytest.approx(
        ow.displaced_seawater_weight(12.0, 0.0, 1000.0, 8.55))


def test_closed_end_default_basis_is_64_lb_ft3():
    # 785.398163 ft^3 * 64 lb/ft^3 = 50 265.48 lb
    assert ow.displaced_seawater_weight(12.0, 10.0, 1000.0) == pytest.approx(-50265.4825, rel=1e-9, abs=0)


@pytest.mark.parametrize("flooded", [False, True])
def test_inner_diameter_above_outer_is_rejected(flooded):
    with pytest.raises(ValueError, match="exceeds outer"):
        ow.displaced_seawater_weight(10.0, 12.0, 1000.0, 8.55, flooded=flooded)
    with pytest.raises(ValueError, match="exceeds outer"):
        ow.annulus_area(10.0, 12.0)


def test_buoyancy_modules():
    # 24 in module on 12 in pipe, 10 ft: V = pi/4 (4 - 1) * 10 = 23.562 ft^3
    v = math.pi / 4 * 3.0 * 10.0
    assert ow.buoyancy_module_weight(24.0, 12.0, 10.0, 30.0, 2) == pytest.approx(2 * 30 * v)
    assert ow.buoyancy_module_net_upthrust(24.0, 12.0, 10.0, 30.0) == pytest.approx(-34 * v)


def test_seawater_basis():
    # 64 lb/ft^3 (USNA EN400: 1.99 slug/ft^3): 64 * 231 / 1728 = 8.5556 ppg, 64 / 144 = 0.44444 psi/ft
    assert ow.SEAWATER_PPG == pytest.approx(8.555556, rel=1e-7, abs=0)
    assert ow.SEAWATER_GRADIENT_PSI_FT == pytest.approx(0.444444444444, rel=1e-10, abs=0)
    assert ow.hydrostatic_head_pressure(1000.0, ow.SEAWATER_GRADIENT_PSI_FT) == pytest.approx(444.444444444, rel=1e-10, abs=0)
    # the ppg route agrees: 8.55 ppg * 7.480519 gal/ft^3 / 144 = 0.4441558 psi/ft
    assert ow.gradient_from_ppg(ow.SEAWATER_PPG) == pytest.approx(ow.SEAWATER_GRADIENT_PSI_FT, rel=1e-15, abs=0)
    assert ow.hydrostatic_head_pressure(1000.0, ow.gradient_from_ppg(8.55)) == pytest.approx(444.155844156, rel=1e-10, abs=0)


def test_freshwater_basis_is_separate():
    # 62.4 lb/ft^3 (USNA EN400: 1.94 slug/ft^3): 62.4 / 144 = 0.43333 psi/ft, 8.3417 ppg
    assert ow.FRESHWATER_GRADIENT_PSI_FT == pytest.approx(0.433333, rel=1e-6, abs=0)
    assert ow.FRESHWATER_PPG == pytest.approx(8.341667, rel=1e-6, abs=0)
    assert ow.hydrostatic_head_pressure(1000.0, ow.FRESHWATER_GRADIENT_PSI_FT) == pytest.approx(433.333333333, rel=1e-10, abs=0)
    assert ow.FRESHWATER_GRADIENT_PSI_FT < ow.SEAWATER_GRADIENT_PSI_FT


def test_hydrostatic_head_requires_a_gradient():
    with pytest.raises(TypeError):
        ow.hydrostatic_head_pressure(1000.0)  # type: ignore[call-arg]
    assert ow.hydrostatic_head_pressure(1000.0, 0.5, 1.1) == pytest.approx(550.0)


def test_tension_and_pressures():
    assert ow.top_tension(1.0e6, 1.25) == pytest.approx(1.25e6)
    assert ow.buoyancy_compensation(-2.0e5, 1.0e6) == pytest.approx(0.2)
    # 20 000 psi - 0.1 psi/ft * 30 000 ft = 17 000 psi
    assert ow.shut_in_surface_pressure(20000.0, 30000.0, 0.1) == pytest.approx(17000.0)
