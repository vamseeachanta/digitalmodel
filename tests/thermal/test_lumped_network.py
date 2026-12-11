"""Independent scalar and system hand checks for steady thermal networks."""

import doctest
import math
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.thermal import lumped_network as net


def test_plane_wall_and_cylindrical_shell():
    assert net.plane_wall_resistance(0.04, 2, 0.1) == pytest.approx(0.2)
    # A radius ratio of two gives ln(2)/(2*pi*4*0.5).
    assert net.cylinder_resistance(0.05, 0.1, 4, 0.5) == pytest.approx(0.0551589)


def test_network_and_signed_temperature_rise():
    branch = net.parallel_resistance(6, 3)
    assert branch == pytest.approx(2)
    assert net.series_resistance(1, branch) == pytest.approx(3)
    assert net.node_temperature(20, -5, 3) == 5
    assert net.node_temperature(20, 0, 3) == 20


def test_fixed_width_heat_load_and_resistance():
    assert net.node_temperature(25, np.int8(50), np.int8(3)) == 175


def test_fixed_width_conductivity_and_area():
    assert net.plane_wall_resistance(0.02, np.uint8(200), np.uint8(2)) == pytest.approx(
        0.00005
    )


def test_ideal_thermal_contact():
    assert net.parallel_resistance(0, 2) == 0
    assert net.series_resistance(0, 2) == 2


def test_rectangular_fin_at_unit_dimensionless_length():
    # Cross section 0.01 x 0.01 m, perimeter 0.04 m, m = 10/m.
    assert net.fin_efficiency(0.1, 0.01, 0.01, 100, 25) == pytest.approx(0.761594)


def test_fin_and_array_reject_large_transverse_biot_number():
    fin = (0.025, 0.020, 0.004, 15, 5000)
    with pytest.raises(ValueError, match="Biot"):
        net.fin_efficiency(*fin)
    with pytest.raises(ValueError, match="Biot"):
        net.fin_array_resistance(1, 0.01, *fin)


def test_fin_transverse_biot_limit_is_exclusive():
    # A unit square has A_c/P = 1/4, so h = 0.4 gives Bi = 0.1 at k = 1.
    assert net.fin_efficiency(1, 1, 1, 1, math.nextafter(0.4, 0)) > 0
    with pytest.raises(ValueError, match="Biot"):
        net.fin_efficiency(1, 1, 1, 1, 0.4)


@pytest.mark.parametrize(
    ("mode", "expected"), [("heating", 55.02893), ("cooling", 57.02709)]
)
def test_dittus_boelter_fluid_heating_or_cooling(mode, expected):
    result = net.dittus_boelter(20_000, 0.7, 0.026, 0.01, 0.2, fluid_mode=mode)
    assert result.nusselt == pytest.approx(expected)
    assert result.h_w_m2k == pytest.approx(2.6 * expected)
    assert result.correlation == "Dittus-Boelter"
    assert all(
        any(key in item for item in result.validity) for key in ("Re", "Pr", "L/Dh")
    )


def test_gnielinski_uses_darcy_factor_and_natural_log():
    # Smooth tube: f = 0.0179920 for Re = 100000.
    result = net.gnielinski(100_000, 7, 0.6, 0.05, 1)
    assert result.nusselt == pytest.approx(599.0662)
    assert result.h_w_m2k == pytest.approx(7188.795)
    assert result.correlation == "Gnielinski"
    assert len(result.validity) == 3


@pytest.mark.parametrize(
    ("correlation", "kwargs"),
    [(net.dittus_boelter, {"fluid_mode": "heating"}), (net.gnielinski, {})],
)
def test_duct_aspect_ratio_allows_one_rounding_step(correlation, kwargs):
    result = correlation(20_000, 0.7, 0.026, 0.0105, 0.105, **kwargs)
    assert result.nusselt > 0
    two_steps_below = math.nextafter(math.nextafter(10, 0), 0)
    with pytest.raises(ValueError, match="L/Dh"):
        correlation(20_000, 0.7, 0.026, 1, two_steps_below, **kwargs)


@pytest.mark.parametrize(
    ("correlation", "reynolds", "expected"),
    [
        (net.flat_plate_laminar, 10_000, 58.95683),
        (net.flat_plate_turbulent, 1_000_000, 1299.48495),
        (net.flat_plate_turbulent, 20_000_000, 21998.14),
    ],
)
def test_mean_isothermal_plate(correlation, reynolds, expected):
    result = correlation(reynolds, 0.7, 0.026, 0.5)
    assert result.nusselt == pytest.approx(expected)
    assert result.h_w_m2k == pytest.approx(expected * 0.052)
    assert all(any(key in item for item in result.validity) for key in ("Re", "Pr"))


def test_finned_duct_base_and_junction():
    # Eleven 5 x 25 mm channels. Dh = 8.33333 mm, wetted on four sides.
    duct = net.dittus_boelter(20_000, 0.7, 0.026, 1 / 120, 0.2, fluid_mode="heating")
    assert duct.h_w_m2k == pytest.approx(171.69025)
    # Ten fins, each with 0.01005 m2 of lateral area. Exposed base = 0.011 m2.
    r_sink = net.fin_array_resistance(10, 0.011, 0.025, 0.2, 0.001, 200, duct.h_w_m2k)
    assert r_sink == pytest.approx(0.06755094)
    assert net.node_temperature(25, 100, r_sink) == pytest.approx(31.755094)
    assert net.node_temperature(
        25, 100, net.series_resistance(0.2, r_sink)
    ) == pytest.approx(51.755094)


@pytest.mark.parametrize(
    ("call", "field"),
    [
        (lambda: net.dittus_boelter(9999, 1, 1, 1, 10, fluid_mode="heating"), "Re"),
        (lambda: net.dittus_boelter(10000, 161, 1, 1, 10, fluid_mode="heating"), "Pr"),
        (lambda: net.dittus_boelter(10000, 1, 1, 1, 9, fluid_mode="heating"), "L/Dh"),
        (
            lambda: net.dittus_boelter(10000, 1, 1, 1, 10, fluid_mode="hot"),
            "fluid_mode",
        ),
        (lambda: net.gnielinski(2999, 1, 1, 1, 10), "Re"),
        (lambda: net.gnielinski(5_000_001, 1, 1, 1, 10), "Re"),
        (lambda: net.gnielinski(5000, 0.49, 1, 1, 10), "Pr"),
        (lambda: net.gnielinski(5000, 1, 1, 1, 9), "L/Dh"),
        (lambda: net.flat_plate_laminar(500_001, 1, 1, 1), "Re"),
        (lambda: net.flat_plate_laminar(1000, 0.59, 1, 1), "Pr"),
        (lambda: net.flat_plate_turbulent(499_999, 1, 1, 1), "Re"),
        (lambda: net.flat_plate_turbulent(100_000_001, 1, 1, 1), "Re"),
        (lambda: net.flat_plate_turbulent(1_000_000, 61, 1, 1), "Pr"),
        (lambda: net.flat_plate_turbulent(math.nan, 1, 1, 1), "Re"),
    ],
)
def test_correlation_rejects_out_of_range(call, field):
    with pytest.raises(ValueError, match=field):
        call()


@pytest.mark.parametrize(
    ("call", "field"),
    [
        (lambda: net.series_resistance(), "resistance"),
        (lambda: net.parallel_resistance(0, -1), "resistance"),
        (lambda: net.cylinder_resistance(2, 1, 1, 1), "outer_radius"),
        (lambda: net.plane_wall_resistance(1, 0, 1), "conductivity"),
        (lambda: net.fin_efficiency(1, 0, 1, 1, 1), "width"),
        (lambda: net.fin_array_resistance(1.5, 1, 1, 1, 1, 1, 1), "fin_count"),
        (lambda: net.fin_array_resistance(1, -1, 1, 1, 1, 1, 1), "exposed_base_area"),
        (lambda: net.node_temperature(20, math.inf, 1), "heat_load"),
    ],
)
def test_invalid_physical_inputs(call, field):
    with pytest.raises(ValueError, match=field):
        call()


@pytest.mark.parametrize(
    "call",
    [
        lambda: net.dittus_boelter(10_000, 0.6, 1, 1, 10, fluid_mode="heating"),
        lambda: net.dittus_boelter(10_000, 160, 1, 1, 10, fluid_mode="cooling"),
        lambda: net.gnielinski(3000, 0.5, 1, 1, 10),
        lambda: net.gnielinski(5_000_000, 2000, 1, 1, 10),
        lambda: net.flat_plate_laminar(math.nextafter(100, math.inf), 1, 1, 1),
        lambda: net.flat_plate_laminar(500_000, 0.6, 1, 1),
        lambda: net.flat_plate_turbulent(500_000, 0.6, 1, 1),
        lambda: net.flat_plate_turbulent(100_000_000, 60, 1, 1),
    ],
)
def test_inclusive_correlation_limits(call):
    assert call().nusselt > 0


@pytest.mark.parametrize("count", [np.int64(2), np.uint32(2)])
def test_integral_scalar_fin_count(count):
    geometry = (0.01, 0.025, 0.2, 0.001, 200, 25)
    assert net.fin_array_resistance(count, *geometry) == net.fin_array_resistance(
        2, *geometry
    )


@pytest.mark.parametrize("count", [True, np.bool_(False), np.int64(-1)])
def test_boolean_and_negative_fin_counts_are_rejected(count):
    with pytest.raises(ValueError, match="fin_count"):
        net.fin_array_resistance(count, 1, 1, 1, 1, 1, 1)


def test_unfinned_base():
    assert net.fin_array_resistance(0, 0.1, 0, 0, 0, 0, 25) == pytest.approx(0.4)
    with pytest.raises(ValueError, match="h must"):
        net.fin_array_resistance(0, 0.1, 0, 0, 0, 0, 0)
    with pytest.raises(ValueError, match="effective_area"):
        net.fin_array_resistance(0, 0, 1, 1, 1, 1, 25)


@pytest.mark.parametrize("reynolds", [0, 1, 25, 26, 100])
def test_laminar_plate_rejects_low_reynolds(reynolds):
    with pytest.raises(ValueError, match="Re"):
        net.flat_plate_laminar(reynolds, 0.7, 0.026, 0.01)


def test_readme_worked_example():
    readme = Path(net.__file__).with_name("README.md")
    result = doctest.testfile(str(readme), module_relative=False, encoding="utf-8")
    assert result.attempted >= 8
    assert result.failed == 0
