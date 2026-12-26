# ABOUTME: Non-finite input guards for the alt-fuel fuel chain (issue #6063):
# ABOUTME: NaN / inf must be refused, finite and NumPy integer inputs accepted.
"""NaN and inf inputs to the fuel-chain functions are refused (issue #6063).

Every comparison with NaN is false, so a sign check such as
``if distance_nm <= 0.0`` lets NaN through and NaN flows into the fuel mass
and tank volume. Each guarded input is tested with NaN and +inf; finite
NumPy integer inputs must still give the same numbers as Python floats.
"""

import math

import numpy as np
import pytest

from digitalmodel.alt_fuel_ship_sizing import (
    PortLeg,
    SeaLeg,
    TankParameters,
    electrical_power_kw,
    endurance_hours,
    fuel_mass_flow_kg_per_h,
    shaft_power_at_speed,
    size_fuel_chain,
)
from digitalmodel.alt_fuel_ship_sizing.trade_study import TradeStudyInputs

NAN = float("nan")
INF = float("inf")
NON_FINITE = [NAN, INF, -INF, np.float64("nan")]

TANK = TankParameters(insulation_heat_flux_w_per_m2=1.5)
TRADE = TradeStudyInputs(
    distance_nm=4000.0,
    reference_speed_kn=12.0,
    reference_shaft_power_kw=4750.0,
    hotel_load_kw=500.0,
    eta_electric_drivetrain=0.95,
    eta_fuel_cell_lhv=0.50,
    tank=TANK,
)


@pytest.mark.parametrize("bad", NON_FINITE)
@pytest.mark.parametrize("arg", ["distance_nm", "speed_kn"])
def test_endurance_hours_refuses_non_finite(arg, bad):
    kwargs = {"distance_nm": 4000.0, "speed_kn": 12.0, arg: bad}
    with pytest.raises(ValueError, match=arg):
        endurance_hours(**kwargs)


@pytest.mark.parametrize("bad", NON_FINITE)
@pytest.mark.parametrize("arg", ["shaft_power_kw", "hotel_load_kw"])
def test_electrical_power_refuses_non_finite(arg, bad):
    kwargs = {
        "shaft_power_kw": 4750.0,
        "hotel_load_kw": 500.0,
        "eta_electric_drivetrain": 0.95,
        arg: bad,
    }
    with pytest.raises(ValueError, match=arg):
        electrical_power_kw(**kwargs)


@pytest.mark.parametrize("bad", NON_FINITE)
@pytest.mark.parametrize("arg", ["electrical_demand_kw", "lhv_mj_per_kg"])
def test_fuel_mass_flow_refuses_non_finite(arg, bad):
    kwargs = {
        "electrical_demand_kw": 5500.0,
        "eta_fuel_cell_lhv": 0.5,
        "lhv_mj_per_kg": 120.0,
        arg: bad,
    }
    with pytest.raises(ValueError, match=arg):
        fuel_mass_flow_kg_per_h(**kwargs)


@pytest.mark.parametrize("bad", NON_FINITE)
def test_shaft_power_at_speed_refuses_non_finite_speed(bad):
    with pytest.raises(ValueError, match="speed_kn"):
        shaft_power_at_speed(TRADE, bad)


@pytest.mark.parametrize("bad", NON_FINITE)
@pytest.mark.parametrize("arg", ["distance_nm", "speed_kn", "shaft_power_kw"])
def test_sea_leg_refuses_non_finite(arg, bad):
    kwargs = {"distance_nm": 4000.0, "speed_kn": 12.0, arg: bad}
    with pytest.raises(ValueError, match=f"SeaLeg.{arg}"):
        SeaLeg(**kwargs)


@pytest.mark.parametrize("bad", NON_FINITE)
def test_port_leg_refuses_non_finite(bad):
    with pytest.raises(ValueError, match="PortLeg.dwell_h"):
        PortLeg(dwell_h=bad)


def test_size_fuel_chain_refuses_nan_distance():
    with pytest.raises(ValueError, match="distance_nm"):
        size_fuel_chain(
            distance_nm=NAN,
            speed_kn=12.0,
            shaft_power_kw=4750.0,
            hotel_load_kw=500.0,
            eta_electric_drivetrain=0.95,
            eta_fuel_cell_lhv=0.50,
            tank=TANK,
        )


def test_sign_checks_unchanged():
    """Zero power and zero hotel load are still allowed; zero distance is not."""
    assert electrical_power_kw(0.0, 0.0, 0.95) == 0.0
    assert fuel_mass_flow_kg_per_h(0.0, 0.5) == 0.0
    assert SeaLeg(distance_nm=10.0, speed_kn=10.0, shaft_power_kw=0.0).duration_h == 1.0
    with pytest.raises(ValueError, match="distance_nm"):
        endurance_hours(0.0, 12.0)
    with pytest.raises(ValueError, match="shaft_power_kw"):
        electrical_power_kw(-1.0, 0.0, 0.95)


def test_missing_value_is_refused():
    """A missing (None) input is refused, not turned into a number."""
    with pytest.raises((TypeError, ValueError)):
        endurance_hours(None, 12.0)
    with pytest.raises((TypeError, ValueError)):
        SeaLeg(distance_nm=None, speed_kn=12.0)


@pytest.mark.parametrize("int_type", [np.int32, np.int64, int])
def test_integer_inputs_match_float_inputs(int_type):
    # 4000 nm / 12 kn = 333.333... h
    assert endurance_hours(int_type(4000), int_type(12)) == pytest.approx(
        4000.0 / 12.0, rel=1e-12
    )
    # 4750 / 0.95 + 500 = 5500 kW
    assert electrical_power_kw(int_type(4750), int_type(500), 0.95) == pytest.approx(
        5500.0, rel=1e-12
    )
    # 5500 / 0.5 * 3.6 / 120 = 330 kg/h
    assert fuel_mass_flow_kg_per_h(
        int_type(5500), 0.5, int_type(120)
    ) == pytest.approx(330.0, rel=1e-12)
    # cube law at the reference speed returns the reference power
    assert shaft_power_at_speed(TRADE, int_type(12)) == pytest.approx(4750.0, rel=1e-12)
    assert SeaLeg(
        distance_nm=int_type(120), speed_kn=int_type(12), shaft_power_kw=int_type(0)
    ).duration_h == pytest.approx(10.0, rel=1e-12)
    assert PortLeg(dwell_h=int_type(24)).dwell_h == 24
    assert math.isfinite(
        size_fuel_chain(
            distance_nm=int_type(4000),
            speed_kn=int_type(12),
            shaft_power_kw=int_type(4750),
            hotel_load_kw=int_type(500),
            eta_electric_drivetrain=0.95,
            eta_fuel_cell_lhv=0.50,
            tank=TANK,
        ).required_fuel_mass_kg
    )
