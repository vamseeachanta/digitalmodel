"""Rack thermal budget and loss-of-cooling transient (#8059)."""

from __future__ import annotations

import math
import re
from pathlib import Path

import pytest

from digitalmodel.thermal.rack_thermal_budget import (
    NIST_WATER_ISOBAR_0101325_MPA,
    STANDARD_AIR_BTU_H_PER_CFM_F,
    liquid_class,
    rack_thermal_budget,
    water_properties,
)

BASE = dict(
    node_power_w=10_000.0,
    nodes_per_rack=10,
    rack_count=4,
    coolant_inlet_temp_c=30.0,
    coolant_flow_lpm_per_rack=120.0,
    liquid_capture_fraction=0.8,
    air_supply_temp_c=24.0,
)


def test_standard_air_coefficient_is_derived_as_1_08():
    # 0.075 lb/ft3 x 0.24 Btu/(lb F) x 60 min/h = 1.08 Btu/(h CFM F)
    assert STANDARD_AIR_BTU_H_PER_CFM_F == pytest.approx(1.08, abs=1e-12)


def test_water_properties_reproduce_nist_rows():
    p = water_properties(30.0)
    assert p["density_kg_m3"] == pytest.approx(995.649, abs=1e-9)
    assert p["cp_j_kgk"] == pytest.approx(4179.82, abs=1e-6)
    mid = water_properties(32.5)
    assert mid["density_kg_m3"] == pytest.approx((995.649 + 994.033) / 2, abs=1e-9)
    assert NIST_WATER_ISOBAR_0101325_MPA[0][0] == 10.0


def test_liquid_leg_energy_balance_hand_check():
    r = rack_thermal_budget(**BASE)
    assert r["rack_kw"] == pytest.approx(100.0)
    assert r["total_kw"] == pytest.approx(400.0)
    assert r["liquid_kw_per_rack"] == pytest.approx(80.0)
    assert r["air_kw_per_rack"] == pytest.approx(20.0)
    # Hand check: m = 995.649 kg/m3 x 0.120/60 m3/s; dT = 80 000 / (m x 4179.82)
    m = 995.649 * 0.120 / 60.0
    dt = 80_000.0 / (m * 4179.82)
    assert r["coolant_mass_flow_kg_s_per_rack"] == pytest.approx(m, rel=1e-12)
    assert r["coolant_dt_k"] == pytest.approx(dt, abs=1e-3)
    # Hand value: 80 000 / (995.649 x 0.002 x 4179.82) = 9.611610 K.
    assert r["coolant_dt_k"] == pytest.approx(9.6116, abs=1e-4)
    assert r["coolant_return_temp_c"] == pytest.approx(30.0 + dt, abs=1e-3)
    assert r["liquid_class"] == "W32"


def test_energy_closes_between_liquid_and_air_legs():
    r = rack_thermal_budget(**{**BASE, "liquid_capture_fraction": 0.63})
    assert r["liquid_kw_per_rack"] + r["air_kw_per_rack"] == pytest.approx(r["rack_kw"], abs=1e-12)
    assert r["energy_balance_residual_kw"] == pytest.approx(0.0, abs=1e-12)


def test_full_liquid_capture_leaves_zero_air_load():
    r = rack_thermal_budget(**{**BASE, "liquid_capture_fraction": 1.0}, server_air_dt_k=12.0,
                            air_cfm_per_rack=500.0)
    assert r["air_kw_per_rack"] == 0.0
    assert r["required_cfm_per_rack"] == 0.0
    assert r["mixed_air_dt_k"] == 0.0
    assert r["server_exhaust_temp_c"] == pytest.approx(24.0, abs=1e-12)
    assert r["server_inlet_temp_c"] == pytest.approx(24.0, abs=1e-12)


def test_air_leg_required_cfm_matches_1_08_rule():
    r = rack_thermal_budget(**BASE, server_air_dt_k=12.0, air_cfm_per_rack=1000.0)
    q_btu_h = 20_000.0 / 0.29307107  # W to Btu/h (IT Btu)
    cfm = q_btu_h / (1.08 * 12.0 * 1.8)
    assert r["required_cfm_per_rack"] == pytest.approx(cfm, rel=1e-5)
    assert r["mixed_air_dt_k"] == pytest.approx(12.0 * cfm / 1000.0, rel=1e-5)
    # 1000 CFM is below the 2925 CFM demand, so the servers recirculate their own
    # exhaust: inlet and exhaust both sit above the supply temperature.
    assert r["server_exhaust_temp_c"] == pytest.approx(59.104, abs=1e-3)
    assert r["server_inlet_temp_c"] == pytest.approx(59.104 - 12.0, abs=1e-3)
    # The servers draw about 2925 CFM; 1000 CFM supplied means recirculation.
    # Hand value: 20 000 W / 0.29307107 = 68 242.83 Btu/h; / (1.08 x 12 x 1.8) = 2925.361 CFM.
    assert cfm == pytest.approx(2925.36, abs=0.01)
    assert r["required_cfm_per_rack"] == pytest.approx(2925.36, abs=0.01)
    # RTI = 100 x 2925.361 / 1000 = 292.536 %; mixed dT = 12 x 2925.361 / 1000 = 35.104 K.
    assert r["rti_pct"] == pytest.approx(292.54, abs=0.01)
    assert r["mixed_air_dt_k"] == pytest.approx(35.104, abs=1e-3)
    assert r["air_flow_ratio"] == pytest.approx(1000.0 / cfm, rel=1e-5)
    assert r["rti_pct"] == pytest.approx(100.0 * cfm / 1000.0, rel=1e-5)
    assert r["recirculation_risk"] is True
    assert r["bypass_risk"] is False
    assert r["air_supply_class"] == "recommended"


def test_loss_of_cooling_adiabatic_time_matches_closed_form():
    r = rack_thermal_budget(**BASE, thermal_mass_j_per_k=2.0e6, trip_temp_c=60.0)
    t0 = r["coolant_return_temp_c"]
    expected = 2.0e6 * (60.0 - t0) / 80_000.0
    assert r["time_to_trip_s"] == pytest.approx(expected, abs=1e-3)


def test_loss_of_cooling_with_heat_loss_matches_closed_form():
    ua = 500.0
    r = rack_thermal_budget(**BASE, thermal_mass_j_per_k=2.0e6, trip_temp_c=60.0,
                            heat_loss_ua_w_per_k=ua)
    t0 = r["coolant_return_temp_c"]
    tau = 2.0e6 / ua
    # C dT/dt = P - UA (T - T0), T(0) = T0: T - T0 = (P/UA)(1 - exp(-t/tau))
    expected = -tau * math.log(1.0 - (60.0 - t0) * ua / 80_000.0)
    assert r["time_to_trip_s"] == pytest.approx(expected, abs=1e-3)
    # Residual check: the closed form reaches the trip temperature at that time.
    rise = 80_000.0 / ua * (1.0 - math.exp(-r["time_to_trip_s"] / tau))
    assert t0 + rise == pytest.approx(60.0, abs=1e-9)


def test_trip_never_reached_when_heat_loss_holds_temperature():
    r = rack_thermal_budget(**BASE, thermal_mass_j_per_k=2.0e6, trip_temp_c=60.0,
                            heat_loss_ua_w_per_k=10_000.0)
    assert r["time_to_trip_s"] is None
    assert "not reached" in r["time_to_trip_basis"]


def test_missing_inputs_are_not_established_and_review_block_empty():
    r = rack_thermal_budget(**BASE)
    assert r["required_cfm_per_rack"] is None
    assert r["time_to_trip_s"] is None
    assert "not established" in r["time_to_trip_basis"]
    assert r["review"] == []
    assert "screening" in r["notice"].lower()
    assert r["edition_basis"]


@pytest.mark.parametrize("t, cls", [(17.0, "W17"), (17.1, "W27"), (27.0, "W27"), (40.0, "W40"),
                                    (45.0, "W45"), (45.5, "W+")])
def test_liquid_class_by_supply_temperature(t, cls):
    assert liquid_class(t) == cls


@pytest.mark.parametrize("bad", [
    {"liquid_capture_fraction": 1.2},
    {"liquid_capture_fraction": -0.1},
    {"node_power_w": float("nan")},
    {"nodes_per_rack": 0},
    {"rack_count": 2.5},
    {"coolant_flow_lpm_per_rack": 0.0},
    {"coolant_inlet_temp_c": 80.0},
    {"air_supply_temp_c": True},
])
def test_invalid_inputs_raise(bad):
    with pytest.raises(ValueError):
        rack_thermal_budget(**{**BASE, **bad})


def test_other_coolant_needs_both_properties():
    with pytest.raises(ValueError):
        rack_thermal_budget(**BASE, coolant_density_kg_m3=1020.0)
    r = rack_thermal_budget(**{**BASE, "coolant_inlet_temp_c": 70.0},
                            coolant_density_kg_m3=1020.0, coolant_cp_j_kg_k=3900.0)
    m = 1020.0 * 0.120 / 60.0
    assert r["coolant_dt_k"] == pytest.approx(80_000.0 / (m * 3900.0), rel=1e-12)
    assert r["coolant_property_source"] == "caller"


def test_trip_temperature_at_or_below_start_is_rejected():
    with pytest.raises(ValueError):
        rack_thermal_budget(**BASE, thermal_mass_j_per_k=2.0e6, trip_temp_c=35.0)


# Codex review of PR #8072 (both findings confirmed against the merged code).

def test_bypass_separates_the_server_exhaust_from_the_mixed_room_return():
    """Supplying twice the server demand cannot cool the servers below their own rise."""
    demand = rack_thermal_budget(**BASE, server_air_dt_k=12.0,
                                 air_cfm_per_rack=1000.0)["required_cfm_per_rack"]
    r = rack_thermal_budget(**BASE, server_air_dt_k=12.0, air_cfm_per_rack=2.0 * demand)
    assert r["server_exhaust_temp_c"] == pytest.approx(24.0 + 12.0, abs=1e-9)
    assert r["mixed_air_dt_k"] == pytest.approx(6.0, rel=1e-9)
    assert r["mixed_return_temp_c"] == pytest.approx(30.0, rel=1e-9)
    assert r["bypass_risk"] is True
    assert "bypass" in r["air_balance_basis"]


def test_server_exhaust_is_not_established_without_the_server_rise():
    r = rack_thermal_budget(**BASE, air_cfm_per_rack=1000.0)
    assert r["server_exhaust_temp_c"] is None
    assert r["mixed_return_temp_c"] is not None


def test_a_near_adiabatic_heat_loss_converges_to_the_adiabatic_time():
    adiabatic = rack_thermal_budget(**BASE, thermal_mass_j_per_k=2.0e6,
                                    trip_temp_c=60.0)["time_to_trip_s"]
    for ua in (1.0e-13, 1.0e-12, 1.0e-9):
        t = rack_thermal_budget(**BASE, thermal_mass_j_per_k=2.0e6, trip_temp_c=60.0,
                                heat_loss_ua_w_per_k=ua)["time_to_trip_s"]
        assert t == pytest.approx(adiabatic, rel=1e-6), ua
        assert t > 0.0


def test_recirculation_puts_the_server_exhaust_at_the_mixed_return():
    """Below the demand CFM the servers breathe their own exhaust (Codex, #8103)."""
    demand = rack_thermal_budget(**BASE, server_air_dt_k=12.0,
                                 air_cfm_per_rack=1000.0)["required_cfm_per_rack"]
    r = rack_thermal_budget(**BASE, server_air_dt_k=12.0, air_cfm_per_rack=0.5 * demand)
    assert r["recirculation_risk"] is True
    assert r["server_exhaust_temp_c"] == pytest.approx(r["mixed_return_temp_c"], rel=1e-12)
    assert r["server_inlet_temp_c"] == pytest.approx(r["mixed_return_temp_c"] - 12.0, rel=1e-12)
    assert r["server_inlet_temp_c"] > 24.0
    assert "recirculat" in r["server_air_basis"]


def test_the_two_air_regimes_meet_at_the_demand_flow():
    demand = rack_thermal_budget(**BASE, server_air_dt_k=12.0,
                                 air_cfm_per_rack=1000.0)["required_cfm_per_rack"]
    at = rack_thermal_budget(**BASE, server_air_dt_k=12.0, air_cfm_per_rack=demand)
    just_under = rack_thermal_budget(**BASE, server_air_dt_k=12.0,
                                     air_cfm_per_rack=demand * (1 - 1e-9))
    just_over = rack_thermal_budget(**BASE, server_air_dt_k=12.0,
                                    air_cfm_per_rack=demand * (1 + 1e-9))
    for r in (at, just_under, just_over):
        assert r["server_exhaust_temp_c"] == pytest.approx(36.0, abs=1e-6)
        assert r["server_inlet_temp_c"] == pytest.approx(24.0, abs=1e-6)


def test_server_exhaust_needs_both_the_server_rise_and_the_supplied_flow():
    assert rack_thermal_budget(**BASE, server_air_dt_k=12.0)["server_exhaust_temp_c"] is None
    assert rack_thermal_budget(**BASE, air_cfm_per_rack=1000.0)["server_exhaust_temp_c"] is None
    for r in (rack_thermal_budget(**BASE, server_air_dt_k=12.0),
              rack_thermal_budget(**BASE, air_cfm_per_rack=1000.0)):
        assert "not established" in r["server_air_basis"]


@pytest.mark.parametrize("flow,ua,trip", [(90, 3000, 60.0), (125, 2000, 69.6)])
def test_trip_at_heat_loss_asymptote_is_unreachable(flow, ua, trip):
    # T_inf = 20 + 80000 / (flow / 60 * 4000) + 80000 / UA.
    r = rack_thermal_budget(
        **{**BASE, "coolant_inlet_temp_c": 20, "coolant_flow_lpm_per_rack": flow},
        coolant_density_kg_m3=1000, coolant_cp_j_kg_k=4000, thermal_mass_j_per_k=2e6,
        trip_temp_c=trip, heat_loss_ua_w_per_k=ua,
    )
    assert r["time_to_trip_s"] is None
    assert "not reached" in r["time_to_trip_basis"]


@pytest.mark.parametrize("temp,expected", [(1, "outside W classes"), (2, "W17")])
def test_facility_water_lower_limit(temp, expected):
    # ASHRAE TC 9.9 fifth edition reference card p. 8 (AIC-03 S61).
    r = rack_thermal_budget(**{**BASE, "coolant_inlet_temp_c": temp},
                            coolant_density_kg_m3=1020, coolant_cp_j_kg_k=3900)
    assert r["liquid_class"] == liquid_class(temp) == expected


def test_liquid_class_source_identifies_the_renamed_classes():
    source = rack_thermal_budget(**BASE)["edition_basis"][0]
    assert "2021" in source and "reference card p. 8" in source
    assert "S61" in source and "assumed" in source


@pytest.mark.parametrize("rise", [7, 9, 19])
def test_exact_demand_has_no_recirculation_or_bypass(rise):
    demand = rack_thermal_budget(**BASE, server_air_dt_k=rise)["required_cfm_per_rack"]
    r = rack_thermal_budget(**BASE, server_air_dt_k=rise, air_cfm_per_rack=demand)
    assert r["server_inlet_temp_c"] == pytest.approx(24.0)
    assert r["mixed_return_temp_c"] == pytest.approx(24.0 + rise)
    assert r["server_exhaust_temp_c"] == pytest.approx(24.0 + rise)
    assert "balanced" in r["server_air_basis"]
    assert r["rti_pct"] == 100.0
    assert r["recirculation_risk"] is r["bypass_risk"] is False


WORKED_EXAMPLE = (Path(__file__).resolve().parents[2] / "docs" / "domains" / "thermal"
                  / "rack-thermal-budget-worked-example.md")


def _worked_trip_rows() -> list[tuple[float, str]]:
    text = WORKED_EXAMPLE.read_text(encoding="utf-8")
    block = text.split("## Time to trip", 1)[1].split("Table 1", 1)[0]
    rows = re.findall(r"^\|\s*([-0-9.e]+)\s*\|\s*([-0-9.]+)\s*\|\s*$", block, flags=re.M)
    return [(float(ua), t) for ua, t in rows]


def test_the_adiabatic_trip_time_matches_the_hand_value():
    # 30 + 80 000 / (995.649 x 0.002 x 4179.82) = 39.611610203 degC;
    # 2e6 x (60 - 39.611610203) / 80 000 = 509.709745 s (the #8103 text printed 509.700 s).
    for ua in (0.0, 1.0e-13, 1.0e-12, 1.0e-9):
        t = rack_thermal_budget(**BASE, thermal_mass_j_per_k=2.0e6, trip_temp_c=60.0,
                                heat_loss_ua_w_per_k=ua)["time_to_trip_s"]
        assert t == pytest.approx(509.709745, rel=1e-9), ua


def test_the_published_worked_example_matches_the_function_at_its_printed_precision():
    rows = _worked_trip_rows()
    assert [ua for ua, _ in rows] == [0.0, 1.0e-13, 1.0e-12, 1.0e-9, 500.0]
    for ua, printed in rows:
        t = rack_thermal_budget(**BASE, thermal_mass_j_per_k=2.0e6, trip_temp_c=60.0,
                                heat_loss_ua_w_per_k=ua)["time_to_trip_s"]
        assert printed == f"{t:.3f}", (ua, printed, t)
