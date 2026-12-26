"""Rack thermal budget and loss-of-cooling transient (issue #8059).

Published values: NIST Chemistry WebBook SRD 69, water, isobar 0.101325 MPa:
30 degC density 995.649 kg/m3, cp 4.17982 J/(g K). The air-side coefficient
1.08 BTU/(h CFM degF) is rho cp 60 for standard air (0.075 lb/ft3, 0.24
BTU/(lb degF)); the module derives it rather than asserting it.
"""

from __future__ import annotations

import math

import pytest

from digitalmodel.thermal.rack_thermal_budget import (
    AIR_COEFF_BTU_H_CFM_F,
    STD_AIR_CP_J_KGK,
    STD_AIR_DENSITY_KG_M3,
    ashrae_air_class,
    ashrae_liquid_class,
    loss_of_cooling_time_s,
    rack_thermal_budget,
    water_properties,
)

CFM_M3_S = 0.3048**3 / 60.0


def test_air_coefficient_derived_is_1_08():
    assert AIR_COEFF_BTU_H_CFM_F == pytest.approx(1.08, abs=1e-12)
    # the same coefficient in SI: rho cp in W/((m3/s) K)
    si = 1.08 * 1055.05585262 / 3600.0 / CFM_M3_S / (5.0 / 9.0)
    assert STD_AIR_DENSITY_KG_M3 * STD_AIR_CP_J_KGK == pytest.approx(si, rel=1e-12)


def test_water_properties_nist_rows():
    w = water_properties(30.0)
    assert w["density_kg_m3"] == pytest.approx(995.649)
    assert w["cp_j_kgk"] == pytest.approx(4179.82)
    w = water_properties(32.5)  # linear between 30 and 35 degC rows
    assert w["density_kg_m3"] == pytest.approx((995.649 + 994.033) / 2)
    with pytest.raises(ValueError):
        water_properties(60.0)


def _case(**kw):
    args = dict(node_power_w=1000.0, nodes_per_rack=32, rack_count=2,
                coolant_inlet_temp_c=30.0, coolant_flow_lpm_per_rack=40.0,
                liquid_capture_fraction=0.8, air_supply_temp_c=24.0)
    args.update(kw)
    return rack_thermal_budget(**args)


def test_liquid_leg_energy_balance():
    r = _case()
    assert r["rack_kw"] == pytest.approx(32.0)
    assert r["total_kw"] == pytest.approx(64.0)
    m = 40.0 / 60000.0 * 995.649
    dt = 25600.0 / (m * 4179.82)
    assert r["liquid"]["heat_kw_per_rack"] == pytest.approx(25.6)
    assert r["liquid"]["delta_t_k"] == pytest.approx(dt, rel=1e-12)
    assert r["liquid"]["return_temp_c"] == pytest.approx(30.0 + dt, rel=1e-12)


def test_energy_closes_between_legs():
    r = _case(air_cfm_per_rack=1000.0, air_delta_t_design_k=11.0)
    assert r["liquid"]["heat_kw_per_rack"] + r["air"]["heat_kw_per_rack"] == pytest.approx(r["rack_kw"])
    q_air = 6400.0
    v = 1000.0 * CFM_M3_S
    assert r["air"]["delta_t_k"] == pytest.approx(
        q_air / (STD_AIR_DENSITY_KG_M3 * STD_AIR_CP_J_KGK * v), rel=1e-12)
    # IP check: dT[F] = Q[BTU/h] / (1.08 CFM)
    dt_f = q_air * 3600.0 / 1055.05585262 / (1.08 * 1000.0)
    assert r["air"]["delta_t_k"] == pytest.approx(dt_f * 5.0 / 9.0, rel=1e-12)
    req = q_air / (STD_AIR_DENSITY_KG_M3 * STD_AIR_CP_J_KGK * 11.0) / CFM_M3_S
    assert r["air"]["required_cfm_per_rack"] == pytest.approx(req, rel=1e-12)
    assert r["air"]["airflow_ratio"] == pytest.approx(1000.0 / req)
    assert r["air"]["bypass_risk"] is (1000.0 > req)
    assert r["air"]["recirculation_risk"] is (1000.0 < req)


def test_full_liquid_capture_leaves_zero_air_load():
    r = _case(liquid_capture_fraction=1.0, air_cfm_per_rack=500.0)
    assert r["air"]["heat_kw_per_rack"] == 0.0
    assert r["air"]["delta_t_k"] == 0.0


def test_loss_of_cooling_closed_form():
    # adiabatic: t = C dT / P
    assert loss_of_cooling_time_s(32000.0, 2.0e6, 40.0, 60.0) == pytest.approx(1250.0, rel=1e-12)
    # with residual conductance UA: t = -tau ln(1 - dT UA / P)
    c, ua, p = 2.0e6, 800.0, 32000.0
    t = -(c / ua) * math.log(1.0 - 20.0 * ua / p)
    assert loss_of_cooling_time_s(p, c, 40.0, 60.0, ua) == pytest.approx(t, abs=1e-3)
    # limit above the asymptote never reached
    assert loss_of_cooling_time_s(p, c, 40.0, 90.0, ua) is None


def test_screen_returns_time_to_trip_with_thermal_mass():
    r = _case(thermal_mass_j_per_k=2.0e6, trip_temp_c=60.0)
    t0 = r["liquid"]["return_temp_c"]
    assert r["loss_of_cooling"]["initial_temp_c"] == pytest.approx(t0)
    assert r["loss_of_cooling"]["time_to_trip_s"] == pytest.approx(2.0e6 * (60.0 - t0) / 32000.0)
    assert _case()["loss_of_cooling"] is None


def test_ashrae_classes():
    assert ashrae_air_class(24.0) == "recommended"
    assert ashrae_air_class(30.0) == "A1"
    assert ashrae_air_class(34.0) == "A2"
    assert ashrae_air_class(38.0) == "A3"
    assert ashrae_air_class(44.0) == "A4"
    assert ashrae_air_class(47.0) == "outside A4"
    assert ashrae_liquid_class(17.0) == "W17"
    assert ashrae_liquid_class(30.0) == "W32"
    assert ashrae_liquid_class(38.0) == "W40"
    assert ashrae_liquid_class(50.0) == "W+"
    r = _case()
    assert r["ashrae"]["air_supply_class"] == "recommended"
    assert r["ashrae"]["liquid_inlet_class"] == "W32"
    assert r["screening_notice"]


def test_user_coolant_properties_override_water():
    r = _case(coolant_cp_j_kgk=3900.0, coolant_density_kg_m3=1020.0)
    m = 40.0 / 60000.0 * 1020.0
    assert r["liquid"]["delta_t_k"] == pytest.approx(25600.0 / (m * 3900.0))


@pytest.mark.parametrize("kw", [
    {"node_power_w": -1.0},
    {"nodes_per_rack": 2.5},
    {"rack_count": True},
    {"liquid_capture_fraction": 1.2},
    {"coolant_flow_lpm_per_rack": 0.0},
    {"coolant_inlet_temp_c": float("nan")},
    {"liquid_capture_fraction": 0.5},  # air load and no CFM: fine; next adds a bad CFM
    {"air_cfm_per_rack": -5.0},
    {"thermal_mass_j_per_k": 1e6},  # thermal mass without a trip temperature
    {"coolant_cp_j_kgk": 3900.0},  # cp without density
])
def test_bad_input_is_refused(kw):
    if kw == {"liquid_capture_fraction": 0.5}:
        assert _case(**kw)["air"]["required_cfm_per_rack"] is None
        return
    with pytest.raises((ValueError, TypeError)):
        _case(**kw)
