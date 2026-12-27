"""Floater marine-systems screen, line hydraulics and ballast slice (#7720).

Comparators are written here independently: the Colebrook-White residual, the
Hagen-Poiseuille laminar head and plain volume / flow arithmetic.
"""

import json
import math
from pathlib import Path

import pytest
import yaml

from digitalmodel.process_piping import floater_screen
from digitalmodel.process_piping.floater_screen import (
    ballast_time, line_pressure_drop, service_line_pressure_drop,
)

G = 9.80665
SEAWATER = dict(density_kg_m3=1025.0, kinematic_viscosity_m2_s=1.19e-6)


def test_turbulent_line_satisfies_colebrook_and_darcy_weisbach():
    r = line_pressure_drop(flow_m3_h=500.0, inner_diameter_m=0.25, length_m=120.0,
                           roughness_m=4.5e-5, minor_loss_k=6.0, **SEAWATER)
    v = 500.0 / 3600 / (math.pi / 4 * 0.25**2)
    re = v * 0.25 / 1.19e-6
    f = r["friction_factor"]
    residual = 1 / math.sqrt(f) + 2 * math.log10(4.5e-5 / 0.25 / 3.7 + 2.51 / (re * math.sqrt(f)))
    assert abs(residual) < 1e-9
    assert r["velocity_m_s"] == pytest.approx(v)
    assert r["reynolds"] == pytest.approx(re)
    head = (f * 120.0 / 0.25 + 6.0) * v * v / (2 * G)
    assert r["head_loss_m"] == pytest.approx(head, rel=1e-12)
    assert r["pressure_drop_kpa"] == pytest.approx(1025.0 * G * head / 1000, rel=1e-12)
    assert r["regime"] == "turbulent"
    # Swamee-Jain reported as the explicit check, not substituted.
    assert abs(r["swamee_jain_spread_percent"]) < 3.0


def test_laminar_line_matches_hagen_poiseuille_and_elevation_adds():
    r = line_pressure_drop(flow_m3_h=0.18, inner_diameter_m=0.1, length_m=50.0,
                           roughness_m=0.0, elevation_change_m=4.0, **SEAWATER)
    v = 0.18 / 3600 / (math.pi / 4 * 0.01)
    hagen = 32 * 1.19e-6 * 50.0 * v / (G * 0.1**2)
    assert r["regime"] == "laminar"
    assert r["friction_factor"] == pytest.approx(64 / r["reynolds"])
    assert r["swamee_jain_friction_factor"] is None
    assert r["swamee_jain_spread_percent"] is None
    assert r["friction_head_m"] == pytest.approx(hagen, rel=1e-12)
    assert r["total_head_m"] == pytest.approx(hagen + 4.0, rel=1e-12)


def test_velocity_limit_is_input_and_unset_limit_is_not_established():
    r = line_pressure_drop(flow_m3_h=500.0, inner_diameter_m=0.25, length_m=120.0,
                           roughness_m=4.5e-5, velocity_limit_m_s=2.5, **SEAWATER)
    assert r["velocity_check"]["status"] == "exceeds"
    unset = line_pressure_drop(flow_m3_h=500.0, inner_diameter_m=0.25, length_m=120.0,
                               roughness_m=4.5e-5, **SEAWATER)
    assert unset["velocity_check"]["status"] == "not established"
    json.dumps(unset, allow_nan=False)


def test_line_rejects_text_input_naming_it():
    with pytest.raises(ValueError, match="length_m"):
        line_pressure_drop(flow_m3_h=500.0, inner_diameter_m=0.25, length_m="120",
                           roughness_m=4.5e-5, **SEAWATER)


def test_ballast_time_from_pump_duty_and_duty_from_target_time():
    r = ballast_time(volume_m3=2000.0, number_of_pumps=2, pump_flow_m3_h=500.0)
    assert r["time_h"] == pytest.approx(2.0)
    r = ballast_time(volume_m3=2000.0, number_of_pumps=2, target_time_h=4.0)
    assert r["pump_flow_m3_h"] == pytest.approx(250.0)
    assert "duty per pump Q = V / (n t)" in floater_screen.__doc__
    with pytest.raises(ValueError, match="exactly one"):
        ballast_time(volume_m3=2000.0, pump_flow_m3_h=500.0, target_time_h=4.0)


def test_ballast_suction_npsh_available_uses_suction_line_loss():
    suction = dict(inner_diameter_m=0.25, length_m=30.0, roughness_m=4.5e-5,
                   minor_loss_k=3.0, kinematic_viscosity_m2_s=1.19e-6)
    r = ballast_time(volume_m3=2000.0, pump_flow_m3_h=500.0, density_kg_m3=1025.0,
                     surface_pressure_pa_abs=101325.0, vapour_pressure_pa_abs=2339.0,
                     surface_height_m=-2.0, suction_line=suction, npshr_m=4.0)
    loss = line_pressure_drop(flow_m3_h=500.0, density_kg_m3=1025.0, **suction)["head_loss_m"]
    npsha = (101325.0 - 2339.0) / (1025.0 * G) - 2.0 - loss
    assert r["suction"]["npsha_m"] == pytest.approx(npsha, rel=1e-12)
    assert r["suction"]["margin_m"] == pytest.approx(npsha - 4.0, rel=1e-12)
    assert r["suction"]["required_margin"] == "not established"
    json.dumps(r, allow_nan=False)


# Assumed 200 mm bore. Q = v pi D²/4 x 3600 = 36 pi v m³/h.
WATER_LINE = dict(**SEAWATER, inner_diameter_m=0.2, roughness_m=4.5e-5, length_m=100.0)
GLOBE = {"globe_open": 1}


def test_published_minor_head():
    # EPANET 2.2 §3.1 Table 3.3, fluids 1.1.0 head_from_K worked example.
    case = yaml.safe_load((Path(__file__).parent / "data/sources.yml").read_text())["minor_head"]
    result = service_line_pressure_drop(
        **WATER_LINE, service="general_water", fittings=GLOBE,
        flow_m3_h=36 * math.pi * case["velocity_m_s"])
    assert result["minor_loss_k"] == case["k"] == 10
    assert result["minor_head_m"] == pytest.approx(10 * 1.5**2 / (2 * G), rel=1e-12)
    assert result["minor_head_m"] == pytest.approx(case["head_m"], rel=1e-12)
    assert any("Table 3.3" in ref for ref in result["references"])
    json.dumps(result, allow_nan=False)


@pytest.mark.parametrize("service,limit,status", [
    ("general_water", 3.048, "within"), ("pump_suction_water", 2.1336, "exceeds"),
])
def test_service_changes_velocity_decision(service, limit, status):
    # 2.5 m/s. Two long elbows and one fully open gate give K = 2(0.6) + 0.2.
    r = service_line_pressure_drop(**WATER_LINE, flow_m3_h=90 * math.pi, service=service,
                                   fittings={"elbow_long": 2, "gate_open": 1})
    assert r["minor_head_m"] == pytest.approx(1.4 * 2.5**2 / (2 * G))
    check = r["velocity_check"]
    assert check["status"] == status
    assert check["margin_m_s"] == pytest.approx(limit - 2.5)
    assert check["utilisation"] == pytest.approx(2.5 / limit)
    assert "assumed" in check["basis"]
    assert "Table 22" in check["basis"]
    assert any("exceeds" in w for w in r["warnings"]) == (status == "exceeds")


def test_suction_carries_service_failure_and_fitting_loss():
    suction = dict(WATER_LINE, service="pump_suction_water", fittings=GLOBE)
    rho = suction.pop("density_kg_m3")
    r = ballast_time(volume_m3=1000, pump_flow_m3_h=90 * math.pi, density_kg_m3=rho,
                     surface_pressure_pa_abs=101325, vapour_pressure_pa_abs=2339,
                     surface_height_m=0, suction_line=suction)
    assert r["suction"]["velocity_check"]["status"] == "exceeds"
    bare = line_pressure_drop(**WATER_LINE, flow_m3_h=90 * math.pi)
    assert r["suction"]["npsha_m"] == pytest.approx(
        (101325 - 2339) / (rho * G) - bare["friction_head_m"] - 10 * 2.5**2 / (2 * G))


@pytest.mark.parametrize("count", [None, True, False, "1", 1.5, 0, -1, math.nan, math.inf, 10**400])
def test_refuse_bad_fitting_count(count):
    with pytest.raises(ValueError, match="fittings"):
        service_line_pressure_drop(**WATER_LINE, flow_m3_h=10, service="general_water",
                                   fittings={"gate_open": count})


@pytest.mark.parametrize("bad", [
    {"fittings": None}, {"fittings": "gate_open"}, {"fittings": {"unknown": 1}},
    {"service": None}, {"service": False}, {"service": "fire_water"}, {"service": []},
    {"flow_m3_h": 10**400}, {"flow_m3_h": 1e-320}, {"inner_diameter_m": 1e-300},
])
def test_refuse_unknown_service_fitting_or_unrepresentable_line(bad):
    args = dict(WATER_LINE, flow_m3_h=10, service="general_water", fittings=GLOBE)
    with pytest.raises(ValueError):
        service_line_pressure_drop(**{**args, **bad})


@pytest.mark.parametrize("fitting,k", [
    ("globe_open", 10), ("angle_open", 5), ("gate_open", 0.2),
    ("elbow_short", 0.9), ("elbow_medium", 0.8), ("elbow_long", 0.6),
    ("elbow_45", 0.4), ("tee_run", 0.6), ("tee_branch", 1.8),
])
def test_epanet_22_section_3_1_table_3_3(fitting, k):
    r = service_line_pressure_drop(**WATER_LINE, flow_m3_h=54 * math.pi,
                                   service="general_water", fittings={fitting: 1})
    assert r["minor_loss_k"] == k
    assert r["minor_head_m"] == pytest.approx(k * 1.5**2 / (2 * G))
