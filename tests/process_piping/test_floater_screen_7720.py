"""Floater marine-systems screen, line hydraulics and ballast slice (#7720).

Comparators are written here independently: the Colebrook-White residual, the
Hagen-Poiseuille laminar head and plain volume / flow arithmetic.
"""

import json
import math

import pytest

from digitalmodel.process_piping import floater_screen
from digitalmodel.process_piping.floater_screen import ballast_time, line_pressure_drop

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
