"""Thrust and heel over the caller's sail table (aceengineer-website#901): hand checks per test."""

from __future__ import annotations

import math

import pytest

from digitalmodel.wind_propulsion import (
    AngleCoefficients,
    Rig,
    Source,
    apparent_wind,
    sail_forces,
)
from digitalmodel.wind_propulsion.thrust_heel import thrust_and_heel_screen

RHO = 1.225

ROTOR = dict(
    rig_type="rotor_sail",
    area_m2=250.0,
    count=2,
    heel_lever_m=15.0,
    table=[
        {"setting": 1.0, "cl": 2.0, "cd": 0.5},
        {"setting": 2.0, "cl": 8.0, "cd": 2.0},
        {"setting": 3.0, "cl": 7.0, "cd": 6.0},
    ],
    table_source="hand-calculation test table",
    table_locator="this test file",
    ship_speed_mps=0.0,
    wind_reference="apparent",
    wind_speed_mps=10.0,
    wind_angle_deg=90.0,
)


def test_rotor_beam_wind_hand_check():
    """AWA 90 deg: thrust = L, side force = D. q A = 0.5 x 1.225 x 10^2 x 500 = 30,625 N."""
    r = thrust_and_heel_screen(**ROTOR)
    qa = 0.5 * RHO * 10.0**2 * 500.0
    assert qa == pytest.approx(30_625.0)
    thrust = [row["thrust_n"] for row in r["rows"]]
    side = [row["side_force_n"] for row in r["rows"]]
    assert thrust == pytest.approx([2.0 * qa, 8.0 * qa, 7.0 * qa], abs=1e-6)
    assert side == pytest.approx([0.5 * qa, 2.0 * qa, 6.0 * qa], abs=1e-6)
    # Most thrust at SR 2 (245,000 N); worst heel at SR 3 (183,750 N x 15 m = 2,756,250 N m).
    assert r["best_thrust"]["setting"] == 2.0
    assert r["best_thrust"]["thrust_n"] == pytest.approx(245_000.0, abs=1e-6)
    assert r["worst_heel"]["setting"] == 3.0
    assert r["worst_heel"]["heel_moment_nm"] == pytest.approx(2_756_250.0, abs=1e-6)
    assert r["setting_name"] == "spin_ratio"
    assert r["same_setting"] is False


def test_wing_at_60_deg_hand_check():
    """AWA 60 deg, AWS 20 m/s, A 100 m2: q A = 24,500 N.
    Row 15 deg: L = 34,300 N, D = 7,350 N; X = L sin 60 - D cos 60 = 26,029.67 N;
    Y = L cos 60 + D sin 60 = 23,515.29 N; heel = 10 m Y."""
    r = thrust_and_heel_screen(
        rig_type="wing_sail",
        area_m2=100.0,
        count=1,
        heel_lever_m=10.0,
        table=[
            {"setting": 5.0, "cl": 0.8, "cd": 0.05},
            {"setting": 10.0, "cl": 1.2, "cd": 0.1},
            {"setting": 15.0, "cl": 1.4, "cd": 0.3},
        ],
        table_source="hand-calculation test table",
        table_locator="this test file",
        ship_speed_mps=0.0,
        wind_reference="apparent",
        wind_speed_mps=20.0,
        wind_angle_deg=60.0,
    )
    last = r["rows"][-1]
    assert last["thrust_n"] == pytest.approx(26_029.67, abs=0.01)
    assert last["side_force_n"] == pytest.approx(23_515.29, abs=0.01)
    assert last["heel_moment_nm"] == pytest.approx(235_152.9, abs=0.1)
    assert r["rows"][0]["thrust_n"] == pytest.approx(16_361.6, abs=0.1)
    assert r["best_thrust"]["setting"] == 15.0
    assert r["worst_heel"]["setting"] == 15.0
    assert r["same_setting"] is True
    assert r["setting_name"] == "wing_angle_deg"


def test_each_row_equals_engine_sail_forces():
    """No second formula: each row is aero.sail_forces with that row's coefficients."""
    r = thrust_and_heel_screen(**{**ROTOR, "wind_angle_deg": 75.0, "wind_speed_mps": 12.0})
    src = Source("t", "t", "confirmed")
    for row, spec in zip(r["rows"], ROTOR["table"]):
        coeffs = AngleCoefficients((0.0, 180.0), (spec["cl"],) * 2, (spec["cd"],) * 2, src)
        rig = Rig("wing_sail", 500.0, coeffs, 10.0, 15.0)
        f = sail_forces(rig, 12.0, 75.0)
        assert row["thrust_n"] == pytest.approx(f.thrust_n, rel=1e-12)
        assert row["side_force_n"] == pytest.approx(f.side_force_n, rel=1e-12)


def test_true_wind_forms_apparent_wind_as_engine():
    """Li et al. (2021) geometry: ship 5 m/s, true wind 10 m/s abeam -> AWS 11.180 m/s, AWA 63.43 deg."""
    r = thrust_and_heel_screen(
        **{**ROTOR, "ship_speed_mps": 5.0, "wind_reference": "true_at_rig"}
    )
    aw = apparent_wind(5.0, 10.0, 90.0)
    assert r["aws_mps"] == pytest.approx(aw.speed_mps, rel=1e-15)
    assert r["aws_mps"] == pytest.approx(11.180, abs=1e-3)
    assert r["awa_deg"] == pytest.approx(63.43, abs=1e-2)


def test_true_wind_at_10_m_is_height_corrected():
    """Circ.896 2.4.3.1.3 power law, alpha 1/9: 10 m/s at 10 m -> 10 x (40/10)^(1/9) at z_ref 40 m."""
    r = thrust_and_heel_screen(
        **{**ROTOR, "wind_reference": "true_10m", "z_ref_m": 40.0}
    )
    assert r["aws_mps"] == pytest.approx(10.0 * 4.0 ** (1.0 / 9.0), rel=1e-12)
    with pytest.raises(ValueError, match="z_ref_m"):
        thrust_and_heel_screen(**{**ROTOR, "wind_reference": "true_10m"})


def test_wind_from_port_gives_negative_side_force_and_worst_heel_by_magnitude():
    r = thrust_and_heel_screen(**{**ROTOR, "wind_angle_deg": 270.0})
    assert all(row["side_force_n"] < 0 for row in r["rows"])
    assert r["worst_heel"]["setting"] == 3.0
    assert r["worst_heel"]["heel_moment_nm"] == pytest.approx(-2_756_250.0, abs=1e-6)


def test_small_angle_heel_with_displacement_and_gm():
    """phi = asin(M / (Delta g GM)); 2,756,250 / (10,000 x 1000 x 9.80665 x 1.0) -> 1.6106 deg."""
    r = thrust_and_heel_screen(**{**ROTOR, "displacement_t": 10_000.0, "gm_m": 1.0})
    expect = math.degrees(math.asin(2_756_250.0 / (10_000.0 * 1000.0 * 9.80665)))
    assert r["worst_heel"]["heel_deg"] == pytest.approx(expect, rel=1e-12)
    assert r["worst_heel"]["heel_deg"] == pytest.approx(1.6106, abs=1e-4)
    assert any("stability booklet" in w for w in r["warnings"])
    text = " ".join(r["warnings"] + r["limits"]).lower()
    assert "pass" not in text or "never a pass" in text


def test_heel_beyond_linear_range_is_reported_not_raised():
    r = thrust_and_heel_screen(**{**ROTOR, "displacement_t": 100.0, "gm_m": 0.1})
    assert r["worst_heel"]["heel_deg"] is None
    assert any("linear" in w for w in r["warnings"])


def test_no_forward_thrust_is_stated():
    table = [{"setting": 1.0, "cl": 0.0, "cd": 1.0}, {"setting": 2.0, "cl": 0.1, "cd": 1.2}]
    r = thrust_and_heel_screen(**{**ROTOR, "table": table, "wind_angle_deg": 0.0})
    assert r["best_thrust"]["thrust_n"] <= 0.0
    assert any("no setting" in w.lower() for w in r["warnings"])


def test_rotor_drive_power_from_cp():
    """P = CP 0.5 rho AWS^3 A = 0.2 x 30,625 x 10 = 61,250 W at SR 2."""
    table = [dict(row, cp=c) for row, c in zip(ROTOR["table"], (0.1, 0.2, 0.3))]
    r = thrust_and_heel_screen(**{**ROTOR, "table": table})
    assert r["rows"][1]["drive_power_w"] == pytest.approx(61_250.0, abs=1e-6)


@pytest.mark.parametrize(
    ("change", "match"),
    [
        ({"table": [{"setting": 2.0, "cl": 1.0, "cd": 0.1}, {"setting": 1.0, "cl": 1.0, "cd": 0.1}]}, "increasing"),
        ({"table": [{"setting": 1.0, "cl": 1.0, "cd": 0.1}]}, "at least 2"),
        ({"table_source": " "}, "Source.document"),
        ({"rig_type": "square_rig"}, "rig_type"),
        ({"wind_reference": "gust"}, "wind_reference"),
        ({"gm_m": 1.0}, "displacement_t"),
        ({"table": [{"setting": 1.0, "cl": 1.0}, {"setting": 2.0, "cl": 1.0, "cd": 0.1}]}, "cd"),
        ({"rig_type": "wing_sail", "table": [{"setting": 1.0, "cl": 1.0, "cd": 0.1, "cp": 0.1},
                                             {"setting": 2.0, "cl": 1.0, "cd": 0.1, "cp": 0.1}]}, "cp"),
        ({"wind_speed_mps": -1.0}, "wind_speed_mps"),
    ],
)
def test_refusals_name_the_input(change, match):
    with pytest.raises(ValueError, match=match):
        thrust_and_heel_screen(**{**ROTOR, **change})
