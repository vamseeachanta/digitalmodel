"""Tug push to hold a ship alongside, first slice (issue 7718).

Comparators are worked by hand from the drag form F = 1/2 rho V^2 A C_y,
M = 1/2 rho V^2 A L C_n and the two-support statics
F_fwd + F_aft = F, F_fwd x_fwd + F_aft x_aft = M. 1 tf = 9.80665 kN (exact).
"""

import inspect
import math

import pytest

from digitalmodel.tug import push_alongside as pa

CASE = {
    "ship_length_m": 200.0,
    "wind_speed_m_s": 20.0,
    "wind_lateral_area_m2": 3000.0,
    "wind_lateral_coefficient": 0.9,
    "wind_yaw_moment_coefficient": 0.05,
    "current_speed_m_s": 0.5,
    "current_lateral_area_m2": 2000.0,
    "current_lateral_coefficient": 0.6,
    "current_yaw_moment_coefficient": 0.0,
    "tug_forward_position_m": 60.0,
    "tug_aft_position_m": -60.0,
    "tug_bollard_pull_tf": 50.0,
    "push_fraction_of_bollard_pull": 0.8,
    # The hand values below use 1.225; the default is the toolkit's 1.222.
    "air_density_kg_per_m3": 1.225,
}
# Hand values (air 1.225 kg/m^3, water 1025 kg/m^3):
WIND_F = 0.5 * 1.225 * 20.0**2 * 3000.0 * 0.9  # 661 500 N
WIND_M = 0.5 * 1.225 * 20.0**2 * 3000.0 * 200.0 * 0.05  # 7 350 000 N m
CURR_F = 0.5 * 1025.0 * 0.5**2 * 2000.0 * 0.6  # 153 750 N
F = WIND_F + CURR_F
F_FWD = (WIND_M - F * -60.0) / 120.0
F_AFT = F - F_FWD


def run(**overrides):
    return pa.tug_push_alongside(**{**CASE, **overrides})


def test_forces_and_moment_match_hand_values():
    r = run()
    assert WIND_F == pytest.approx(661500.0)
    assert r["lateral_force_kn"] == pytest.approx(F / 1000.0, rel=1e-12)
    assert r["yaw_moment_kn_m"] == pytest.approx(WIND_M / 1000.0, rel=1e-12)
    assert r["wind_force_kn"] == pytest.approx(661.5, rel=1e-12)
    assert r["current_force_kn"] == pytest.approx(153.75, rel=1e-12)


def test_tug_push_split_and_count():
    r = run()
    fwd, aft = r["positions"]["forward"], r["positions"]["aft"]
    assert fwd["push_required_tf"] == pytest.approx(F_FWD / 9806.65, rel=1e-12)
    assert aft["push_required_tf"] == pytest.approx(F_AFT / 9806.65, rel=1e-12)
    # F_FWD = 468.875 kN = 47.81 tf, capacity 40 tf per tug -> 2 tugs.
    assert F_FWD == pytest.approx(468875.0)
    assert fwd["tugs_needed"] == 2 and aft["tugs_needed"] == 1
    assert fwd["push_capacity_per_tug_tf"] == pytest.approx(40.0)
    assert r["tugs_needed_total"] == 3


def test_limiting_wind_speed_for_fleet():
    r = run(tugs_forward=1, tugs_aft=1)
    v = r["limiting_wind_speed_m_s"]
    # At the limit the governing position uses exactly its capacity.
    at_limit = run(wind_speed_m_s=v, tugs_forward=1, tugs_aft=1)
    utils = [p["utilisation"] for p in at_limit["positions"].values()]
    assert max(utils) == pytest.approx(1.0, rel=1e-9)
    assert v < 20.0
    # Forward governs: 0.5*1.225*v^2*3000*(0.9*60 + 0.05*200)/120 + 153750*60/120
    # equals one tug capacity, 40 tf = 392 266 N.
    cap = 40.0 * 9806.65
    expected = math.sqrt((cap - 153750.0 * 0.5) / (0.5 * 1.225 * 3000.0 * (54.0 + 10.0) / 120.0))
    assert v == pytest.approx(expected, rel=1e-12)


def test_negative_share_is_flagged_as_pull():
    r = run(wind_yaw_moment_coefficient=0.5)  # large bow-off moment
    aft = r["positions"]["aft"]
    assert aft["push_required_tf"] < 0
    assert aft["status"] == "not established"
    assert any("pull" in w for w in r["warnings"])


def test_coefficient_and_push_sources_are_named_gaps():
    r = run()
    assert any("not established" in g for g in r["gaps"])
    assert any("push fraction" in g for g in r["gaps"])


@pytest.mark.parametrize(
    "overrides",
    [
        {"tug_forward_position_m": -60.0},
        {"push_fraction_of_bollard_pull": 1.5},
        {"push_fraction_of_bollard_pull": 0.0},
        {"wind_speed_m_s": float("nan")},
        {"tug_bollard_pull_tf": -1.0},
    ],
)
def test_invalid_inputs_are_refused(overrides):
    with pytest.raises(ValueError):
        run(**overrides)


def test_signature_is_keyword_only_for_the_tool():
    params = inspect.signature(pa.tug_push_alongside).parameters
    assert all(p.kind is inspect.Parameter.KEYWORD_ONLY for p in params.values())
