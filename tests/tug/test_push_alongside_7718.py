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


def test_push_opposes_environmental_load():
    result = run(tugs_forward=2, tugs_aft=1)
    assert "toward the tugs" in " ".join(result["assumptions"])
    fwd, aft = (result["positions"][p]["push_required_tf"] * 9806.65
                for p in ("forward", "aft"))
    assert fwd + aft == pytest.approx(815250)
    assert (fwd - aft) * 60 == pytest.approx(7350000)


def test_aft_pull_limits_wind_before_forward_capacity():
    fleet = dict(wind_yaw_moment_coefficient=0.36, tugs_forward=2, tugs_aft=1)
    # Aft reaction = 76875 - 275.625 V² N.
    vmax = run(**fleet)["limiting_wind_speed_m_s"]
    assert vmax == pytest.approx(math.sqrt(76875 / 275.625))
    assert run(**fleet, wind_speed_m_s=vmax)["positions"]["aft"]["status"] == "pass"
    assert run(**fleet, wind_speed_m_s=18)["positions"]["aft"]["status"] == "not established"


def test_wind_can_relieve_current_overload():
    fleet = dict(wind_yaw_moment_coefficient=0.36, current_speed_m_s=1.2,
                 tugs_forward=3, tugs_aft=1)
    result = run(**fleet, wind_speed_m_s=15)
    assert all(p["status"] == "pass" for p in result["positions"].values())
    assert result["limiting_wind_speed_m_s"] == pytest.approx(math.sqrt((1176798 - 442800) / 1929.375))
    assert result["minimum_wind_speed_m_s"] == pytest.approx(math.sqrt((442800 - 392266) / 275.625))


def test_empty_interval_is_distinct_from_calm_only():
    result = run(tugs_forward=0, tugs_aft=0)
    assert result["limiting_wind_speed_m_s"] is None
    assert any("no feasible wind speed" in w for w in result["warnings"])
    assert run(tugs_forward=0, tugs_aft=0, current_speed_m_s=0)["limiting_wind_speed_m_s"] == 0


def test_calm_only_range_follows_capacity_verdict():
    # Zero yaw splits the 153750 N current load equally between the tugs.
    push_tf = CURR_F / 2 / 9806.65
    fleet = dict(wind_speed_m_s=0, wind_yaw_moment_coefficient=0,
                 push_fraction_of_bollard_pull=1, tugs_forward=1, tugs_aft=1)
    for excess, status, bound in [(0, "pass", 0), (2e-9, "fail", None), (5e-10, "pass", 0)]:
        result = run(**fleet, tug_bollard_pull_tf=push_tf / (1 + excess))
        assert all(p["status"] == status for p in result["positions"].values())
        assert result["minimum_wind_speed_m_s"] == bound
        assert result["limiting_wind_speed_m_s"] == bound
        assert bool(result["warnings"]) == (status == "fail")


@pytest.mark.parametrize("area, upper", [(0, math.inf), (3000, 0)])
def test_wind_range_tracks_adjacent_pulls_at_tolerance(area, upper):
    fleet = dict(wind_speed_m_s=0, wind_yaw_moment_coefficient=0, wind_lateral_area_m2=area,
                 push_fraction_of_bollard_pull=1, tugs_forward=1, tugs_aft=1)
    # These pulls straddle the utilisation cutoff by one floating-point step.
    below = (CURR_F / 2 / 9806.65) / (1 + 1e-9)
    failed = run(**fleet, tug_bollard_pull_tf=below)
    assert failed["positions"]["forward"]["status"] == "fail"
    assert failed["minimum_wind_speed_m_s"] is None
    passed = run(**fleet, tug_bollard_pull_tf=math.nextafter(below, math.inf))
    assert passed["positions"]["forward"]["status"] == "pass"
    assert passed["minimum_wind_speed_m_s"] == 0
    assert passed["limiting_wind_speed_m_s"] == upper


def test_failing_fleet_at_tolerance_edge_gets_no_wind_range():
    # 0.5 x 1025 x 0.5^2 x 1003 x 0.6 / 2 = 38552.8125 N per tug, utilisation
    # 1.000000001 in tf: the verdict fails, so no wind range may be reported.
    result = run(wind_speed_m_s=0, wind_yaw_moment_coefficient=0, current_lateral_area_m2=1003,
                 push_fraction_of_bollard_pull=1, tugs_forward=1, tugs_aft=1,
                 tug_bollard_pull_tf=3.9312927922835206)
    assert all(p["status"] == "fail" for p in result["positions"].values())
    assert result["minimum_wind_speed_m_s"] is None
    assert result["limiting_wind_speed_m_s"] is None
    assert result["warnings"]


def test_relief_wind_is_optional_at_aft_capacity_within_tolerance():
    # Wind unloads the aft tug. Its passing calm load needs no relief.
    result = run(wind_speed_m_s=0, wind_yaw_moment_coefficient=0.36,
                 tugs_forward=2, tugs_aft=1, push_fraction_of_bollard_pull=1,
                 tug_bollard_pull_tf=(CURR_F / 2 / 9806.65) / (1 + 5e-10))
    assert result["positions"]["aft"]["status"] == "pass"
    assert result["minimum_wind_speed_m_s"] == 0
    assert result["limiting_wind_speed_m_s"] > 0


def test_load_through_forward_tug_needs_no_aft_tug():
    # 200 x 0.27 / 0.9 = 60 m. All 661.5 kN act at the forward station.
    result = run(current_speed_m_s=0, wind_yaw_moment_coefficient=0.27)
    assert result["positions"]["aft"]["push_required_tf"] == 0
    assert result["tugs_needed_total"] == 2


@pytest.mark.parametrize("key", ["wind_lateral_coefficient", "current_lateral_coefficient"])
def test_opposing_loads_are_outside_screen(key):
    with pytest.raises(ValueError, match=key):
        run(**{key: -0.6}, wind_yaw_moment_coefficient=0, tugs_forward=1, tugs_aft=1)


@pytest.mark.parametrize("key, position", [("tug_forward_position_m", 150), ("tug_aft_position_m", -150)])
def test_tug_positions_on_ship(key, position):
    with pytest.raises(ValueError, match=key):
        run(**{key: position}, wind_speed_m_s=18.75, tugs_forward=1, tugs_aft=1)
    edge = run(tug_forward_position_m=100, tug_aft_position_m=-100, wind_speed_m_s=18.75,
               tugs_forward=1, tugs_aft=1)
    assert edge["positions"]["forward"]["status"] == "fail"


def test_constant_load_must_be_pushable():
    fleet = dict(wind_lateral_area_m2=0, tugs_forward=1, tugs_aft=1)
    assert run(**fleet)["limiting_wind_speed_m_s"] == math.inf
    assert run(**fleet, current_yaw_moment_coefficient=-0.2)["limiting_wind_speed_m_s"] is None
