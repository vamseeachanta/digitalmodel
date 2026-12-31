"""Wind range capacity bound uses the verdict's 1e-9 tolerance (issue 9641).

The pass/fail status counts a utilisation within 1e-9 relative of 1 as a
pass (``common.limits.within_limit``). The capacity bound of the feasible
wind range used the exact capacity, so a fleet whose load was a hair above
capacity passed with both wind bounds None. The bound now treats a current
load within the tolerance of capacity as at capacity, as the website port
does (aceengineer-website #680).
"""

import math

import numpy as np
import pytest

from digitalmodel.tug import push_alongside as pa

# The issue's repro: the module example ship, no wind, wind Cn 0, push
# fraction 1, one tug at each position.
BASE = {
    "ship_length_m": 200.0,
    "wind_speed_m_s": 0.0,
    "wind_lateral_area_m2": 3000.0,
    "wind_lateral_coefficient": 0.9,
    "wind_yaw_moment_coefficient": 0.0,
    "current_speed_m_s": 0.5,
    "current_lateral_area_m2": 2000.0,
    "current_lateral_coefficient": 0.6,
    "current_yaw_moment_coefficient": 0.0,
    "tug_forward_position_m": 60.0,
    "tug_aft_position_m": -60.0,
    "push_fraction_of_bollard_pull": 1.0,
    "tugs_forward": 1,
    "tugs_aft": 1,
}
# Bollard pull at which utilisation is exactly 1 (issue 9641), and the hand
# value: current force 0.5 x 1025 x 0.5^2 x 2000 x 0.6 = 153 750 N, half at
# each symmetric position, over 9806.65 N/tf.
EXACT_BP_TF = 7.839068387267823
HAND_BP_TF = 0.5 * 153_750.0 / 9806.65


def run(bp, **overrides):
    return pa.tug_push_alongside(tug_bollard_pull_tf=bp, **{**BASE, **overrides})


def test_exact_bollard_pull_matches_the_hand_value():
    assert EXACT_BP_TF == pytest.approx(HAND_BP_TF, rel=1e-15)


def test_exact_capacity_gives_zero_to_zero():
    out = run(EXACT_BP_TF)
    assert [p["status"] for p in out["positions"].values()] == ["pass", "pass"]
    assert out["minimum_wind_speed_m_s"] == 0.0
    assert out["limiting_wind_speed_m_s"] == 0.0


def test_load_within_tolerance_above_capacity_passes_with_zero_range():
    out = run(7.839068383348288)  # the issue's repro bollard pull
    for p in out["positions"].values():
        assert p["utilisation"] == pytest.approx(1.0000000005, rel=1e-12)
        assert p["status"] == "pass"
    assert out["minimum_wind_speed_m_s"] == 0.0
    assert out["limiting_wind_speed_m_s"] == 0.0
    assert not any("no feasible wind" in w for w in out["warnings"])


def test_load_beyond_tolerance_still_fails_with_no_range():
    out = run(EXACT_BP_TF / (1 + 2e-9))
    assert [p["status"] for p in out["positions"].values()] == ["fail", "fail"]
    assert out["minimum_wind_speed_m_s"] is None
    assert out["limiting_wind_speed_m_s"] is None
    assert any("no feasible wind" in w for w in out["warnings"])


def test_range_bounds_are_unchanged_away_from_the_limit():
    # Two tugs per position: wind may load each position up to 2 x capacity
    # minus the current half. a = 0.5 x 1.222 x 3000 x 0.9 / 2 per position.
    out = run(EXACT_BP_TF, tugs_forward=2, tugs_aft=2)
    a = 0.5 * pa.DEFAULT_AIR_DENSITY_KG_M3 * 3000.0 * 0.9 / 2
    b = 0.5 * 153_750.0
    assert out["minimum_wind_speed_m_s"] == 0.0
    assert out["limiting_wind_speed_m_s"] == pytest.approx(math.sqrt((2 * b - b) / a), rel=1e-12)


def test_status_and_range_agree_over_a_sweep():
    # Each ship gets bollard pull equal to its own forward push: the status is
    # pass at both positions only when the range holds V = 0 (the issue's
    # 4,000-ship sweep, here 500 ships from a fixed seed).
    rng = np.random.default_rng(9641)
    mismatches = 0
    for _ in range(500):
        case = {
            **BASE,
            "ship_length_m": float(rng.uniform(50.0, 350.0)),
            "wind_lateral_area_m2": float(rng.uniform(200.0, 8000.0)),
            "wind_lateral_coefficient": float(rng.uniform(0.3, 1.2)),
            "current_speed_m_s": float(rng.uniform(0.1, 2.0)),
            "current_lateral_area_m2": float(rng.uniform(100.0, 5000.0)),
            "current_lateral_coefficient": float(rng.uniform(0.3, 1.2)),
        }
        L = case["ship_length_m"]
        case["tug_forward_position_m"] = 0.3 * L
        case["tug_aft_position_m"] = -0.3 * L
        probe = pa.tug_push_alongside(tug_bollard_pull_tf=1.0, **case)
        bp = probe["positions"]["forward"]["push_required_tf"]
        out = pa.tug_push_alongside(tug_bollard_pull_tf=bp, **case)
        passes = all(p["status"] == "pass" for p in out["positions"].values())
        has_range = out["minimum_wind_speed_m_s"] is not None
        if passes != has_range:
            mismatches += 1
    assert mismatches == 0
