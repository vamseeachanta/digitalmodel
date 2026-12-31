"""Wind range of one speed survives rounding between positions (issue 9680).

``low`` (from one position) and ``high`` (from the other) can cross by
rounding where the feasible range is a single wind speed. The range used a
strict ``low <= high``, so a fleet that passed at both positions got a null
range. Each crossed bound is now tested, as a wind speed, at both positions
with the verdict's rule (push 0 or more with the 4 ulp zero rule, and
utilisation passing within 1e-9 of 1); a bound that passes is the range, as
in the website port (aceengineer-website #680).
"""

import math

import numpy as np
import pytest

from digitalmodel.tug import push_alongside as pa

RHO_A = pa.DEFAULT_AIR_DENSITY_KG_M3
RHO_W = pa.DEFAULT_WATER_DENSITY_KG_M3

# The issue's repro: the tool example ship with wind Cn 0, current 1 m/s,
# current Cn 0.5, push fraction 1 and one tug at each position.
BASE = {
    "ship_length_m": 200.0,
    "wind_lateral_area_m2": 3000.0,
    "wind_lateral_coefficient": 0.9,
    "wind_yaw_moment_coefficient": 0.0,
    "current_speed_m_s": 1.0,
    "current_lateral_area_m2": 2000.0,
    "current_lateral_coefficient": 0.6,
    "current_yaw_moment_coefficient": 0.5,
    "tug_forward_position_m": 60.0,
    "tug_aft_position_m": -60.0,
    "push_fraction_of_bollard_pull": 1.0,
    "tugs_forward": 1,
    "tugs_aft": 1,
}
REPRO_WIND_M_S = 25.743868435756543
REPRO_BP_TF = 174.20151971706275


def run(**overrides):
    case = {**BASE, "wind_speed_m_s": REPRO_WIND_M_S, "tug_bollard_pull_tf": REPRO_BP_TF}
    return pa.tug_push_alongside(**{**case, **overrides})


def test_repro_wind_and_bollard_pull_match_the_hand_values():
    # By hand: current force 0.5 x 1025 x 1^2 x 2000 x 0.6 = 615 000 N, current
    # moment 0.5 x 1025 x 2000 x 200 x 0.5 = 102.5e6 N m; wind force per V^2
    # 0.5 x 1.222 x 3000 x 0.9 = 1649.7 N. The aft push (60 F - M) / 120 is
    # zero at V^2 = (102.5e6 - 615 000 x 60) / 120 / 824.85 (the issue's form);
    # the forward push (M + 60 F) / 120 there is the bollard pull.
    fc, mc, fw = 615_000.0, 102.5e6, 0.5 * RHO_A * 3000.0 * 0.9
    assert fw == pytest.approx(1649.7, rel=1e-12)
    v2 = (mc - fc * 60.0) / 120.0 / (fw * 60.0 / 120.0)
    assert math.sqrt(v2) == pytest.approx(REPRO_WIND_M_S, rel=1e-12)
    fwd_n = (mc + 60.0 * (fc + fw * v2)) / 120.0
    assert fwd_n / 9806.65 == pytest.approx(REPRO_BP_TF, rel=1e-12)


def test_passing_fleet_gets_the_single_speed_range():
    out = run()
    fwd, aft = out["positions"]["forward"], out["positions"]["aft"]
    assert (fwd["status"], aft["status"]) == ("pass", "pass")
    assert fwd["utilisation"] == pytest.approx(1.0, rel=1e-12)
    assert aft["push_required_tf"] == 0.0
    assert out["minimum_wind_speed_m_s"] == pytest.approx(REPRO_WIND_M_S, rel=1e-12)
    assert out["limiting_wind_speed_m_s"] == out["minimum_wind_speed_m_s"]
    assert not any("no feasible wind" in w for w in out["warnings"])


def test_load_beyond_tolerance_still_has_no_range():
    # 2e-9 above capacity: the forward position fails and no speed passes.
    out = run(tug_bollard_pull_tf=REPRO_BP_TF / (1 + 2e-9))
    assert out["positions"]["forward"]["status"] == "fail"
    assert out["minimum_wind_speed_m_s"] is None
    assert out["limiting_wind_speed_m_s"] is None
    assert any("no feasible wind" in w for w in out["warnings"])


def test_ordinary_range_is_unchanged():
    # Two tugs per position: the range is open on both sides, low <= high.
    out = run(tugs_forward=2, tugs_aft=2)
    a_aft = 0.5 * RHO_A * 3000.0 * 0.9 * 60.0 / 120.0
    b_aft = (615_000.0 * 60.0 - 102.5e6) / 120.0
    assert out["minimum_wind_speed_m_s"] == pytest.approx(math.sqrt(-b_aft / a_aft), rel=1e-12)
    assert out["limiting_wind_speed_m_s"] > out["minimum_wind_speed_m_s"]


def test_status_and_range_agree_over_a_sweep():
    # Each fleet is built as in the issue: wind at the speed where the aft
    # push is zero, bollard pull equal to the forward push there. Every fleet
    # that passes at both positions must get a range (the issue's 1,646-fleet
    # sweep had 556 without one; here 400 from a fixed seed).
    rng = np.random.default_rng(9680)
    passing = without_range = 0
    for _ in range(400):
        L = float(rng.uniform(50.0, 350.0))
        x = 0.3 * L
        aw, cyw = float(rng.uniform(200.0, 8000.0)), float(rng.uniform(0.3, 1.2))
        vc, ac = float(rng.uniform(0.2, 2.0)), float(rng.uniform(100.0, 5000.0))
        cyc = float(rng.uniform(0.3, 1.2))
        # Current yaw coefficient large enough that the aft push needs wind.
        cnc = float(rng.uniform(0.35, 1.0)) * cyc
        fc = 0.5 * RHO_W * vc**2 * ac * cyc
        mc = 0.5 * RHO_W * vc**2 * ac * L * cnc
        fw = 0.5 * RHO_A * aw * cyw
        v2 = (mc - fc * x) / (fw * x)
        assert v2 > 0
        case = {
            **BASE, "ship_length_m": L, "tug_forward_position_m": x,
            "tug_aft_position_m": -x, "wind_lateral_area_m2": aw,
            "wind_lateral_coefficient": cyw, "current_speed_m_s": vc,
            "current_lateral_area_m2": ac, "current_lateral_coefficient": cyc,
            "current_yaw_moment_coefficient": cnc, "wind_speed_m_s": math.sqrt(v2),
        }
        probe = pa.tug_push_alongside(tug_bollard_pull_tf=1.0, **case)
        bp = probe["positions"]["forward"]["push_required_tf"]
        out = pa.tug_push_alongside(tug_bollard_pull_tf=bp, **case)
        if all(p["status"] == "pass" for p in out["positions"].values()):
            passing += 1
            if out["minimum_wind_speed_m_s"] is None:
                without_range += 1
    assert passing > 100
    assert without_range == 0
