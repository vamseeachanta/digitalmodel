"""Liquid-cooling loop, second slice of #5826: parallel-branch flow split,
manifold imbalance and pump shaft power.

Every expected value is worked by hand in the comment beside it.
"""

import math

import numpy as np
import pytest

from digitalmodel.thermal.liquid_cooling import (
    branch_resistance,
    parallel_branch_split,
    pump_power,
)

G = 9.80665


def test_two_branch_split_hand_calculation():
    # r1 = 1e5, r2 = 4e5 s2/m5; Q_i ~ 1/sqrt(r_i) = 1/316.23 and 1/632.46, so 2:1.
    # Q = 3 L/s -> Q1 = 2e-3, Q2 = 1e-3 m3/s; H = 1e5 * (2e-3)^2 = 0.4 m.
    # Imbalance max/min = 2; mean 1.5e-3, max deviation 0.5e-3 / 1.5e-3 = 1/3.
    s = parallel_branch_split(3e-3, [1e5, 4e5])
    assert s.branch_flows_m3_s == pytest.approx((2e-3, 1e-3), rel=1e-12)
    assert s.head_loss_m == pytest.approx(0.4, rel=1e-12)
    assert s.imbalance_ratio == pytest.approx(2.0, rel=1e-12)
    assert s.max_deviation == pytest.approx(1.0 / 3.0, rel=1e-12)


def test_split_conserves_flow_and_equalises_head():
    r = [2.0e4, 3.1e4, 7.7e4, 1.2e5]
    s = parallel_branch_split(0.012, r)
    assert math.fsum(s.branch_flows_m3_s) == pytest.approx(0.012, rel=1e-12)
    for ri, qi in zip(r, s.branch_flows_m3_s):
        assert ri * qi**2 == pytest.approx(s.head_loss_m, rel=1e-12)


def test_equal_branches_are_balanced():
    s = parallel_branch_split(0.01, [5e4] * 5)
    assert s.branch_flows_m3_s == pytest.approx((2e-3,) * 5, rel=1e-12)
    assert s.imbalance_ratio == pytest.approx(1.0)
    assert s.max_deviation == pytest.approx(0.0, abs=1e-12)


def test_numpy_inputs_accepted():
    s = parallel_branch_split(
        np.float64(3e-3), np.array([100_000, 400_000], dtype=np.int32)
    )
    assert s.branch_flows_m3_s == pytest.approx((2e-3, 1e-3), rel=1e-12)
    assert all(type(q) is float for q in s.branch_flows_m3_s)


@pytest.mark.parametrize(
    "flow, resistances",
    [
        (float("nan"), [1e5, 2e5]),
        (3e-3, [1e5, float("nan")]),
        (3e-3, [1e5, 0.0]),
        (3e-3, [1e5, -1.0]),
        (0.0, [1e5, 2e5]),
        (3e-3, []),
        (3e-3, [1e5, True]),
        (3e-3, [1e5, "2e5"]),
    ],
)
def test_split_refuses_bad_input(flow, resistances):
    with pytest.raises(ValueError):
        parallel_branch_split(flow, resistances)


def test_branch_resistance_matches_velocity_head_form():
    # D = 50 mm, L = 10 m, f = 0.02, K = 2: f L / D + K = 4 + 2 = 6.
    # r = 6 * 8 / (g pi^2 D^4) = 6 * 8 / (9.80665 * 9.869604 * 6.25e-6) = 79 348 s2/m5.
    r = branch_resistance(10.0, 0.05, 0.02, 2.0)
    assert r == pytest.approx(79_348.0, rel=1e-4)
    # Independent check: h = 6 v^2 / 2g at Q = 2 L/s.
    q = 2e-3
    v = q / (math.pi * 0.05**2 / 4.0)
    assert r * q**2 == pytest.approx(6.0 * v**2 / (2.0 * G), rel=1e-12)


def test_branch_resistance_refuses_bad_input():
    with pytest.raises(ValueError):
        branch_resistance(10.0, float("nan"), 0.02, 2.0)
    with pytest.raises(ValueError):
        branch_resistance(10.0, 0.05, 0.02, -1.0)
    with pytest.raises(ValueError):
        branch_resistance(10.0, 0.05, 0.0, 0.0)


def test_pump_power_hand_calculation():
    # P_h = rho g Q H = 1000 * 9.80665 * 0.01 * 20 = 1961.33 W; shaft = 1961.33 / 0.7 = 2801.9 W.
    p = pump_power(0.01, 20.0, 1000.0, 0.7)
    assert p.hydraulic_power_w == pytest.approx(1961.33, rel=1e-9)
    assert p.shaft_power_w == pytest.approx(1961.33 / 0.7, rel=1e-9)
    assert pump_power(
        np.float32(0.01), np.int32(20), 1000, 0.7
    ).shaft_power_w == pytest.approx(2801.9, rel=1e-4)


@pytest.mark.parametrize("eff", [0.0, 1.01, float("nan"), -0.5])
def test_pump_power_refuses_bad_efficiency(eff):
    with pytest.raises(ValueError):
        pump_power(0.01, 20.0, 1000.0, eff)
