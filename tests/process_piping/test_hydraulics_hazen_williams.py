"""Hazen-Williams branches in the looped pipe network (#5826).

Sources of each expected value:
- SI Hazen-Williams h_f = 10.67 L Q^1.852 / (C^1.852 D^4.8704), worked by hand
  for L = 1000 m, D = 0.3 m, C = 120, Q = 0.1 m3/s:
  0.1^1.852 = 0.014060, 120^1.852 = 7090.0, 0.3^4.8704 = 0.0028403,
  h_f = 10670 x 0.014060 / (7090.0 x 0.0028403) = 7.450 m.
- Two parallel Hazen-Williams pipes of equal length and C share one head loss,
  so Q1 / Q2 = (D1 / D2)^(4.8704 / 1.852); D1 / D2 = 2 gives 6.1894.
"""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.process_piping.hydraulics import (
    GRAVITY_M_S2,
    Pipe,
    pipe_head_loss,
    solve_network,
)
from digitalmodel.water_pipelines.rising_main import hazen_williams_head_loss


def test_hazen_williams_pipe_matches_hand_value():
    pipe = Pipe("a", "b", 1000.0, 0.3, hazen_williams_c=120.0)
    r = pipe_head_loss(pipe, 0.1)
    assert r.friction_head_m == pytest.approx(7.4499, rel=1e-4)
    assert r.friction_head_m == pytest.approx(
        hazen_williams_head_loss(0.1, 0.3, 1000.0, 120.0).friction_head_m, rel=1e-12
    )
    # reported f is the Darcy factor giving the same friction head
    v = 0.1 / (math.pi * 0.3**2 / 4.0)
    assert r.friction_factor == pytest.approx(
        r.friction_head_m / (1000.0 / 0.3 * v * v / (2.0 * GRAVITY_M_S2)), rel=1e-12
    )


def test_hazen_williams_loss_is_signed_and_slope_uses_exponent():
    pipe = Pipe("a", "b", 500.0, 0.2, minor_loss_k=2.0, hazen_williams_c=np.int32(130))
    fwd = pipe_head_loss(pipe, 0.03)
    rev = pipe_head_loss(pipe, -0.03)
    assert rev.head_loss_m == pytest.approx(-fwd.head_loss_m, rel=1e-12)
    assert fwd.slope_s_m2 == pytest.approx(
        (1.852 * fwd.friction_head_m + 2.0 * fwd.minor_head_m) / 0.03, rel=1e-12
    )
    zero = pipe_head_loss(pipe, 0.0)
    assert zero.head_loss_m == 0.0 and zero.slope_s_m2 > 0.0


def test_parallel_hazen_williams_split_matches_closed_form():
    pipes = [
        Pipe("s", "t", 800.0, 0.2, hazen_williams_c=120.0, name="big"),
        Pipe("s", "t", 800.0, 0.1, hazen_williams_c=120.0, name="small"),
    ]
    result = solve_network(pipes, {"s": -0.05, "t": 0.05}, tolerance_m=1e-12)
    ratio = result.flow("big") / result.flow("small")
    assert ratio == pytest.approx(2.0 ** (4.8704 / 1.852), rel=1e-6)
    assert ratio == pytest.approx(6.1894, rel=1e-4)
    assert result.head_losses_m[0] == pytest.approx(result.head_losses_m[1], abs=1e-10)


def test_mixed_darcy_and_hazen_williams_network_balances():
    pipes = [
        Pipe("s", "t", 800.0, 0.2, roughness_m=4.5e-5),
        Pipe("s", "t", 800.0, 0.2, hazen_williams_c=140.0, name="hw"),
    ]
    result = solve_network(pipes, {"s": -0.04, "t": 0.04})
    assert sum(result.flows_m3_s) == pytest.approx(0.04, rel=1e-12)
    assert result.max_loop_residual_m <= 1e-9


def test_fast_hazen_williams_pipe_warns_in_network():
    pipes = [
        Pipe("s", "t", 100.0, 0.05, hazen_williams_c=120.0, name="fast"),
        Pipe("t", "u", 100.0, 0.5, roughness_m=4.5e-5),
    ]
    result = solve_network(pipes, {"s": -0.01, "u": 0.01})  # 5.1 m/s in "fast"
    assert any("fast" in w and "3 m/s" in w for w in result.warnings)


@pytest.mark.parametrize(
    "c", [math.nan, 0.0, -100.0, True, "120", np.float64("inf")]
)
def test_hazen_williams_c_rejects_bad_values(c):
    with pytest.raises(ValueError):
        Pipe("a", "b", 100.0, 0.1, hazen_williams_c=c)


def test_hazen_williams_c_and_fixed_friction_factor_conflict():
    with pytest.raises(ValueError, match="not both"):
        Pipe("a", "b", 100.0, 0.1, friction_factor=0.02, hazen_williams_c=120.0)
