"""Integer bus inputs in power/analysis/load_flow (#7106, review gap after #9034).

Same lossless two-bus hand case as test_load_flow_q_limits_7106: a 1 pu slack,
x = 0.1 pu, no active transfer, so Q2 = 10 V2 (V2 - 1). Python ints are valid
bus values; the solver arrays must still be float so that a held reactive
limit and the Newton-Raphson updates are not truncated.
"""

import math

import pytest

from digitalmodel.power.analysis.load_flow import (
    Branch, Bus, BusType, Network, solve_power_flow,
)


def test_integer_reactive_inputs_keep_the_held_limit():
    """q_load 1 (int) and q_max 0.3: 10 V2 (V2 - 1) = 0.3 - 1, V2 = (1 + 0.72 ** 0.5) / 2."""
    network = Network(
        [Bus(1, BusType.SLACK, q_gen_pu=0, q_load_pu=0),
         Bus(2, BusType.PV, voltage_pu=1.0, q_gen_pu=0, q_load_pu=1,
             q_min_pu=-0.3, q_max_pu=0.3)],
        [Branch(1, 2, 0.0, 0.1)],
        100.0,
    )
    result = solve_power_flow(network, tol=1e-12)
    assert result.converged
    gen = result.bus_results[1]
    v2 = (1.0 + math.sqrt(0.72)) / 2.0
    assert v2 == pytest.approx(0.924264, abs=1e-6)
    assert gen["q_limit"] == "max"
    assert gen["q_gen_pu"] == pytest.approx(0.3, abs=1e-9)
    assert gen["v_pu"] == pytest.approx(v2, abs=1e-9)


def test_integer_voltage_and_angle_inputs_are_not_truncated():
    """A 0.2 pu reactive load at a PQ bus: 10 V2 (V2 - 1) = -0.2, V2 = (1 + 0.92 ** 0.5) / 2."""
    network = Network(
        [Bus(1, BusType.SLACK, voltage_pu=1, angle_rad=0),
         Bus(2, BusType.PQ, voltage_pu=1, angle_rad=0, q_load_pu=0.2)],
        [Branch(1, 2, 0.0, 0.1)],
        100.0,
    )
    result = solve_power_flow(network, tol=1e-12)
    assert result.converged
    v2 = (1.0 + math.sqrt(0.92)) / 2.0
    assert v2 == pytest.approx(0.979583, abs=1e-6)
    assert result.bus_results[1]["v_pu"] == pytest.approx(v2, abs=1e-9)
