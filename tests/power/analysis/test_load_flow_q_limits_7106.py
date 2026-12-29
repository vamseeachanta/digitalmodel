"""PV-bus reactive limits in power/analysis/load_flow (#7106, F10).

Hand cases: a lossless 1 pu slack feeds a PV bus through x = 0.1 pu with no
active transfer, so both angles are 0. The reactive injection at bus 2 is then
Q2 = V2 (V2 - V1) / x = 10 V2 (V2 - 1). Holding V2 = 1 pu needs Q2 = 0, so the
generator at bus 2 supplies its own reactive load. When that exceeds q_max_pu,
bus 2 is held at q_max_pu as a PQ bus and 10 V2 (V2 - 1) = q_max - q_load.
"""

import math

import pytest

from digitalmodel.power.analysis.load_flow import (
    Branch, Bus, BusType, Network, solve_power_flow,
)


def _pv_two_bus(q_load_pu, q_min_pu=None, q_max_pu=None):
    return Network(
        [Bus(1, BusType.SLACK),
         Bus(2, BusType.PV, voltage_pu=1.0, q_load_pu=q_load_pu,
             q_min_pu=q_min_pu, q_max_pu=q_max_pu)],
        [Branch(1, 2, 0.0, 0.1)],
        100.0,
    )


def test_pv_bus_without_limits_holds_its_voltage():
    result = solve_power_flow(_pv_two_bus(0.5), tol=1e-12)
    assert result.converged
    slack, gen = result.bus_results
    assert gen["v_pu"] == pytest.approx(1.0, abs=1e-12)
    assert gen["q_gen_pu"] == pytest.approx(0.5, abs=1e-9)
    assert gen["q_limit"] is None
    assert result.q_limited_buses == []


def test_pv_bus_within_its_limits_holds_its_voltage():
    result = solve_power_flow(_pv_two_bus(0.5, q_min_pu=-0.6, q_max_pu=0.6), tol=1e-12)
    gen = result.bus_results[1]
    assert gen["v_pu"] == pytest.approx(1.0, abs=1e-12)
    assert gen["q_gen_pu"] == pytest.approx(0.5, abs=1e-9)
    assert gen["q_limit"] is None
    assert result.q_limited_buses == []


def test_pv_bus_above_q_max_is_held_at_q_max():
    """10 V2 (V2 - 1) = 0.3 - 0.5 gives V2 = (1 + 0.92 ** 0.5) / 2 = 0.979583 pu."""
    result = solve_power_flow(_pv_two_bus(0.5, q_min_pu=-0.3, q_max_pu=0.3), tol=1e-12)
    assert result.converged
    slack, gen = result.bus_results
    v2 = (1.0 + math.sqrt(0.92)) / 2.0
    assert v2 == pytest.approx(0.979583, abs=1e-6)
    assert gen["v_pu"] == pytest.approx(v2, abs=1e-9)
    assert gen["q_gen_pu"] == pytest.approx(0.3, abs=1e-9)
    assert gen["q_limit"] == "max"
    # The slack supplies the rest: Q1 = 10 (1 - V2).
    assert slack["q_net_pu"] == pytest.approx(10.0 * (1.0 - v2), abs=1e-9)
    assert result.q_limited_buses == [2]


def test_pv_bus_below_q_min_is_held_at_q_min():
    """A 0.5 pu capacitive load and q_min -0.3: 10 V2 (V2 - 1) = 0.2, V2 = 1.019615 pu."""
    result = solve_power_flow(_pv_two_bus(-0.5, q_min_pu=-0.3, q_max_pu=0.3), tol=1e-12)
    assert result.converged
    gen = result.bus_results[1]
    v2 = (1.0 + math.sqrt(1.08)) / 2.0
    assert v2 == pytest.approx(1.019615, abs=1e-6)
    assert gen["v_pu"] == pytest.approx(v2, abs=1e-9)
    assert gen["q_gen_pu"] == pytest.approx(-0.3, abs=1e-9)
    assert gen["q_limit"] == "min"
    assert result.q_limited_buses == [2]


@pytest.mark.parametrize("tol", [1e-6, 1e-12])
def test_opposite_limits_restore_voltage_control_and_expose_low_voltage(tol):
    network = Network(
        [Bus(1, BusType.SLACK), Bus(2, BusType.PV, voltage_pu=0.98, q_min_pu=-0.1),
         Bus(3, BusType.PV, voltage_pu=1.0, q_max_pu=0.6),
         Bus(4, BusType.PQ, q_load_pu=0.282, v_min_pu=0.95)],
        [Branch(1, 2, 0.0, 0.1), Branch(2, 3, 0.0, 0.05), Branch(3, 4, 0.0, 0.2)],
        100.0,
    )
    result = solve_power_flow(network, tol=tol)
    assert result.converged
    _, held, regulated, load = result.bus_results
    # At V3 = 1, 30 V2 (V2 - 1) = -0.1 and 5 V4 (V4 - 1) = -0.282.
    v2 = (1 + math.sqrt(1 - 4 * 0.1 / 30)) / 2
    assert load["v_pu"] == pytest.approx(0.94, abs=tol)
    assert load["v_status"] == "low" and result.voltage_violations == [4]
    assert result.q_limited_buses == [2]
    assert held["v_pu"] == pytest.approx(v2, abs=tol)
    assert regulated["v_pu"] == 1.0
    assert regulated["q_gen_pu"] == pytest.approx(20 * (1 - v2) + 5 * 0.06, abs=tol)


def test_one_sided_limit_applies_only_on_its_side():
    result = solve_power_flow(_pv_two_bus(-0.5, q_max_pu=0.3), tol=1e-12)
    gen = result.bus_results[1]
    assert gen["v_pu"] == pytest.approx(1.0, abs=1e-12)
    assert gen["q_limit"] is None


@pytest.mark.parametrize(
    "kwargs, match",
    [
        ({"q_min_pu": 0.4, "q_max_pu": 0.3}, "q_min_pu must be <= q_max_pu"),
        ({"q_max_pu": float("nan")}, "q_max_pu must be finite"),
        ({"q_min_pu": float("-inf")}, "q_min_pu must be finite"),
    ],
)
def test_bad_reactive_limits_are_refused(kwargs, match):
    with pytest.raises(ValueError, match=match):
        Bus(2, BusType.PV, **kwargs)


def _three_bus(q_min_pu=None, q_max_pu=None):
    """The radial slack - PV - PQ case of test_load_flow.py, with optional PV limits."""
    return Network(
        [Bus(1, BusType.SLACK, voltage_pu=1.0),
         Bus(2, BusType.PV, voltage_pu=1.02, p_gen_pu=0.4,
             q_min_pu=q_min_pu, q_max_pu=q_max_pu),
         Bus(3, BusType.PQ, p_load_pu=0.6, q_load_pu=0.3)],
        [Branch(1, 2, 0.02, 0.06), Branch(2, 3, 0.01, 0.04)],
        100.0,
    )


def test_limits_that_do_not_bind_leave_the_solution_unchanged():
    free = solve_power_flow(_three_bus(), tol=1e-12)
    wide = solve_power_flow(_three_bus(q_min_pu=-10.0, q_max_pu=10.0), tol=1e-12)
    assert free.converged and wide.converged
    assert wide.iterations == free.iterations
    assert wide.bus_results == free.bus_results
    assert wide.branch_results == free.branch_results
    assert wide.q_limited_buses == []


def test_lossy_pv_bus_held_below_its_free_output_loses_voltage():
    free_gen = solve_power_flow(_three_bus(), tol=1e-12).bus_results[1]
    q_max = 0.5 * free_gen["q_gen_pu"]
    assert q_max > 0.0
    held = solve_power_flow(_three_bus(q_max_pu=q_max), tol=1e-12)
    assert held.converged
    gen = held.bus_results[1]
    assert gen["q_gen_pu"] == pytest.approx(q_max, abs=1e-9)
    assert gen["p_net_pu"] == pytest.approx(0.4, abs=1e-9)
    assert gen["q_limit"] == "max"
    assert gen["v_pu"] < 1.02
    assert held.q_limited_buses == [2]
