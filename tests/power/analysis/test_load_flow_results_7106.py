"""Result faults of power/analysis/load_flow found by the #7106 review (F10)."""

import pytest

from digitalmodel.power.analysis.load_flow import (
    Branch, Bus, BusType, Network, solve_power_flow,
)


def _two_bus(p_load_pu, v_min_pu=0.9, v_max_pu=1.1):
    """Lossless 1 pu slack feeding a unity power factor load through x = 0.1 pu."""
    return Network(
        [Bus(1, BusType.SLACK),
         Bus(2, BusType.PQ, p_load_pu=p_load_pu, v_min_pu=v_min_pu, v_max_pu=v_max_pu)],
        [Branch(1, 2, 0.0, 0.1)],
        100.0,
    )


def test_non_converged_result_carries_no_bus_or_branch_values():
    """F10: past the 5 pu transfer limit the last iterate was returned as bus values."""
    result = solve_power_flow(_two_bus(6.0))
    assert result.converged is False
    assert result.bus_results == []
    assert result.branch_results == []
    assert result.voltage_violations == []


def test_converged_bus_below_v_min_is_flagged():
    """F10: v_min_pu was stored but not compared with the solved voltage.

    At 3 pu the closed form gives V2 = 0.9**0.5 = 0.948683 pu, below a 0.95 floor.
    """
    result = solve_power_flow(_two_bus(3.0, v_min_pu=0.95), tol=1e-12)
    assert result.converged
    slack, load = result.bus_results
    assert load["v_pu"] == pytest.approx(0.9 ** 0.5, abs=1e-9)
    assert load["v_status"] == "low"
    assert slack["v_status"] == "ok"
    assert result.voltage_violations == [2]


def test_converged_bus_above_v_max_is_flagged():
    """A slack held at 1.0 pu against a 0.98 pu ceiling is reported high."""
    net = Network(
        [Bus(1, BusType.SLACK, v_max_pu=0.98), Bus(2, BusType.PQ, p_load_pu=1.0)],
        [Branch(1, 2, 0.0, 0.1)],
        100.0,
    )
    result = solve_power_flow(net, tol=1e-12)
    assert result.converged
    assert [b["v_status"] for b in result.bus_results] == ["high", "ok"]
    assert result.voltage_violations == [1]


def test_voltage_on_the_limit_is_within_limits():
    """The limits are inclusive: V = v_min_pu exactly is not a violation."""
    result = solve_power_flow(_two_bus(3.0, v_min_pu=0.9 ** 0.5 - 1e-12), tol=1e-12)
    assert result.bus_results[1]["v_status"] == "ok"
    assert result.voltage_violations == []


@pytest.mark.parametrize("limit,value", [("v_min_pu", 0.95), ("v_max_pu", 0.94)])
@pytest.mark.parametrize("invalid", [float("nan"), float("inf"), None])
def test_invalid_updated_limit_cannot_clear_violation(limit, value, invalid):
    net = _two_bus(3.0, **{limit: value})
    assert solve_power_flow(net).voltage_violations == [2]
    setattr(net.buses[1], limit, invalid)
    with pytest.raises(ValueError, match=limit):
        solve_power_flow(net)
