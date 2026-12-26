"""Input refusals of power/analysis/load_flow found by the #7106 review (F8, F9)."""

import math

import pytest

from digitalmodel.power.analysis.load_flow import Branch, Bus, BusType, Network


def _buses():
    return [Bus(1, BusType.SLACK), Bus(2, BusType.PQ, p_load_pu=1.0)]


def test_branch_to_a_bus_not_in_the_network_is_refused():
    """F8: the network was accepted and solve_power_flow raised KeyError: 9."""
    with pytest.raises(ValueError, match="bus 9"):
        Network(_buses(), [Branch(1, 2, 0.0, 0.1), Branch(2, 9, 0.0, 0.1)], 100.0)


def test_branch_with_both_ends_on_one_bus_is_refused():
    """F8: a self-loop was accepted; it added a shunt to Y and reported a flow."""
    with pytest.raises(ValueError, match="same bus"):
        Branch(2, 2, 0.0, 0.1, tap_ratio=0.9)


@pytest.mark.parametrize(
    "kwargs",
    [
        {"r_pu": math.nan},
        {"x_pu": math.inf},
        {"b_pu": math.nan},
        {"tap_ratio": math.nan},
    ],
)
def test_branch_refuses_non_finite_numbers(kwargs):
    """F9: NaN passed `r == 0 and x == 0` and `tap <= 0`; the solve ran on NaN."""
    values = {"from_bus": 1, "to_bus": 2, "r_pu": 0.0, "x_pu": 0.1, **kwargs}
    with pytest.raises(ValueError, match="finite"):
        Branch(**values)


@pytest.mark.parametrize(
    "kwargs",
    [
        {"voltage_pu": math.nan},
        {"angle_rad": math.inf},
        {"p_gen_pu": math.nan},
        {"q_gen_pu": math.nan},
        {"p_load_pu": math.inf},
        {"q_load_pu": math.nan},
        {"v_max_pu": math.nan},
    ],
)
def test_bus_refuses_non_finite_numbers(kwargs):
    with pytest.raises(ValueError, match="finite"):
        Bus(2, BusType.PQ, **kwargs)
