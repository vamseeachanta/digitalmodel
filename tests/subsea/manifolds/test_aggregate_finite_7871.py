"""Module report #7871: non-finite rates or capacity cannot give a header answer."""

import math

import pytest

from digitalmodel.subsea.manifolds.flow_aggregator import aggregate_flow


def test_finite_rates_keep_their_answer():
    r = aggregate_flow([{"q_oil": 100.0, "q_water": 50.0, "q_gas": 10.0}], q_capacity=160.0, common_basis=True)
    assert (r.q_total, r.within_capacity) == (160.0, True)


@pytest.mark.parametrize("phase", ["q_oil", "q_gas", "q_water"])
@pytest.mark.parametrize("value", [math.nan, math.inf])
def test_non_finite_phase_rate_is_refused(phase, value):
    # Main: NaN passes "rate < 0" and returns a NaN header total and water cut.
    well = {"q_oil": 100.0, "q_water": 50.0, "q_gas": 10.0, phase: value}
    with pytest.raises(ValueError, match="finite"):
        aggregate_flow([well], q_capacity=1000.0)


@pytest.mark.parametrize("capacity", [math.nan, math.inf])
def test_non_finite_capacity_is_refused(capacity):
    # Main: an infinite capacity reads as within capacity for any total.
    with pytest.raises(ValueError, match="finite"):
        aggregate_flow([{"q_oil": 100.0}], q_capacity=capacity)
