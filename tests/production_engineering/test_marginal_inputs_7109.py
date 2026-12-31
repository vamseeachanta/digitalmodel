"""Input refusals of marginal_well_economics found in report revision J (#7109).

F29: a NaN oil price, price differential, discount rate or interest fraction
gave NaN NPVs, and ``evaluate_well`` still returned a decision. F30: a NaN or
infinite workover cost and a NaN uplift were accepted; a NaN uplift compares
False with 0 and was dropped from the forecast. F31: ``max_horizon_months``
took ``True`` as 1 month and raised TypeError for 12.5.
"""

from __future__ import annotations

import math

import pytest

from digitalmodel.production_engineering.marginal_well_economics import (
    MarginalWellInput,
    WellCosts,
    WorkoverCase,
)

NAN, INF = math.nan, math.inf
COSTS = WellCosts(fixed_opex_usd_per_month=300.0, plugging_cost_usd=30000.0)


def well(**changes):
    fields = {"well_id": "SYNTHETIC-1", "oil_rate_bopd": 3.0, "costs": COSTS,
              "oil_price_usd_per_bbl": 70.0}
    return MarginalWellInput(**{**fields, **changes})


@pytest.mark.parametrize("name", ["oil_price_usd_per_bbl", "price_differential_usd_per_bbl",
                                  "discount_rate_per_yr", "water_rate_bwpd", "oil_rate_bopd",
                                  "decline_rate_per_yr"])
@pytest.mark.parametrize("value", [NAN, INF, -INF])
def test_non_finite_well_inputs_are_refused(name, value):
    with pytest.raises(ValueError, match=name):
        well(**{name: value})


@pytest.mark.parametrize("name", ["royalty_fraction", "severance_tax_fraction",
                                  "working_interest_fraction", "b_factor"])
def test_nan_fractions_are_refused(name):
    with pytest.raises(ValueError, match=name):
        well(**{name: NAN})


@pytest.mark.parametrize("changes", [
    {"cost_usd": NAN, "uplift_bopd": 1.0},
    {"cost_usd": INF, "uplift_bopd": 1.0},
    {"cost_usd": 1.0, "uplift_bopd": NAN},
    {"cost_usd": 1.0, "uplift_bopd": INF},
    {"cost_usd": 1.0, "uplift_bopd": 1.0, "incremental_decline_rate_per_yr": NAN},
    {"cost_usd": 1.0, "uplift_bopd": 1.0, "incremental_decline_rate_per_yr": -0.5},
])
def test_invalid_workover_is_refused(changes):
    with pytest.raises(ValueError):
        WorkoverCase(**changes)


@pytest.mark.parametrize("months", [True, 12.5, 0, NAN])
def test_horizon_must_be_a_positive_integer(months):
    with pytest.raises(ValueError, match="max_horizon_months"):
        well(max_horizon_months=months)


def test_valid_inputs_still_accepted():
    assert well(max_horizon_months=12, discount_rate_per_yr=0.0).max_horizon_months == 12
    assert WorkoverCase(cost_usd=0.0, uplift_bopd=0.0).success_probability == 1.0


def _flat_well(oil_bopd, fixed_opex, shut_in_opex, months):
    from digitalmodel.production_engineering.marginal_well_economics import evaluate_well

    costs = WellCosts(fixed_opex_usd_per_month=fixed_opex, plugging_cost_usd=30000.0,
                      shut_in_opex_usd_per_month=shut_in_opex)
    return evaluate_well(well(oil_rate_bopd=oil_bopd, costs=costs, royalty_fraction=0.125,
                              max_horizon_months=months))


def test_rationale_counts_positive_months_before_the_limit():
    # F33: the economic limit is the first month with negative cash, so a limit
    # of 1 leaves no positive month; the rationale said "1 months".
    result = _flat_well(0.5, 1000.0, 500.0, 360)
    assert result.economic_limit_month == 1
    assert result.decision.value == "plug_now"
    assert "no month of positive cash remains" in result.rationale
    assert "1 months" not in result.rationale


def test_rationale_with_declining_well_counts_limit_minus_one():
    from digitalmodel.production_engineering.marginal_well_economics import evaluate_well

    costs = WellCosts(fixed_opex_usd_per_month=300.0, plugging_cost_usd=30000.0)
    result = evaluate_well(well(oil_rate_bopd=3.0, costs=costs, decline_rate_per_yr=1.0,
                                max_horizon_months=360))
    limit = result.economic_limit_month
    assert limit is not None and limit > 1
    assert len(result.cashflows) == limit - 1
    if result.decision.value == "keep":
        assert f"{limit - 1} months of positive cash remain" in result.rationale
