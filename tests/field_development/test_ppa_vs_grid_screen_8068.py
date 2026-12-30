"""PPA against grid cost screen (#8068, item 2)."""

import math
from datetime import datetime, timedelta

import numpy as np
import pytest

from digitalmodel.economics.ppa_vs_grid_screen import (
    NOT_ESTABLISHED,
    hourly_cfe_match,
    levelised_escalating_price,
    ppa_vs_grid_cost_screen,
)


def _screen(**overrides):
    kwargs = dict(
        contract_price_per_mwh=50.0, term_years=3, escalation_pct=2.0,
        load_shape_mwh=[10.0, 10.0, 10.0, 10.0], region="ERCT",
        carbon_free_shape_mwh=[0.0, 5.0, 15.0, 10.0], discount_rate=0.07,
    )
    kwargs.update(overrides)
    return ppa_vs_grid_cost_screen(**kwargs)


def test_levelised_price_matches_hand_check():
    # 50, 51, 52.02 discounted at 7 %: 133.7382 / 2.624316 = 50.961
    assert levelised_escalating_price(50.0, 3, 2.0, 0.07) == pytest.approx(50.961, abs=5e-4)


def test_levelised_price_closed_forms():
    # No discounting: the plain mean of the yearly prices.
    assert levelised_escalating_price(100.0, 2, 10.0, 0.0) == pytest.approx(105.0, rel=1e-12)
    # Escalation equal to the discount rate: P N / ((1 + r) * annuity factor).
    r, n = 0.05, 10
    annuity = (1 - (1 + r) ** -n) / r
    expected = 40.0 * n / ((1 + r) * annuity)
    assert levelised_escalating_price(40.0, n, 5.0, r) == pytest.approx(expected, rel=1e-12)
    # One year, or no escalation: the first-year price.
    assert levelised_escalating_price(40.0, 1, 7.0, 0.08) == pytest.approx(40.0, rel=1e-12)
    assert levelised_escalating_price(40.0, 25, 0.0, 0.08) == pytest.approx(40.0, rel=1e-12)


def test_hourly_match_counts_only_coincident_hours():
    result = hourly_cfe_match([10.0, 10.0, 10.0, 10.0], [0.0, 5.0, 15.0, 10.0])
    # min per hour 0 + 5 + 10 + 10 = 25 of 40; the 5 MWh surplus in hour 3 is not counted.
    assert result["matched_mwh"] == pytest.approx(25.0)
    assert result["match_pct"] == pytest.approx(62.5)


def test_match_is_exactly_100_on_equal_shapes_built_from_decimals():
    load = [0.1 * k for k in range(1, 25)]
    assert hourly_cfe_match(load, list(load))["match_pct"] == pytest.approx(100.0, rel=1e-12)
    assert hourly_cfe_match(np.array([3], dtype=np.int32), np.array([3], dtype=np.int32))[
        "match_pct"
    ] == 100.0


def test_screen_reports_grid_premium_and_avoided_emissions():
    result = _screen(grid_price_per_mwh=45.0, grid_escalation_pct=3.0,
                     emission_factor_t_per_mwh=0.4)
    grid = levelised_escalating_price(45.0, 3, 3.0, 0.07)
    assert result["levelised_grid_usd_per_mwh"] == pytest.approx(grid)
    assert result["premium_over_grid_usd_per_mwh"] == pytest.approx(
        result["levelised_contract_usd_per_mwh"] - grid
    )
    assert result["avoided_tco2e"] == pytest.approx(25.0 * 0.4)
    assert result["region"] == "ERCT"


def test_screen_without_data_says_not_established():
    result = _screen()
    assert result["levelised_grid_usd_per_mwh"] is None
    assert result["premium_over_grid_usd_per_mwh"] is None
    assert result["avoided_tco2e"] is None
    assert result["price_basis"] == NOT_ESTABLISHED
    assert result["emission_basis"] == NOT_ESTABLISHED
    assert result["basis_risk_band"].startswith(NOT_ESTABLISHED)


def test_numpy_integer_inputs_are_accepted():
    result = _screen(contract_price_per_mwh=np.int32(50), term_years=np.int32(3),
                     escalation_pct=np.int64(2), load_shape_mwh=np.full(4, 10, dtype=np.int32))
    assert result["levelised_contract_usd_per_mwh"] == pytest.approx(50.961, abs=5e-4)


@pytest.mark.parametrize("name", [
    "contract_price_per_mwh", "term_years", "escalation_pct", "discount_rate",
    "grid_price_per_mwh", "grid_escalation_pct", "emission_factor_t_per_mwh",
])
@pytest.mark.parametrize("bad", [
    True, np.bool_(False), math.nan, math.inf, None, "50", 1 + 2j,
    timedelta(days=1), datetime(2026, 1, 1), np.ma.masked_array(1.0, mask=True),
])
def test_scalar_inputs_refuse_non_real_values(name, bad):
    if bad is None and name in ("grid_price_per_mwh", "emission_factor_t_per_mwh"):
        pytest.skip("None means the optional input is left out")
    with pytest.raises((TypeError, ValueError)):
        _screen(**{name: bad})


@pytest.mark.parametrize("name", ["load_shape_mwh", "carbon_free_shape_mwh"])
@pytest.mark.parametrize("bad", [
    [10.0, math.nan, 10.0, 10.0], [10.0, True, 10.0, 10.0], [10.0, -1.0, 10.0, 10.0],
    np.ma.masked_array([10.0] * 4, mask=[0, 1, 0, 0]), np.array([1 + 1j] * 4), [], None,
    np.array([timedelta(hours=1)] * 4), [[10.0, 10.0], [10.0, 10.0]], ["a", "b", "c", "d"],
])
def test_shapes_refuse_bad_entries(name, bad):
    with pytest.raises((TypeError, ValueError)):
        _screen(**{name: bad})


@pytest.mark.parametrize("overrides", [
    {"term_years": 0}, {"term_years": 2.5}, {"escalation_pct": -100.0},
    {"escalation_pct": 100.0 + 1e-9}, {"discount_rate": -0.01},
    {"load_shape_mwh": [0.0, 0.0, 0.0, 0.0]}, {"carbon_free_shape_mwh": [1.0, 2.0, 3.0]},
    {"region": ""}, {"region": None}, {"region": 5}, {"price_basis": True},
    {"emission_basis": ""},
])
def test_screen_refuses_out_of_domain_inputs(overrides):
    with pytest.raises((TypeError, ValueError)):
        _screen(**overrides)


def test_domain_edges_are_accepted():
    # Upper escalation edge, built as a sum of decimal steps.
    edge = sum([10.0] * 10)
    assert math.isclose(edge, 100.0, rel_tol=1e-9)
    assert levelised_escalating_price(1.0, 2, edge, 0.0) == pytest.approx(1.5)
    # Whole years given as a float, zero price, zero emission factor.
    assert levelised_escalating_price(0.0, 3.0, 2.0, 0.07) == 0.0
    assert _screen(emission_factor_t_per_mwh=0.0)["avoided_tco2e"] == 0.0
    # A single hour, and a supply that is zero in the first and last hour.
    assert hourly_cfe_match([4.0], [0.0])["match_pct"] == 0.0
    assert hourly_cfe_match([1.0, 1.0, 1.0], [0.0, 1.0, 0.0])["match_pct"] == pytest.approx(
        100.0 / 3.0
    )


@pytest.mark.parametrize("buffer", [bytearray(b"0" * 24), memoryview(b"0" * 24)])
def test_ascii_zero_is_not_48_mwh(buffer):
    with pytest.raises((ValueError, TypeError)):
        hourly_cfe_match([10] * 24, buffer)
    assert hourly_cfe_match([10] * 24, [0] * 24)["matched_mwh"] == 0


# F9 (#8241, economics report revision F): the direct sums overflow on long or
# steeply escalating contracts and returned NaN or inf without an error.
def test_long_escalating_term_is_finite_by_the_geometric_series():
    # q = 1.5 / 1.6 and d = 1 / 1.6; both sums are geometric series of 2000 terms.
    # L = 40 (1 - q^N) / (1 - q) / ((1 - d^N) / (1 - d)) = 40 x 10 / (5 / 3) = 240.
    q, d, n = 1.5 / 1.6, 1.0 / 1.6, 2000
    expected = 40.0 * ((1 - q**n) / (1 - q)) / ((1 - d**n) / (1 - d))
    assert expected == pytest.approx(240.0, rel=1e-12)
    assert levelised_escalating_price(40.0, n, 50.0, 0.6) == pytest.approx(expected, rel=1e-9)


def test_very_long_term_converges_to_the_perpetuity_ratio():
    # N -> infinity: L = P1 (1 - 1/1.1) / (1 - 1.01/1.1) = 40 x 10 / 9.
    assert levelised_escalating_price(40.0, 100_000, 1.0, 0.1) == pytest.approx(400.0 / 9.0, rel=1e-9)


@pytest.mark.parametrize("args", [(1e308, 3, 100.0, 0.0), (40.0, 2000, 50.0, 0.0)])
def test_levelised_price_beyond_float_range_is_refused(args):
    with pytest.raises(ValueError, match="not representable"):
        levelised_escalating_price(*args)


def test_zero_price_stays_zero_when_the_escalation_overflows():
    assert levelised_escalating_price(0.0, 2000, 50.0, 0.0) == 0.0
