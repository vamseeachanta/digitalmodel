"""Least-squares, iterative and validation uncertainty (#4835).

Published values: ITTC 7.5-03-01-01 Rev 05 (2024), Tables 1, 3, 4 and 5; ITTC
7.5-03-02-01 Rev 02 (2024), Tables 3, 4, 6 and 7; JCGM 100:2008, Table 1 and
4.4.3. Sources and hashes: docs/domains/cfd/numerical-uncertainty.md.
"""

import json
import math
from pathlib import Path

import pytest

from digitalmodel.verification import GridConvergenceError
from digitalmodel.verification_uncertainty import (
    combined_numerical_uncertainty,
    fit_power_series,
    least_squares_uncertainty,
    repeat_run_uncertainty,
    settled_window_uncertainty,
    validation_statement,
)

ROOT = Path(__file__).resolve().parents[2]

JBC_POINTS = (25_088_000, 15_482_880, 9_216_000, 5_483_520, 3_354_624)
JBC_CF = (3.2148, 3.2116, 3.2075, 3.2021, 3.1945)
JBC_CT = (4.0957, 4.0991, 4.1015, 4.1060, 4.1099)
KCS_POINTS = (12_444_794, 7_368_997, 3_432_556, 1_902_446, 1_084_560, 642_810)
KCS_CF = (2.8074, 2.8091, 2.8476, 2.8402, 2.8504, 2.8571)
KCS_CT = (3.0632, 3.0708, 3.1253, 3.1482, 3.1710, 3.1901)


def size(points):
    return [n ** (-1 / 3) for n in points]


# --- ITTC 7.5-03-01-01, Tables 3 and 5 ------------------------------------- #
# The coefficients are printed to four decimals. Moving each by its rounding of
# 0.00005 moves the fitted p, phi0 and alpha by up to the tolerances here.


@pytest.mark.parametrize(
    "points, values, phi0, alpha, p, tolerance",
    [
        (JBC_POINTS, JBC_CF, 3.2240, -0.0093, 1.717, (0.0006, 0.0006, 0.06)),
        (JBC_POINTS, JBC_CT, 4.0748, 0.0225, 0.7216, (0.0033, 0.0033, 0.075)),
        (KCS_POINTS, KCS_CF, 2.8804, -0.0761, -1.209, (0.0004, 0.0004, 0.010)),
        (KCS_POINTS, KCS_CT, 4.7707, -1.7126, -0.08351, (0.082, 0.082, 0.0045)),
    ],
)
def test_ittc_free_order_fit(points, values, phi0, alpha, p, tolerance):
    fit = fit_power_series(size(points), values, "p", weighted=True)
    assert fit.phi0 == pytest.approx(phi0, abs=tolerance[0])
    assert fit.alpha[0] == pytest.approx(alpha, abs=tolerance[1])
    assert fit.exponents[0] == pytest.approx(p, abs=tolerance[2])


@pytest.mark.parametrize(
    "points, values, model, sigma, error, uncertainty",
    [
        (JBC_POINTS, JBC_CF, "p", 0.0001, 0.0093, 0.0118),
        (JBC_POINTS, JBC_CT, "p", 0.0002, 0.0225, 0.0286),
        (KCS_POINTS, KCS_CF, "12", 0.0041, 0.0898, 0.1186),
        (KCS_POINTS, KCS_CT, "12", 0.0037, 0.1584, 0.2067),
    ],
)
def test_ittc_tables_follow_from_the_weighted_fit_without_the_grid_count(
    points, values, model, sigma, error, uncertainty
):
    """The printed sigma lacks the n_g of Eca and Hoekstra's Appendix B.

    With that sigma, the weighted fit and the printed safety factor of 1.25,
    the printed uncertainties follow. This is ITTC's arithmetic, not the rule.
    """
    fit = fit_power_series(size(points), values, model, weighted=True)
    printed_sigma = fit.sigma / math.sqrt(len(points))
    assert printed_sigma == pytest.approx(sigma, abs=0.00006)
    assert abs(fit.error(1)) == pytest.approx(error, abs=0.0004)
    total = 1.25 * abs(fit.error(1)) + printed_sigma + abs(values[0] - fit.value(1))
    assert total == pytest.approx(uncertainty, abs=0.0004)


def test_jbc_by_the_published_rules():
    friction = least_squares_uncertainty(size(JBC_POINTS), JBC_CF)
    assert friction.behaviour == "monotonic"
    assert (friction.fit.model, friction.fit.weighted) == ("p", True)
    assert friction.data_range == pytest.approx(0.0051, abs=5e-5)
    assert friction.safety_factor == 1.25
    assert friction.uncertainty == pytest.approx(0.0118, abs=0.0003)  # published
    assert friction.uncertainty == pytest.approx(0.011579, abs=2e-6)

    # The unweighted fit has the smaller deviation once n_g is included.
    total = least_squares_uncertainty(size(JBC_POINTS), JBC_CT)
    assert (total.fit.model, total.fit.weighted) == ("p", False)
    assert total.uncertainty == pytest.approx(0.027125, abs=2e-6)  # 0.0286 printed
    assert total.safety_factor == 1.25


@pytest.mark.parametrize(
    "values, data_range, uncertainty",
    [(KCS_CF, 0.0099, 0.268584), (KCS_CT, 0.02538, 0.500608)],
)
def test_kcs_by_the_published_rules_needs_a_safety_factor_of_three(
    values, data_range, uncertainty
):
    """Table 5 prints F_S = 1.25 with p < 0.5; Section 3.2 gives 3 there."""
    result = least_squares_uncertainty(size(KCS_POINTS), values)
    assert result.behaviour == "anomalous"
    assert result.order is None
    assert all(fit.exponents[0] < 0 for fit in result.free_order_fits)
    assert result.fit.model == "12"  # as published
    assert result.data_range == pytest.approx(data_range, abs=5e-5)
    assert result.safety_factor == 3
    assert result.uncertainty == pytest.approx(uncertainty, abs=2e-6)


# --- Behaviour of the rules ------------------------------------------------- #


def test_exact_second_order_series():
    h = [0.4, 0.1, 0.3, 0.2]  # any order, any unit
    result = least_squares_uncertainty(h, [5 + 2 * x**2 for x in h])
    assert result.h == (0.1, 0.2, 0.3, 0.4)
    assert result.behaviour == "monotonic"
    assert result.order == pytest.approx(2, abs=1e-5)
    assert result.fit.phi0 == pytest.approx(5)
    assert result.error_estimate == pytest.approx(0.02)
    assert result.safety_factor == 1.25
    # Without scatter the bound is the grid convergence index.
    assert result.uncertainty == pytest.approx(1.25 * 0.02, rel=1e-5)
    assert result.uncertainty_by_grid[-1] == pytest.approx(1.25 * 0.32, rel=1e-5)
    assert result.interval[0] < 5 < result.interval[1]


def test_unequal_ratios_recover_a_fractional_order():
    h = [1, 1.3, 1.9, 2.2, 3.5]
    result = least_squares_uncertainty(h, [-4 + 0.3 * x**1.4 for x in h])
    assert result.order == pytest.approx(1.4, abs=1e-6)
    assert result.uncertainty == pytest.approx(1.25 * 0.3, rel=1e-5)


@pytest.mark.parametrize("amplitude", [0.002, 0.2])
def test_oscillating_series_reports_a_bound_and_no_order(amplitude):
    h = [1, 1.25, 1.5, 2, 2.5]
    values = [10 + amplitude * x * (-1) ** i for i, x in enumerate(h)]
    result = least_squares_uncertainty(h, values)
    assert result.behaviour == "oscillatory"
    assert result.order is None
    assert result.safety_factor == 3
    assert result.fit.model in ("1", "2", "12")
    assert math.isfinite(result.uncertainty)
    assert result.uncertainty > abs(values[0] - 10)  # covers the true limit
    if result.scatter_ratio >= 1:  # Eq. (21), by hand
        rest = result.fit.sigma + abs(values[0] - result.fit.value(1))
        by_hand = 3 * result.scatter_ratio * (abs(result.error_estimate) + rest)
        assert result.uncertainty == pytest.approx(by_hand)
    else:
        pytest.fail("this series was chosen to have scatter above the data range")


def test_order_above_two_falls_back_to_fixed_exponents():
    h = [1, 2, 3, 4]
    result = least_squares_uncertainty(h, [1 + 0.1 * x**3 for x in h])
    assert result.order == pytest.approx(3, abs=1e-6)
    assert result.fit.model == "2"
    assert result.safety_factor == 3
    assert result.uncertainty > 3 * 0.1  # wider than the free-order estimate


def test_order_just_above_two_keeps_the_lower_safety_factor():
    h = [1, 1.2, 1.5, 2]
    result = least_squares_uncertainty(h, [1 + 0.1 * x**2.05 for x in h])
    assert 2 < result.order < 2.1
    assert result.fit.model == "2"
    assert result.safety_factor == 1.25


def test_low_order_falls_back_and_diverging_series_has_no_order():
    h = [1, 2, 3, 4]
    low = least_squares_uncertainty(h, [1 + x**0.3 for x in h])
    assert low.order == pytest.approx(0.3, abs=1e-6)
    assert low.fit.model == "12"
    assert low.safety_factor == 3
    diverging = least_squares_uncertainty(h, [1 + 1 / x for x in h])
    assert diverging.behaviour == "anomalous"
    assert diverging.order is None


def test_order_at_the_search_limit_is_not_reported():
    result = least_squares_uncertainty([1, 2, 4, 8], [1, 1, 1, 2])
    assert all(fit.order_at_search_limit for fit in result.free_order_fits)
    assert result.order is None
    assert result.safety_factor == 3


def test_result_scales_with_the_unit():
    base = least_squares_uncertainty(size(KCS_POINTS), KCS_CT)
    scaled = least_squares_uncertainty(
        [1000 * x for x in size(KCS_POINTS)], [-1e-3 * y for y in KCS_CT]
    )
    assert scaled.uncertainty == pytest.approx(1e-3 * base.uncertainty, rel=1e-9)


@pytest.mark.parametrize(
    "h, f, message",
    [
        ([1, 2, 3], [1, 2, 4], "at least 4"),
        ([1, 2, 2, 3], [1, 2, 3, 4], "same size"),
        ([1, 2, math.nan, 3], [1, 2, 3, 4], "sizes must be"),
        ([0, 1, 2, 3], [1, 2, 3, 4], "sizes must be"),
        ([1, 2, 3, 4], [1, math.nan, 3, 4], "values must be"),
        ([1, 2, 3, 4], [1, 2, math.inf, 4], "values must be"),
        ([1, 2, 3, 4], [1, 2, 3], "paired"),
        ([1, 2, 3, 4], [7, 7, 7, 7], "same value"),
    ],
)
def test_unusable_grid_sets_are_refused(h, f, message):
    with pytest.raises(GridConvergenceError, match=message):
        least_squares_uncertainty(h, f)


# --- Iterative and repeat-run uncertainty ------------------------------------ #


def test_settled_window_uses_the_last_two_periods():
    start_up = [50.0] * 10
    cycle = [10.0, 10.3, 10.0, 9.7]
    result = settled_window_uncertainty(start_up + cycle * 4, samples_per_period=4)
    assert result.uncertainty == pytest.approx(0.3)
    assert result.mean == pytest.approx(10)
    assert result.drift == pytest.approx(0)
    assert result.oscillating


def test_drift_is_not_called_an_oscillation():
    result = settled_window_uncertainty(range(20), samples_per_period=4)
    assert not result.oscillating
    assert result.drift == 4
    assert result.uncertainty == 3.5


@pytest.mark.parametrize(
    "history, period",
    [([1, 2, 1, 2, 1, 2, 1], 4), ([1, 2, math.nan, 2], 2), ([1, 2, 1, 2], 1)],
)
def test_unusable_histories_are_refused(history, period):
    with pytest.raises(ValueError):
        settled_window_uncertainty(history, samples_per_period=period)


def test_gum_repeated_observations():
    """JCGM 100:2008, 4.4.3: mean 100.145, s = 1.489, s/sqrt(20) = 0.333."""
    observations = [
        96.90, 98.18, 98.25, 98.61, 99.03, 99.49, 99.56, 99.74, 99.89, 100.07,
        100.33, 100.42, 100.68, 100.95, 101.11, 101.20, 101.57, 101.84, 102.36, 102.72,
    ]  # fmt: skip
    result = repeat_run_uncertainty(observations)
    assert result.runs == 20
    assert result.mean == pytest.approx(100.145, abs=5e-4)
    assert result.standard_deviation == pytest.approx(1.489, abs=5e-4)
    assert result.coverage_factor == pytest.approx(2.09, abs=5e-3)  # Table G.2, v = 19
    assert result.uncertainty_of_mean / result.coverage_factor == pytest.approx(
        0.333, abs=5e-4
    )
    assert result.uncertainty_of_one_run == pytest.approx(2.093 * 1.489, abs=2e-3)


@pytest.mark.parametrize("runs", [[1.0], [1.0, math.nan]])
def test_unusable_repeats_are_refused(runs):
    with pytest.raises(ValueError):
        repeat_run_uncertainty(runs)


def test_numerical_parts_combine():
    parts = {"grid": 3.0, "iterative": 4.0}
    assert combined_numerical_uncertainty(**parts) == pytest.approx(5)
    assert combined_numerical_uncertainty(**parts, rule="sum") == pytest.approx(7)
    everything = combined_numerical_uncertainty(grid=2, iterative=4, time_step=5, other=6)
    assert everything == pytest.approx(9)
    with pytest.raises(ValueError):
        combined_numerical_uncertainty(grid=-1, iterative=0)
    with pytest.raises(ValueError):
        combined_numerical_uncertainty(grid=1, iterative=math.nan)


# --- Validation statement ---------------------------------------------------- #


@pytest.mark.parametrize(
    "error, u_v, u_data, u_numerical",
    [
        (7.2, 3.1, 2.5, 1.7),  # Table 3, total resistance, % of data
        (8.5, 2.6, 2.5, 0.4),
        (5.9, 4.4, 2.5, 3.7),  # Table 4
        (8.1, 3.0, 2.5, 1.5),
        (5.2, 4.5, 3.7, 2.6),  # Table 6, wave profile, % of maximum
        (5.5, 3.8, 3.7, 1.0),
        (5.5, 5.1, 3.7, 3.6),  # Table 7
        (6.6, 3.9, 3.7, 1.4),
    ],
)
def test_ittc_series_60_validation(error, u_v, u_data, u_numerical):
    # ITTC takes data minus result, so the result lies below the data.
    statement = validation_statement(
        100 - error, 100, u_data=u_data, u_input=0, u_numerical=u_numerical
    )
    assert statement.error == pytest.approx(-error)
    assert statement.uncertainty == pytest.approx(u_v, abs=0.1)  # one-decimal inputs
    assert not statement.validated  # as published
    assert statement.text.startswith("not validated")


def test_validated_only_when_the_error_is_below_the_uncertainty():
    terms = {"u_data": 2.0, "u_input": 1.0, "u_numerical": 2.0}  # U_V = 3
    inside = validation_statement(102.9, 100, **terms)
    assert inside.uncertainty == pytest.approx(3)
    assert inside.validated
    assert inside.text.startswith("validated at level U_V = 3")
    assert not validation_statement(103, 100, **terms).validated  # equal is not below
    assert not validation_statement(97, 100, **terms).validated
    assert not validation_statement(100, 100, u_data=0, u_input=0, u_numerical=0).validated


@pytest.mark.parametrize("bad", [-1.0, math.nan, math.inf])
def test_validation_refuses_bad_terms(bad):
    with pytest.raises(ValueError, match="u_input"):
        validation_statement(1, 1, u_data=1, u_input=bad, u_numerical=1)
    with pytest.raises(ValueError):
        validation_statement(math.nan, 1, u_data=1, u_input=1, u_numerical=1)
    with pytest.raises(TypeError):
        validation_statement(1, 1, u_data=1, u_numerical=1)  # input term left out


# --- The committed run record with five grids ------------------------------- #


def test_sloshing_record_with_five_grids():
    record = json.loads((ROOT / "docs/api/cfd/sloshing-convergence.json").read_text())
    sweep = record["mesh_sweep"]
    assert len({run["dt"] for run in sweep}) == 1
    result = least_squares_uncertainty(
        [1 / run["cells_per_breadth"] for run in sweep],
        [run["freq_meas_hz"] for run in sweep],
    )
    assert result.f[0] == 0.755807
    assert result.order == pytest.approx(0.164, abs=1e-3)
    assert (result.fit.model, result.safety_factor) == ("12", 3)
    assert result.uncertainty == pytest.approx(3.98e-4, abs=1e-6)
    gap = result.f[0] - record["analytical_freq_hz"]
    assert abs(gap) / result.uncertainty == pytest.approx(5.65, abs=0.02)


def test_decimal_rss_boundary():
    # sqrt(.06^2 + .08^2) = .1 exactly in decimal.
    for result, expected in [(10.1, False), (9.9, False), (10.09999, True)]:
        assert validation_statement(result, 10, u_data=.06, u_input=.08, u_numerical=0).validated is expected


@pytest.mark.parametrize("key", ["result", "data", "u_data", "u_input", "u_numerical"])
def test_validation_refuses_boolean(key):
    args = dict(result=1.5, data=1, u_data=.1, u_input=0, u_numerical=0)
    args[key] = True
    with pytest.raises(ValueError):
        validation_statement(**args)


def test_masked_window_is_not_settled():
    import numpy as np

    with pytest.raises(ValueError):
        settled_window_uncertainty(np.ma.array([10.] * 8, mask=True), samples_per_period=4)


def test_masked_grid_cannot_be_fitted():
    import numpy as np

    with pytest.raises(GridConvergenceError):
        least_squares_uncertainty([1, 2, 3, 4], np.ma.array([101, 104, 109, 116], mask=True))
