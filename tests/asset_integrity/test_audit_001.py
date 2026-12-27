"""Synthetic engineering checks for the four asset-integrity audit modules."""

import math

import numpy as np
import pytest

from digitalmodel.asset_integrity import air_gap as air
from digitalmodel.asset_integrity import api579_coverage as coverage
from digitalmodel.asset_integrity import applicability as app
from digitalmodel.asset_integrity import campaign_comparability as campaign


BASIS = air.AirGapBasis(air.Elevation(17, "D"), air.Elevation(2, "D"), 14, 0)


def test_contact_agrees_with_inundation():
    # 17 - (1 + 2^-52) - 2 - 14 = -2^-52 m, below the zero minimum.
    movement = math.nextafter(1.0, 2.0)
    result = air.calculate_air_gap(BASIS, movement)
    assert result.clearance_m == result.margin_m == -(2**-52)
    assert not result.meets_required_clearance
    assert air.evaluate_sampled_air_gap(
        BASIS, [air.SubsidenceSample(2026, movement)]
    ).first_sampled_breach == 2026


@pytest.mark.parametrize("samples", [[None], True, "2026", iter(())])
def test_missing_sample_is_not_a_breach_history(samples):
    with pytest.raises(ValueError, match="sample"):
        air.evaluate_sampled_air_gap(BASIS, samples)


@pytest.mark.parametrize("cfg", [None, "", True, []])
def test_coverage_requires_a_configuration(cfg):
    with pytest.raises(ValueError, match="cfg"):
        coverage.router(cfg)


@pytest.mark.parametrize("value, limit", [
    (False, 0.8), (0.9, True), (0.9, math.inf), (-math.inf, 0.8),
    (-0.1, 0.8), ("10", "2"), (None, 0.8), (math.nan, 0.8),
])
def test_depth_limit_requires_physical_numbers(value, limit):
    with pytest.raises(ValueError, match="value|limit"):
        app.check_upper_limit(value, limit, flag="X", quantity="d/t", method="synthetic")


@pytest.mark.parametrize("record", [
    app.Applicability(ok="False"), app.Applicability(ok=math.nan),
    app.Applicability(flags=["X"], notes=["outside"]),
])
def test_exports_preserve_invalid_applicability(record):
    assert record.to_dict()["ok"] is False
    assert record.legacy_details()["within_applicability"] is False


@pytest.mark.parametrize("results", [[], None, ""])
def test_no_results_cannot_establish_validity(results):
    assert app.collect(results).flags == [app.APPLICABILITY_RECORD_MISSING_FLAG]


def test_null_details_mean_unknown_validity():
    assert app.from_details(None, flag="X").flags == [app.APPLICABILITY_RECORD_MISSING_FLAG]


@pytest.mark.parametrize("df", [True, math.inf, math.nan, 1.1, None, "2"])
def test_sample_degrees_of_freedom_are_integers(df):
    with pytest.raises(ValueError, match="df"):
        campaign.t_quantile_95(df)


@pytest.mark.parametrize("readings", [None, [0, math.nan], [True, True], [1, None], ["1", 2]])
def test_differences_require_real_readings(readings):
    with pytest.raises(ValueError, match="differences"):
        campaign.gauge_from_short_interval(readings)


def test_integer_gauge_readings():
    gauge = campaign.gauge_from_short_interval(np.array([1, 2]))
    assert gauge.mean_difference == 1.5
    assert gauge.difference_sd == pytest.approx(math.sqrt(0.5))


def test_unrounded_student_limits():
    # df=1 is Cauchy, so t(.975) = tan(.475 pi). Mean=12.7061 and SE=1.
    t1 = math.tan(0.475 * math.pi)
    gauge = campaign.gauge_from_short_interval([11.7061, 13.7061])
    assert not gauge.offset_established
    assert gauge.mean_ci95[0] == pytest.approx(12.7061 - t1, abs=1e-8)


def test_article_count_does_not_round_down_the_half_width():
    # Same df=1 quantile gives 5.8400183 > 5.84. At df=2, integrating
    # the t density gives CDF(x) = (1 + x/sqrt(x*x+2))/2.
    assert campaign.reference_set_size(0.65, 5.84) == 3
    assert 0.65 * math.sqrt(2 * 0.95**2 / (1 - 0.95**2)) / math.sqrt(3) < 5.84


@pytest.mark.parametrize("contrasts, elapsed, rates", [
    ({1: True}, {1: 2}, [0]), ({1: 3}, {1: True}, [3]), ({1: 3}, {1: 2}, [True]),
    (None, {}, []), ({1: 1}, {1: None}, [1]), ({1: 1}, {1: 2}, None),
])
def test_offsets_require_numeric_inputs(contrasts, elapsed, rates):
    with pytest.raises(ValueError, match="contrasts|elapsed|rates"):
        campaign.invariance_family(contrasts, elapsed, rates)


def test_signed_offset_from_unsigned_readings():
    one, two = np.uint8(1), np.uint8(2)
    row, = campaign.invariance_family({1: one}, {1: two}, [one])
    assert row.reference_minus_campaign_offset == (-1,)  # 1 - 1*2


@pytest.mark.parametrize("sd, tol, options", [
    (True, 1, {}), (1, True, {}), (1, 1, {"sd_is_estimated": None}),
    (1, 1, {"sd_is_estimated": "False"}), (1, 1, {"max_articles": None}),
    (1, 1, {"max_articles": 10.5}),
])
def test_article_inputs(sd, tol, options):
    with pytest.raises(ValueError, match="difference_sd|tolerance|sd_is_estimated|max_articles"):
        campaign.reference_set_size(sd, tol, **options)


@pytest.mark.parametrize("sd, interval, options", [
    (True, 1, {}), (1, True, {}), (1, 1, {"power": None}), (1, 1, {"two_sided": None}),
])
def test_rate_inputs(sd, interval, options):
    with pytest.raises(ValueError, match="difference_sd|interval|power|two_sided"):
        campaign.minimum_detectable_rate(sd, 1, interval, **options)


@pytest.mark.parametrize("two_sided", [True, False])
def test_null_already_gives_five_percent_rejection(two_sided):
    assert campaign.minimum_detectable_rate(1, 1, 1, power=0.01, two_sided=two_sided) == 0


def test_power_includes_both_normal_tails():
    # Unit standard error and interval. Integrate the two tails beyond ±z.
    d = campaign.minimum_detectable_rate(1, 1, 1, power=0.10)
    z = 1.959963984540054
    tails = sum(math.erfc((z + shift) / math.sqrt(2)) / 2 for shift in (d, -d))
    assert tails == pytest.approx(0.10, abs=1e-10)


@pytest.mark.parametrize("sd", [True, None, "1"])
def test_variance_requires_numeric_scatter(sd):
    with pytest.raises(ValueError, match="gauge_sd"):
        campaign.variance_budget(1, sd)


def test_variance_does_not_overflow_integer_readings():
    budget = campaign.variance_budget(np.int16(300), np.int16(100))
    assert budget.residual_sd == pytest.approx(math.sqrt(80000))
    assert budget.gauge_fraction_of_variance == pytest.approx(1 / 9)
