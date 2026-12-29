"""Finite-sample inference and hand-computed OrcaFlex trends."""

import numpy as np
import pandas as pd
import pytest

from digitalmodel.solvers.orcaflex.results_analysis.statistical_analysis import (
    StatisticalAnalysisService,
)


@pytest.fixture
def service():
    return StatisticalAnalysisService()


@pytest.mark.parametrize("last, test, key, expected", [
    (30, "kstest", "kolmogorov_smirnov", .00323),
    (19, "jarque_bera", "jarque_bera", .01352),
])
def test_fitted_normal_null(service, last, test, key, expected):
    # Seed 42 gives 322 KS and 1,351 JB exceedances in 99,999 draws.
    # Include the observation in both counts and in the denominator.
    out = service.analyze_distribution(np.array([*range(1, 10), last]), [test])
    row = out["normality_tests"][key]
    assert row["p_value"] == pytest.approx(expected, abs=1e-12)
    assert not row["is_normal"] and out["recommended_analysis"] == "non_parametric"


def test_exact_spearman(service):
    data = pd.DataFrame({"x": [1, 2, 3, 4], "y": [2, 4, 6, 8]})
    out = service.calculate_correlation_matrix(data, "spearman")
    assert out["p_value_matrix"][0][1] == pytest.approx(2 / 24)
    assert not out["significance_matrix"][0][1]


def test_chronological_moving_mean(service):
    t = [0, 5, 1, 4, 2, 3]
    out = service.perform_trend_analysis(pd.DataFrame({"t": t, "y": t}), "t", "y", "moving_average")
    assert out["slope"] == pytest.approx(1)


def test_method_selection(service):
    data = pd.DataFrame({"x": [1, 2, 3, 4, 5], "y": [1, 2, 3, 4, 100]})
    out = service.calculate_correlation_matrix(data, "Pearson")
    assert out["correlation_matrix"][0][1] == pytest.approx(200 / np.sqrt(10 * 7610))
    assert not out["significance_matrix"][0][1]
    for method in (None, "other"):
        with pytest.raises(ValueError):
            service.calculate_correlation_matrix(data, method)


@pytest.mark.parametrize("bad", [-.1, -.95, np.nan, True, 1])
def test_invalid_confidence(service, bad):
    with pytest.raises(ValueError):
        service.calculate_correlation_matrix(pd.DataFrame({"x": [1, 2, 3]}), confidence_level=bad)
    with pytest.raises(ValueError):
        service.calculate_confidence_interval(np.array([10, 12, 14]), bad)


def test_single_precision_input(service):
    x = np.array([10000, 10000.001, 10000.002, 10000.003], dtype=np.float32)
    out = service.calculate_correlation_matrix(pd.DataFrame({"x": x, "y": range(4)}))
    assert out["correlation_matrix"][0][1] == pytest.approx(1)
    # Adjacent stored values differ by exactly 1/1024.
    for row in (service.calculate_confidence_interval(x), service.analyze_distribution(x)["basic_statistics"]):
        assert row["std_dev"] == pytest.approx(np.sqrt(5 / 3) / 1024)


@pytest.mark.parametrize("method", ["linear", "moving_average"])
def test_flat_series(service, method):
    data = pd.DataFrame({"t": range(6), "y": [5] * 6})
    trend = service.perform_trend_analysis(data, "t", "y", method)
    assert trend["trend_direction"] == "flat"
    report = service.generate_statistical_report({"regression": trend})
    assert report["summary"]["trend_direction"] == "flat"


@pytest.mark.parametrize("sample", [[1, 2], [1, 1.01], [-5e6, 7.0]])
def test_two_point_fitted_tests_unevaluable(service, sample):
    # Point 8: any two distinct points standardise to -+1/sqrt(2).
    out = service.analyze_distribution(np.array(sample), ["kstest", "jarque_bera", "shapiro"])
    for row in out["normality_tests"].values():
        assert row["reason"] == "too_few_samples" and np.isnan(row["p_value"])


def test_complex_responses_refused(service):
    # Point 9: the float cast would drop the imaginary parts.
    a = np.arange(1, 6)
    with pytest.raises((TypeError, ValueError), match="finite numbers|complex"):
        service.calculate_correlation_matrix(pd.DataFrame({"x": a + 1j * a, "y": a - 1j * a}))
    for call in (service.analyze_distribution, service.calculate_confidence_interval):
        with pytest.raises((TypeError, ValueError), match="finite numbers|complex"):
            call(a + 1j * a)
    with pytest.raises((TypeError, ValueError), match="finite numbers|complex"):
        service.perform_linear_regression(a + 1j * a, a)


@pytest.mark.parametrize("bad", [
    [1.0, True, 3.0], [1.0, None, 3.0], np.array([1, 2, 3], dtype="timedelta64[s]"),
    np.ma.array([1.0, 2.0, 3.0], mask=[0, 1, 0]), ["1", "2", "3"], [1.0, np.inf, 2.0]])
def test_distribution_refuses_hidden_values(service, bad):
    with pytest.raises((TypeError, ValueError)):
        service.analyze_distribution(bad, ["kstest"])


def test_distribution_drops_nan_and_takes_int32(service):
    out = service.analyze_distribution(np.array([1, 2, 3, 4], dtype=np.int32), ["kstest"])
    assert out["basic_statistics"]["mean"] == 2.5
    out = service.analyze_distribution([1.0, np.nan, 3.0], ["kstest"])
    assert out["basic_statistics"]["n_samples"] == 2


# --- second-reader round 3 -------------------------------------------------


@pytest.mark.parametrize("method", ["moving_average", "linear"])
def test_numeric_text_timestamps_sorted_as_numbers(service, method):
    # Point 3: "10" follows "9"; y = t gives slope 1 (main gave 1 too).
    df = pd.DataFrame({"t": ["8", "9", "10", "11", "12", "13"], "y": [8, 9, 10, 11, 12, 13]})
    out = service.perform_trend_analysis(df, "t", "y", method)
    assert out["slope"] == pytest.approx(1.0)


def test_numeric_timestamps_int32_and_timedelta(service):
    df = pd.DataFrame({"t": np.array([3, 1, 2, 0], dtype=np.int32), "y": [3.0, 1.0, 2.0, 0.0]})
    assert service.perform_trend_analysis(df, "t", "y")["slope"] == pytest.approx(1.0)
    df = pd.DataFrame({"t": pd.to_timedelta([0, 1, 2, 3], unit="s"), "y": [0.0, 1.0, 2.0, 3.0]})
    # Timedelta is converted to seconds (#9060 r4): 1 per second.
    assert service.perform_trend_analysis(df, "t", "y")["slope"] == pytest.approx(1.0)


@pytest.mark.parametrize("bad", [["0", "bad", "2", "3"], [True, False, True, False]])
def test_malformed_or_boolean_timestamps_refused(service, bad):
    df = pd.DataFrame({"t": bad, "y": [0.0, 1.0, 2.0, 3.0]})
    with pytest.raises(ValueError):
        service.perform_trend_analysis(df, "t", "y")


def test_regression_refuses_masked_observation(service):
    # Point 6: the masked 100 must not enter the fit (slope 20 before).
    y = np.ma.array([1., 2., 3., 4., 100.], mask=[0, 0, 0, 0, 1])
    with pytest.raises((TypeError, ValueError)):
        service.perform_linear_regression(np.arange(5), y)


@pytest.mark.parametrize("bad", [
    np.array([True, False, True, False]),
    [1.0, 2.0, True, 4.0],
    np.array([0, 1, 2, 3], dtype="timedelta64[s]"),
    [1.0, None, 3.0, 4.0],
    ["1", "2", "3", "4"],
])
def test_regression_refuses_hidden_values(service, bad):
    with pytest.raises((TypeError, ValueError)):
        service.perform_linear_regression(bad, [1.0, 2.0, 3.0, 4.0])


def test_regression_drops_nan_pairs_and_takes_int32(service):
    x = np.array([0, 1, 2, 3, 4], dtype=np.int32)
    out = service.perform_linear_regression(x, [0.0, 1.0, np.nan, 3.0, 4.0])
    assert out.slope == pytest.approx(1.0)
    out = service.perform_linear_regression([0.0, 1.0, float("nan"), 3.0], [0, 1, 99, 3])
    assert out.slope == pytest.approx(1.0)


# --- second-reader round 4 -------------------------------------------------


@pytest.mark.parametrize("unit, per_second", [("s", 1.0), ("ms", 1e3), ("us", 1e6), ("ns", 1e9)])
@pytest.mark.parametrize("method", ["linear", "moving_average"])
@pytest.mark.parametrize("kind", ["timedelta", "datetime", "datetime_tz"])
def test_trend_slope_is_per_second_9060_r4(service, unit, per_second, method, kind):
    # Point 4: y rises 1 per tick of `unit`, so 1 / (tick in s) per second.
    ticks = np.arange(6).astype(f"timedelta64[{unit}]")
    t = pd.Series(ticks)
    if kind != "timedelta":
        t = pd.Series(np.datetime64("2026-12-27", unit) + ticks)
        if kind == "datetime_tz":
            t = t.dt.tz_localize("UTC")
    df = pd.DataFrame({"t": t, "y": np.arange(6)})
    out = service.perform_trend_analysis(df, "t", "y", method)
    assert out["time_unit"] == "s"
    assert out["slope"] == pytest.approx(per_second, rel=1e-9)


def test_numeric_trend_has_no_time_unit(service):
    df = pd.DataFrame({"t": np.arange(4, dtype=np.int32), "y": [0.0, 2.0, 4.0, 6.0]})
    out = service.perform_trend_analysis(df, "t", "y")
    assert out["time_unit"] is None and out["slope"] == pytest.approx(2.0)


def test_correlation_drops_missing_pairs_9060_r4(service):
    # Point 5: three complete pairs, r = 1, exact p = 2/3! = 1/3.
    df = pd.DataFrame({"x": [0, 1, 2, 3], "y": [1, np.nan, 3, 4]})
    out = service.calculate_correlation_matrix(df, method="spearman")
    assert out["n_matrix"] == [[4, 3], [3, 3]]
    assert out["correlation_matrix"][0][1] == pytest.approx(1.0)
    assert out["p_value_matrix"][0][1] == pytest.approx(1 / 3)
    assert out["significance_matrix"][0][1] is False


def test_all_nan_column_has_no_defined_cell_9060_r4(service):
    df = pd.DataFrame({"x": np.arange(4, dtype=np.int32), "y": [np.nan] * 4})
    out = service.calculate_correlation_matrix(df)
    assert out["correlation_matrix"] == [[1.0, None], [None, None]]
    assert out["significance_matrix"] == [[True, False], [False, False]]
    assert out["reason_matrix"][1][1] == "insufficient_observations"


@pytest.mark.parametrize("bad", [np.inf, -np.inf, 1 + 2j])
def test_correlation_refuses_nonfinite_9060_r4(service, bad):
    df = pd.DataFrame({"x": [0.0, 1, 2, 3], "y": [1.0, 2, 3, bad]})
    with pytest.raises(ValueError):
        service.calculate_correlation_matrix(df)


@pytest.mark.parametrize("method", ["moving_average", "linear"])
def test_trend_rejects_empty_present_timestamp(service, method):
    times = pd.Series(["0", "1", "2", "", "3", "4", "5", "6", "7"], dtype="string")
    frame = pd.DataFrame({"t": times, "y": [0, 1, 2, 0, 3, 4, 5, 6, 7]})
    with pytest.raises(ValueError, match="Timestamps"):
        service.perform_trend_analysis(frame, "t", "y", method)
    frame.loc[3, "t"] = pd.NA
    assert service.perform_trend_analysis(frame, "t", "y", method)["slope"] == pytest.approx(1)


def test_trend_checks_cells_before_rolling(service):
    for column in ("y", "t"):
        for bad in (True, np.bool_(False), np.ma.masked, 1 + 2j, np.inf,
                    np.timedelta64(1, "s"), np.datetime64("2026-12-27"), "bad"):
            frame = pd.DataFrame({"t": range(9), "y": range(9)}, dtype=object)
            frame.loc[3, column] = bad
            with pytest.raises((ValueError, TypeError)):
                service.perform_trend_analysis(frame, "t", "y", "moving_average")


@pytest.mark.parametrize("column, other", [("t", "y"), ("y", "t")])
def test_trend_rejects_malformed_cell_even_without_partner(service, column, other):
    frame = pd.DataFrame({"t": range(9), "y": range(9)}, dtype=object)
    frame.loc[3, column] = ""
    frame.loc[3, other] = None
    with pytest.raises(ValueError):
        service.perform_trend_analysis(frame, "t", "y", "moving_average")
