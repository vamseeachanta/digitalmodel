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
    (19, "jarque_bera", "jarque_bera", .01351),
])
def test_fitted_normal_null(service, last, test, key, expected):
    # Reference: 100,000 standard normal samples of size 10, refitting
    # mean and sample SD for each KS test, NumPy default_rng(42).
    out = service.analyze_distribution(np.array([*range(1, 10), last]), [test])
    row = out["normality_tests"][key]
    assert row["p_value"] == pytest.approx(expected, abs=.002)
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
