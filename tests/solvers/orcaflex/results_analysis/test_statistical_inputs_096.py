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
