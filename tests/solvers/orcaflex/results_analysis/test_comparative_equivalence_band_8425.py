"""The 5 % equivalence band of the benchmark comparison uses the shared
relative-error operator and records it (#8425). Expected values are hand
calculations: percent = (current - reference) / |reference| x 100."""

from datetime import datetime, timedelta
from decimal import Decimal
from fractions import Fraction

import numpy as np
import pandas as pd
import pytest

from digitalmodel.solvers.orcaflex.results_analysis import comparative_analysis as ca


@pytest.fixture
def service():
    return ca.ComparativeAnalysisService()


def test_band_is_a_recorded_shared_criterion():
    record = ca.EQUIVALENCE_CRITERION.to_record()
    assert record["operator"] == "absolute_residual"
    assert record["comparator"] == "<"
    assert record["response_unit"] == "%"
    assert record["limit"] == {"value": "5", "unit": "%"}
    assert "not from a standard" in record["source"]


@pytest.mark.parametrize("percent, position", [
    (0.0, "inside"), (4.9, "inside"), (-4.9, "inside"),
    (5.0, "edge"), (-5.0, "edge"),
    # (1.05 - 1) / 1 x 100 = 5.000000000000004 in binary floats: on the edge
    ((1.05 - 1.0) / 1.0 * 100, "edge"), ((0.95 - 1.0) / 1.0 * 100, "edge"),
    (5.1, "outside"), (-5.1, "outside"), (np.float32(7.0), "outside"),
    (np.int32(5), "edge"), (np.int64(3), "inside"), (Fraction(1, 3), "inside"),
    (Decimal("5.0"), "edge"),
])
def test_band_position(percent, position):
    assert ca.equivalence_band(percent) == position


@pytest.mark.parametrize("bad", [
    float("nan"), float("inf"), -float("inf"), np.float64("nan"), True,
    np.bool_(False), None, "5", "five", 5 + 0j, np.complex128(1), Decimal("NaN"),
    datetime(2026, 1, 1), timedelta(seconds=5), np.ma.masked, np.array([1.0, 2.0]),
])
def test_band_refuses_non_finite_and_non_real(bad):
    with pytest.raises((TypeError, ValueError)):
        ca.equivalence_band(bad)


def test_edge_from_decimal_inputs_is_not_a_difference(service):
    """5.000000000000004 % sat above the strict literal and read as 'higher'."""
    percent = (1.05 - 1.0) / 1.0 * 100
    assert service._assess_performance(percent, 0.1) == "similar"
    bench = {"m": {"percent_difference": percent,
                   "statistical_test": {"is_significant": True},
                   "preference": "higher"}}
    out = service._generate_overall_benchmark_assessment(bench)
    assert out["inconclusive_metrics"] == 1 and out["better_metrics"] == 0


def test_exact_edge_keeps_the_strict_band(service):
    assert service._assess_performance(5.0, 0.1) == "similar"
    assert service._assess_performance(4.9, 0.1) == "equivalent"
    assert "Minor difference" not in service._interpret_benchmark_result(5.0, 0.3, True)
    assert "Minor difference" in service._interpret_benchmark_result(4.9, 0.3, True)
    assert service._assess_performance(5.1, 0.3) == "higher"
    assert service._assess_performance(-5.1, 0.3) == "lower"


def test_non_finite_mean_gives_no_percentage(service):
    assert ca.percent_difference(float("inf"), 20.0) is None
    assert ca.percent_difference(float("nan"), 20.0) is None
    assert ca.percent_difference(5.0, float("nan")) is None
    current = pd.DataFrame({"m": [np.inf, 10.0, 11.0, 10.0]})
    benchmark = pd.DataFrame({"m": [9.0, 10.0, 11.0, 10.0]})
    with np.errstate(invalid="ignore"):
        out = service.benchmark_performance(current, benchmark, ["m"])
    result = out["benchmark_results"]["m"]
    assert result["percent_difference"] is None
    assert result["performance_category"] == "not_evaluated"
