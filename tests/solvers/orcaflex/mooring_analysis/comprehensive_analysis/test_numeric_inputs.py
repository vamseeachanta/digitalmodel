"""Public analyzer inputs and the resulting convergence and utilization decisions."""

import numpy as np
import pytest

from digitalmodel.solvers.orcaflex.mooring_analysis.comprehensive_analysis import (
    FenderForcesAnalyzer, PretensionAnalyzer,
)


@pytest.mark.parametrize(("analyzer", "name", "value", "error"), [
    (PretensionAnalyzer, "tolerance", True, TypeError),
    (PretensionAnalyzer, "tolerance", 0, ValueError),
    (PretensionAnalyzer, "warning_threshold", -0.1, ValueError),
    (PretensionAnalyzer, "warning_threshold", np.nan, ValueError),
    (FenderForcesAnalyzer, "warning_utilization", "0.8", TypeError),
    (FenderForcesAnalyzer, "critical_utilization", np.inf, ValueError),
])
def test_constructor_rejects_invalid_threshold(analyzer, name, value, error):
    with pytest.raises(error, match=name):
        analyzer(**{name: value})


@pytest.mark.parametrize(("warning", "critical"), [(0.95, 0.95), (0.96, 0.95), (1.2, 0.0)])
def test_fender_warning_must_be_below_critical(warning, critical):
    # Each threshold alone is a valid non-negative utilization (#4394 P2).
    with pytest.raises(ValueError, match="warning_utilization .* below critical_utilization"):
        FenderForcesAnalyzer(warning_utilization=warning, critical_utilization=critical)


def test_fender_ordered_thresholds_are_kept():
    analyzer = FenderForcesAnalyzer(warning_utilization=0.0, critical_utilization=1e-9)
    assert (analyzer.warning_utilization, analyzer.critical_utilization) == (0.0, 1e-9)


def test_pretension_keeps_convergence_decision(tmp_path, sample_pretension_dataframe):
    path = tmp_path / "pretension.csv"
    sample_pretension_dataframe.to_csv(path, index=False)
    analyzer = PretensionAnalyzer(tolerance=np.array(0.91))
    metrics = analyzer.calculate_metrics(analyzer.parse_pretension_csv(path))
    assert metrics.converged_lines == ["Line02"]
    assert metrics.convergence_percentage == 25


@pytest.fixture
def fender_data(tmp_path, sample_fender_dataframe):
    path = tmp_path / "fenders.csv"
    sample_fender_dataframe.to_csv(path, index=False)
    return FenderForcesAnalyzer().parse_fender_csv(path)


@pytest.mark.parametrize(("value", "error"), [
    (True, TypeError), (np.nan, ValueError), (np.inf, ValueError),
    (0, ValueError), (-1, ValueError), ("5000", TypeError),
])
def test_known_capacity_must_be_positive(fender_data, value, error):
    with pytest.raises(error, match=r"design_capacity.*F1"):
        FenderForcesAnalyzer().calculate_utilization(fender_data, {"F1": value})


def test_fender_converts_declared_capacity_and_preserves_missing_capacity(fender_data):
    analyzer = FenderForcesAnalyzer(warning_utilization=np.array(0.8))
    metrics = analyzer.calculate_utilization(fender_data, {"F1": np.float64(2500)})
    assert metrics.utilization_rates["F1"] == 100
    # #4952: without a capacity the utilisation is not established (NaN), not 0 %.
    assert set(metrics.utilization_rates) == {"F1", "F2", "F3", "F4"}
    assert all(np.isnan(metrics.utilization_rates[f]) for f in ("F2", "F3", "F4"))
    assert all(np.isnan(metrics.design_margin[f]) for f in ("F2", "F3", "F4"))
    assert metrics.unrated_fenders == ["F2", "F3", "F4"]
    assert metrics.overloaded_fenders == ["F1"]
