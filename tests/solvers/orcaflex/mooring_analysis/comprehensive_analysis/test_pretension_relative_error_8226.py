"""Pretension convergence on the shared relative_error operator (#8226).

A line has converged when |tension_diff_percent| / 100 <= tolerance, the
relative error |T / T_target - 1| as a fraction, compared with ``<=``.
"""

from types import SimpleNamespace

import numpy as np
import pandas as pd
import pytest

from digitalmodel.solvers.orcaflex.mooring_analysis.comprehensive_analysis.exceptions import (
    DataParsingError,
)
from digitalmodel.solvers.orcaflex.mooring_analysis.comprehensive_analysis.pretension import (
    PretensionAnalyzer,
)


def table(diffs):
    return SimpleNamespace(raw_dataframe=pd.DataFrame({
        "ObjectName": [f"L{i + 1}" for i in range(len(diffs))],
        "tension_diff_percent": diffs,
        "current_tension": [1000.0] * len(diffs),
    }))


def test_verdict_records_operator_comparator_and_fraction_limit():
    record = PretensionAnalyzer().criterion.to_record()
    assert record["operator"] == "relative_error"
    assert record["comparator"] == "<="
    assert record["limit"] == {"value": "0.05", "unit": "1"}  # default 5 % unchanged


@pytest.mark.parametrize("diff", [29.0, 28.999999999999996, 29.000000000000004])
def test_value_on_tolerance_converges_with_either_sign(diff):
    # 0.29 * 100 is 28.999999999999996 in float, so 29 % used to fail;
    # (129 - 100) / 100 * 100, as mooring.py builds it, is also 28.999999999999996.
    analyzer = PretensionAnalyzer(tolerance=0.29)
    metrics = analyzer.calculate_metrics(table([diff, -diff, 29.1, -29.1]))
    assert metrics.converged_lines == ["L1", "L2"]
    assert metrics.problem_lines == ["L3", "L4"]
    assert analyzer.line_converged(diff) is analyzer.line_converged(-diff) is True


def test_first_last_and_numpy_integer_entries():
    analyzer = PretensionAnalyzer(tolerance=0.05)
    diffs = np.array([5, 0, -6], dtype=np.int32)
    metrics = analyzer.calculate_metrics(table(diffs))
    assert metrics.converged_lines == ["L1", "L2"]
    assert metrics.problem_lines == ["L3"]
    assert analyzer.line_converged(np.int32(-5)) is True


@pytest.mark.parametrize("bad, error", [
    (float("nan"), ValueError), (float("inf"), ValueError), (None, TypeError),
    (True, TypeError), (np.bool_(False), TypeError), ("5", TypeError),
    (1 + 0j, TypeError), (np.timedelta64(1, "s"), TypeError),
])
def test_line_converged_refuses_non_finite_or_non_real(bad, error):
    with pytest.raises(error, match="tension_diff_percent"):
        PretensionAnalyzer().line_converged(bad)


@pytest.mark.parametrize("column", [
    [1.0, float("nan")], [float("-inf"), 1.0], [1.0, True], [1.0, "2"], [None, 1.0],
    [1 + 0j, 2.0], pd.array([1.0, None], dtype="Float64"),
    pd.to_timedelta([1, 2], unit="s"), [True, False],
])
def test_metrics_refuse_non_finite_difference(column):
    with pytest.raises((ValueError, TypeError), match="tension_diff_percent"):
        PretensionAnalyzer().calculate_metrics(table(column))


def test_metrics_refuse_missing_column():
    data = SimpleNamespace(raw_dataframe=pd.DataFrame({
        "ObjectName": ["L1"], "current_tension": [1000.0]}))
    with pytest.raises(ValueError, match="tension_diff_percent"):
        PretensionAnalyzer().calculate_metrics(data)


def test_parse_refuses_nan_difference(tmp_path, sample_pretension_dataframe):
    frame = sample_pretension_dataframe.copy()
    frame.loc[0, "tension_diff_percent"] = np.nan
    path = tmp_path / "pretension.csv"
    frame.to_csv(path, index=False)
    with pytest.raises(DataParsingError, match="tension_diff_percent must be finite"):
        PretensionAnalyzer().parse_pretension_csv(path)


def test_parse_keeps_edge_verdict(tmp_path, sample_pretension_dataframe):
    frame = sample_pretension_dataframe.copy()
    frame["target_tension"] = 100.0
    frame["current_tension"] = [129.0, 71.0, 129.1, 70.9][: len(frame)]
    frame["tension_diff_percent"] = 0.0  # stale exporter values
    path = tmp_path / "pretension.csv"
    frame.to_csv(path, index=False)
    data = PretensionAnalyzer(tolerance=0.29).parse_pretension_csv(path)
    assert [line.converged for line in data.lines] == [True, True, False, False][: len(frame)]
