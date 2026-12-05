"""rain_flow "bins" has one meaning: the number of bins over "range" (#4349).

The per-run rainflow histogram (np.histogram with bins=count over range) and
the detailed-histogram writer (linspace with count + 1 edges) read "bins" as a
count. generate_cummulative_histograms read it as a step, so its row labels
came from range(start, end, bins). The two agree only when
(end - start) / bins == bins.

Synthetic data only. Hand values:
- bins 10 over [0, 10]: ten 1-wide bins, starts 0, 1, ..., 9. As a step,
  range(0, 10, 10) gives one row, so ten per-run counts no longer fit.
- bins 10 over [0, 95]: ten 9.5-wide bins, starts 0, 9.5, ..., 85.5. As a
  step, range(0, 95, 10) also gives ten rows but labels them 0, 10, ..., 90.
- One run of 3600 s at probability 100 %: yearly count = count x 8766.
"""

from __future__ import annotations

import numpy as np
import pandas as pd
import pytest

from digitalmodel.solvers.orcaflex.opp_time_series import OPPTimeSeries
from digitalmodel.solvers.orcaflex.orcaflex_analysis_components import OrcaFlexAnalysis
from digitalmodel.solvers.orcaflex.rainflow_bins import rainflow_bin_edges

YEAR_PER_HOUR = 365.25 * 24  # one 3600 s run scaled to a 365.25-day year


def _cumulative(cls, rain_flow, counts):
    stub = cls.__new__(cls)
    stub.cfg = {
        "default": {"rain_flow": rain_flow},
        "Analysis": {"input_files": {"no_ext": ["run1"]}},
        "Files": [{"probability": 100, "simulation_duration": 3600}],
    }
    stub.HistogramAllFiles = [[np.asarray(counts, dtype=float)]]
    stub.histogram_labels = ["stress"]
    stub.simulation_Labels = [{"Label": "run1"}]
    stub.qa_histograms = lambda: setattr(stub, "sum_df", pd.DataFrame())
    stub.generate_cummulative_histograms()
    return stub.all_histogram_file_dfs[stub.file_label_array.index("cummulative_histograms")]


@pytest.mark.parametrize("cls", [OPPTimeSeries, OrcaFlexAnalysis])
def test_count_reading_over_unit_bins(cls):
    counts = [1, 2, 3, 4, 5, 6, 7, 8, 9, 10]
    table = _cumulative(cls, {"bins": 10, "range": [0, 10]}, counts)
    assert table["bins"].tolist() == [0, 1, 2, 3, 4, 5, 6, 7, 8, 9]
    assert table["stress"].tolist() == pytest.approx(
        [c * YEAR_PER_HOUR for c in counts], rel=1e-12)


@pytest.mark.parametrize("cls", [OPPTimeSeries, OrcaFlexAnalysis])
def test_bin_starts_match_the_per_run_histogram_edges(cls):
    table = _cumulative(cls, {"bins": 10, "range": [0, 95]}, [1] * 10)
    assert table["bins"].tolist() == pytest.approx(
        [0, 9.5, 19, 28.5, 38, 47.5, 57, 66.5, 76, 85.5], abs=1e-12)


@pytest.mark.parametrize("cls", [OPPTimeSeries, OrcaFlexAnalysis])
def test_coinciding_readings_are_unchanged(cls):
    # (1e6 - 0) / 1000 == 1000: the one case both readings already agreed on,
    # e.g. a wave workbook combined with the SHEAR7 range [0, 1e6] step 1000.
    table = _cumulative(cls, {"bins": 1000, "range": [0, 1000000]}, [0] * 1000)
    assert table["bins"].tolist() == list(range(0, 1000000, 1000))


def test_edges_match_numpy_histogram_count_and_range():
    edges = rainflow_bin_edges({"bins": 10, "range": [0, 95]})
    _, numpy_edges = np.histogram([1.0], bins=10, range=(0, 95))
    np.testing.assert_array_equal(edges, numpy_edges)


@pytest.mark.parametrize("rain_flow", [
    {"bins": 0, "range": [0, 10]},
    {"bins": -2, "range": [0, 10]},
    {"bins": 2.5, "range": [0, 10]},
    {"bins": True, "range": [0, 10]},
    {"bins": 10, "range": [10, 10]},
    {"bins": 10, "range": [10, 0]},
    {"bins": 10, "range": [0, float("inf")]},
    {"bins": 10, "range": [0]},
])
def test_invalid_rain_flow_settings_are_rejected(rain_flow):
    with pytest.raises(ValueError, match="rain_flow"):
        rainflow_bin_edges(rain_flow)
