"""Cumulative rainflow histogram rows are labelled with the per-run bin starts (#4349).

The per-run histogram is ``np.histogram(half_cycles, bins=n, range=(a, b))``, so
``rain_flow.bins`` is a bin count. The cumulative table labelled its rows with
``range(a, b, n)``, treating the same key as a step: rows were mislabelled when
the counts matched in length, and the table raised when they did not.
"""

import numpy as np
import pytest

from digitalmodel.solvers.orcaflex import opp_time_series as ots
from digitalmodel.solvers.orcaflex import orcaflex_analysis_components as oac

SECONDS_PER_YEAR = 365.25 * 24 * 3600


def _make(cls, monkeypatch, bins, rain_flow_range, counts):
    obj = cls.__new__(cls)
    obj.cfg = {
        "default": {"rain_flow": {"bins": bins, "range": rain_flow_range}},
        "Analysis": {"input_files": {"no_ext": ["run1"]}},
        # One run: probability 100 % and a one-year duration, so cycles per year equal counts.
        "Files": [{"probability": 100, "simulation_duration": SECONDS_PER_YEAR}],
    }
    obj.HistogramAllFiles = [[np.asarray(counts)]]
    obj.histogram_labels = ["stress"]
    obj.simulation_Labels = [{"Label": "run1"}]
    monkeypatch.setattr(cls, "qa_histograms", lambda self: setattr(self, "sum_df", None))
    return obj


@pytest.mark.parametrize("cls", [oac.OrcaFlexAnalysis, ots.OPPTimeSeries])
def test_rows_carry_bin_starts_of_a_count_based_histogram(cls, monkeypatch):
    # 10 bins over [0, 95]: width 9.5. range(0, 95, 10) also has 10 entries,
    # labelled 0, 10, ..., 90, so the old rows were silently mislabelled.
    counts = [1, 2, 0, 0, 0, 0, 0, 0, 0, 1]
    obj = _make(cls, monkeypatch, 10, [0, 95], counts)

    obj.generate_cummulative_histograms()

    cumulative = obj.all_histogram_file_dfs[obj.file_label_array.index("cummulative_histograms")]
    assert cumulative["bins"].tolist() == pytest.approx([i * 9.5 for i in range(10)])
    assert cumulative["stress"].tolist() == pytest.approx(counts)


@pytest.mark.parametrize("cls", [oac.OrcaFlexAnalysis, ots.OPPTimeSeries])
def test_base_config_bin_values_build_a_table(cls, monkeypatch):
    # Base-config rain_flow values: bins 10, range [0, 10]. range(0, 10, 10) has one entry for
    # ten counts, which raised a pandas length error.
    counts = [3, 0, 0, 0, 0, 0, 0, 0, 0, 4]
    obj = _make(cls, monkeypatch, 10, [0, 10], counts)

    obj.generate_cummulative_histograms()

    cumulative = obj.all_histogram_file_dfs[obj.file_label_array.index("cummulative_histograms")]
    assert cumulative["bins"].tolist() == pytest.approx([float(i) for i in range(10)])
    assert cumulative["stress"].tolist() == pytest.approx(counts)


@pytest.mark.parametrize("cls", [oac.OrcaFlexAnalysis, ots.OPPTimeSeries])
def test_contradictory_settings_blocks_are_refused(cls, monkeypatch):
    # default.Analysis.rain_flow gives 10 bins over [0, 20] while default.rain_flow says
    # 10 bins over [0, 30]. Following either one would hide the other, so neither is used.
    obj = _make(cls, monkeypatch, 10, [0, 30], [5, 4, 3, 2, 1, 0, 0, 0, 0, 1])
    obj.cfg["default"]["Analysis"] = {"rain_flow": {"bins": 10, "range": [0, 20]}}

    with pytest.raises(ValueError, match="rain_flow settings differ"):
        obj.generate_cummulative_histograms()


@pytest.mark.parametrize("cls", [oac.OrcaFlexAnalysis, ots.OPPTimeSeries])
def test_rows_follow_the_producer_settings_when_only_they_are_declared(cls, monkeypatch):
    # post_process_histograms counts with default.Analysis.rain_flow: rows carry its starts.
    counts = [5, 4, 3, 2, 1, 0, 0, 0, 0, 1]
    obj = _make(cls, monkeypatch, 10, [0, 30], counts)
    obj.cfg["default"] = {"Analysis": {"rain_flow": {"bins": 10, "range": [0, 20]}}}

    obj.generate_cummulative_histograms()

    cumulative = obj.all_histogram_file_dfs[obj.file_label_array.index("cummulative_histograms")]
    assert cumulative["bins"].tolist() == pytest.approx([2.0 * i for i in range(10)])
    assert cumulative["stress"].tolist() == pytest.approx(counts)


@pytest.mark.parametrize("duration,probability", [(-3600, 50), (0, 50), (np.nan, 50),
                                                   (3600, -1), (3600, 101), (3600, np.nan)])
def test_annual_exposure(monkeypatch, duration, probability):
    obj = _make(ots.OPPTimeSeries, monkeypatch, 2, [0, 2], [1, 3])
    exposure = obj.cfg["Files"][0]
    exposure.update(simulation_duration=3600, probability=50)
    obj.generate_cummulative_histograms()
    assert obj.all_histogram_file_dfs[1]["stress"].sum() == 17532  # 4 * 0.5 * 8766
    exposure.update(simulation_duration=duration, probability=probability)
    with pytest.raises(ValueError):
        obj.generate_cummulative_histograms()
