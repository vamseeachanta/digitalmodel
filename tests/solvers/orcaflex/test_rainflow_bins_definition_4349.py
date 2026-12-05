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
from digitalmodel.solvers.orcaflex.rainflow_bins import (
    RainflowError,
    rainflow_bin_edges,
    rainflow_histogram,
    rainflow_settings,
)

YEAR_PER_HOUR = 365.25 * 24  # one 3600 s run scaled to a 365.25-day year


def _cumulative(cls, rain_flow, counts, default=None):
    stub = cls.__new__(cls)
    stub.cfg = {
        "default": default if default is not None else {"rain_flow": rain_flow},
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


# --- ENG-01 watch (#4349): one settings block, no silently dropped half cycles ---

UNIT_BINS = {"bins": 10, "range": [0, 10]}


@pytest.mark.parametrize("cls", [OPPTimeSeries, OrcaFlexAnalysis])
def test_cumulative_reads_the_per_run_block(cls):
    # Per-run counts come from default.Analysis.rain_flow; the cumulative sheet
    # used to require default.rain_flow and raised KeyError without it.
    table = _cumulative(cls, None, [1] * 10,
                        default={"Analysis": {"rain_flow": UNIT_BINS}})
    assert table["bins"].tolist() == [0, 1, 2, 3, 4, 5, 6, 7, 8, 9]


@pytest.mark.parametrize("cls", [OPPTimeSeries, OrcaFlexAnalysis])
def test_differing_rain_flow_blocks_are_rejected(cls):
    # Counts binned over [0, 10] used to be labelled with the [0, 95] block.
    default = {"Analysis": {"rain_flow": UNIT_BINS},
               "rain_flow": {"bins": 10, "range": [0, 95]}}
    with pytest.raises(ValueError, match="rain_flow settings differ"):
        _cumulative(cls, None, [1] * 10, default=default)


def test_settings_block_resolution():
    assert rainflow_settings({"default": {"rain_flow": UNIT_BINS}}) == UNIT_BINS
    assert rainflow_settings({"default": {"Analysis": {"rain_flow": UNIT_BINS}}}) == UNIT_BINS
    assert rainflow_settings(
        {"default": {"Analysis": {"rain_flow": UNIT_BINS}, "rain_flow": dict(UNIT_BINS)}}
    ) == UNIT_BINS
    with pytest.raises(ValueError, match="rain_flow settings are missing"):
        rainflow_settings({"default": {"Analysis": {}}})


def test_numpy_range_drops_half_cycles_above_the_range():
    # The behaviour the per-run histogram relied on: 10.5 is not counted at all.
    counts, _ = np.histogram([10.5], bins=10, range=(0, 10))
    assert counts.sum() == 0


def test_in_range_half_cycles_match_numpy():
    half_cycles = [0.0, 0.5, 4.2, 9.5, 10.0]  # 10.0 falls in the last, closed bin
    expected, _ = np.histogram(half_cycles, bins=10, range=(0, 10))
    np.testing.assert_array_equal(rainflow_histogram(half_cycles, UNIT_BINS), expected)
    assert rainflow_histogram(half_cycles, UNIT_BINS).tolist() == [2, 0, 0, 0, 1, 0, 0, 0, 0, 2]


@pytest.mark.parametrize("half_cycles", [[10.5], [-0.1], [1.0, float("nan")], [float("inf")]])
def test_half_cycles_outside_the_range_are_rejected(half_cycles):
    with pytest.raises(ValueError, match="rain_flow half cycle"):
        rainflow_histogram(half_cycles, UNIT_BINS)


# --- #4436 fix round: the out-of-range raise reaches the postProcess caller ---

import sys
import types


class _Cfg(dict):
    __getattr__ = dict.__getitem__


class _Line:
    def __init__(self, half_cycles):
        self.half_cycles = half_cycles

    def RainflowHalfCycles(self, variable, period, objectExtra=None):
        if isinstance(self.half_cycles, Exception):
            raise self.half_cycles
        return self.half_cycles


def _post_process(monkeypatch, half_cycles):
    fake = types.SimpleNamespace(
        oeLine=lambda **kwargs: kwargs,
        SpecifiedPeriod=lambda *args: args,
    )
    monkeypatch.setitem(sys.modules, "OrcFxAPI", fake)
    stub = OrcaFlexAnalysis.__new__(OrcaFlexAnalysis)
    stub.cfg = _Cfg(
        default={"Analysis": {"time_series": {"flag": True}, "rain_flow": UNIT_BINS}},
        time_series=[{"Label": "zz", "SimulationPeriod": [0.0, 10.0], "Variable": "ZZ Stress",
                      "ArcLength": [25], "RadialPos": "Outer", "Theta": 0}],
        Summary=[],
    )
    stub.simulation_filenames = ["run1.dat"]
    stub.simulation_Labels = [{"Label": "run1"}]
    stub.simulation_ObjectNames = ["line"]
    stub.get_model_from_filename = lambda file_name: {"line": _Line(half_cycles)}
    stub.postProcessRange = lambda model, cfg, name: None
    stub.postProcess()
    return stub


def test_out_of_range_half_cycle_reaches_the_post_process_caller(monkeypatch):
    # ENG-01 P2 at 8497cbd6: a bare except around post_process_histograms
    # swallowed this raise, dropped every half cycle of the file and left an
    # empty histogram (5.0 was kept before the PR; now the run stops).
    with pytest.raises(ValueError, match="1 rain_flow half cycle"):
        _post_process(monkeypatch, [5.0, 10.5])


def test_in_range_half_cycles_reach_the_file_histogram(monkeypatch):
    stub = _post_process(monkeypatch, [5.0, 9.5])
    (file_histograms,) = stub.HistogramAllFiles
    assert [list(h) for h in file_histograms] == [[0, 0, 0, 0, 0, 1, 0, 0, 0, 1]]


def test_other_post_processing_errors_keep_their_existing_handling(monkeypatch):
    # Unchanged behaviour outside the rainflow checks: an OrcaFlex read error
    # still leaves that file with an empty histogram per time series.
    stub = _post_process(monkeypatch, RuntimeError("variable not available"))
    assert stub.HistogramAllFiles == [[[]]]


# --- #4436 P3s (#4349 comment 7434687386): block comparison and bins dtype ---

@pytest.mark.parametrize("nested, top", [
    # Same bins written as a tuple and as a list.
    ({"bins": 10, "range": (0, 10)}, {"bins": 10, "range": [0, 10]}),
    # Same bins written as int and float values.
    ({"bins": 10, "range": [0, 10]}, {"bins": 10, "range": [0.0, 10.0]}),
    # BinLabels on one block only.
    ({"bins": 10, "range": [0, 10], "BinLabels": ["a", "b"]}, {"bins": 10, "range": [0, 10]}),
], ids=["tuple-vs-list", "int-vs-float", "labels-on-one-block"])
def test_equivalent_blocks_are_accepted(nested, top):
    settings = rainflow_settings({"default": {"Analysis": {"rain_flow": nested}, "rain_flow": top}})
    np.testing.assert_array_equal(rainflow_bin_edges(settings), np.linspace(0, 10, 11))


def test_labels_from_either_block_are_kept():
    settings = rainflow_settings({"default": {
        "Analysis": {"rain_flow": {"bins": 10, "range": [0, 10]}},
        "rain_flow": {"bins": 10, "range": [0, 10], "BinLabels": ["a", "b"]}}})
    assert settings["BinLabels"] == ["a", "b"]


@pytest.mark.parametrize("nested, top", [
    ({"bins": 10, "range": [0, 10]}, {"bins": 20, "range": [0, 10]}),
    ({"bins": 10, "range": [0, 10]}, {"bins": 10, "range": [0, 95]}),
    ({"bins": 10, "range": [0, 10], "BinLabels": ["a"]},
     {"bins": 10, "range": [0, 10], "BinLabels": ["b"]}),
], ids=["count", "range", "labels"])
def test_real_differences_still_raise(nested, top):
    with pytest.raises(RainflowError, match="rain_flow settings differ"):
        rainflow_settings({"default": {"Analysis": {"rain_flow": nested}, "rain_flow": top}})


@pytest.mark.parametrize("cls", [OPPTimeSeries, OrcaFlexAnalysis])
def test_integral_bin_starts_keep_the_integer_dtype(cls):
    # Before #4436 the cumulative "bins" column came from range(), so it held
    # integers. Integral starts keep that dtype; e.g. the SHEAR7 combined case.
    table = _cumulative(cls, {"bins": 1000, "range": [0, 1000000]}, [0] * 1000)
    assert table["bins"].dtype.kind == "i"
    assert table["bins"].iloc[:3].tolist() == [0, 1000, 2000]


@pytest.mark.parametrize("cls", [OPPTimeSeries, OrcaFlexAnalysis])
def test_fractional_bin_starts_are_floats(cls):
    # 9.5-wide bins cannot be integers; their starts stay float64.
    table = _cumulative(cls, {"bins": 10, "range": [0, 95]}, [1] * 10)
    assert table["bins"].dtype.kind == "f"
    assert table["bins"].iloc[1] == 9.5
