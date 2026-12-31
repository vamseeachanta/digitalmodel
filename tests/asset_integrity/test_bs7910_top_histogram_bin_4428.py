"""Every combined-histogram row contributes to BS 7910 flaw growth (#4428).

The combined fatigue sheet holds bin starts only. Before #4428 both flaw-growth
loops ran over ``range(len(histograms) - 1)`` and formed each midpoint from the
next row's start, so the top row's VIV and wave counts never grew the flaw.

The tests drive the two histogram loops on a stub that bypasses the class
constructor (it needs external solution tables). The stub replaces only the
fracture-mechanics evaluation: delta_K_I = 10 x delta_P_b, and K_r stays below
K_r_allowable. The Paris law itself runs unchanged with A_1 = 1e-8, m_1 = 3.

Hand values (bins in the consumer's kPa basis, bending_factor 1.0):
- top row [2000, 3000): midpoint 2500 kPa -> 2.5 MPa -> dK 25 ->
  da/cycle 1e-8 x 25**3 = 1.5625e-4 mm; 4 half cycles -> 2 cycles ->
  3.125e-4 mm per year.
- middle row [1000, 2000): midpoint 1500 kPa -> 1.5 MPa -> dK 15 ->
  da/cycle 1e-8 x 15**3 = 3.375e-5 mm; 6 half cycles -> 3 cycles ->
  1.0125e-4 mm per year.
"""

from __future__ import annotations

import pandas as pd
import pytest

from digitalmodel.asset_integrity.common.BS7910_critical_flaw_limits import (
    BS7910_2013,
)
from digitalmodel.asset_integrity.common.data import AttributeDict

APPROX_COLUMNS = [
    "component", "service_life", "geometry", "flaw_orientation", "flaw_location",
    "theta", "initial_flaw_depth", "initial_flaw_length", "a", "c", "K_r",
    "L_r", "K_r_allowable",
]
GROWTH_COLUMNS = [
    "component", "service_life", "geometry", "flaw_orientation", "flaw_location",
    "theta", "a", "c", "K_r", "L_r", "K_r_allowable",
]
TOP_ROW_GROWTH = 3.125e-4
MIDDLE_ROW_GROWTH = 1.0125e-4


class _Stub(BS7910_2013):
    def __init__(self, histogram_cfg):
        self.cfg = AttributeDict(
            loading={"histograms": {"from_xlsx": [histogram_cfg]}},
            paris_curve={"transfer_delta_K": 1e9, "A_1": 1e-8, "m_1": 3,
                         "A_2": 0.0, "m_2": 0.0},
            default={"settings": {
                "a_array": {"start": 1.0, "end": 2.0, "step": 1.0},
                "c_array": [10.0],
                "approximate_initial_flaw_properties_columns": APPROX_COLUMNS,
                "flaw_growth_properties_columns": GROWTH_COLUMNS,
                "service_life": {"values": [1], "solution_step": 1},
                "save_detailed_results": False,
            }},
        )
        self.flaw = AttributeDict(dimensions={}, geometry="surface", theta=90)
        self.K_r, self.L_r = 0.0, 0.0
        # 0.75 x 16/15 mm seeds the detailed growth at 0.8 mm (#3279 A78).
        self.approximate_flaw_growth_df = pd.DataFrame(
            [["component", "external", "circumferential", 10.0, 16 / 15]],
            columns=["component", "flaw_location", "flaw_orientation",
                     "initial_flaw_length", "initial_flaw_depth"])

    def get_flaw_fad_properties(self):
        self.delta_K_I = 10 * getattr(self, "delta_P_b", 0.0)
        self.K_r, self.L_r = 0.0, 0.0

    def get_K_r_allowable(self):
        self.K_r_allowable = 1.0


def _histograms(counts):
    return pd.DataFrame({"bins": [0, 1000, 2000], "component": counts})


def _approximate_final_depth(counts, histogram_cfg):
    stub = _Stub(histogram_cfg)
    stub.get_approximate_flaw_growth_solution_for_single_flaw_location(
        1.0, 1, 1.0, _histograms(counts), "external", 1, "circumferential")
    table = stub.approximate_flaw_growth_for_single_flaw_location_and_length_df
    return table.loc[table.initial_flaw_depth == 1.0, "a"].iloc[0]


def _first_year_depth(counts, histogram_cfg):
    stub = _Stub(histogram_cfg)
    table = stub.get_flaw_growth_for_single_flaw_location(
        1.0, 1, 1.0, _histograms(counts), "external", "circumferential")
    # The approximate depth seeds the solver at a = 0.8 mm.
    return table.loc[table.service_life == 1, "a"].iloc[0]


@pytest.mark.parametrize("histogram_cfg", [
    pytest.param({"bins_upper_edge": 3000}, id="declared-upper-edge"),
    pytest.param({}, id="uniform-bins-without-declared-edge"),
])
def test_top_row_grows_the_flaw_in_both_loops(histogram_cfg):
    assert _approximate_final_depth([0, 0, 4], histogram_cfg) == pytest.approx(
        1.0 + TOP_ROW_GROWTH, rel=1e-12)
    assert _first_year_depth([0, 0, 4], histogram_cfg) == pytest.approx(
        0.8 + TOP_ROW_GROWTH, rel=1e-12)


def test_lower_rows_keep_their_midpoints():
    cfg = {"bins_upper_edge": 3000}
    assert _approximate_final_depth([0, 6, 0], cfg) == pytest.approx(
        1.0 + MIDDLE_ROW_GROWTH, rel=1e-12)
    assert _approximate_final_depth([0, 6, 4], cfg) == pytest.approx(
        1.0 + MIDDLE_ROW_GROWTH + TOP_ROW_GROWTH, rel=1e-12)


def test_declared_upper_edge_sets_the_top_midpoint():
    # [2000, 2500): midpoint 2250 kPa -> dK 22.5 -> 1e-8 x 22.5**3 x 2 cycles.
    assert _approximate_final_depth([0, 0, 4], {"bins_upper_edge": 2500}) == (
        pytest.approx(1.0 + 1e-8 * 22.5**3 * 2, rel=1e-12))


@pytest.mark.parametrize("edge", [2000, 1500, float("nan"), float("inf"), "3000", True])
def test_invalid_declared_upper_edge_is_rejected(edge):
    with pytest.raises(ValueError, match="bins_upper_edge"):
        _approximate_final_depth([0, 0, 4], {"bins_upper_edge": edge})


def test_non_uniform_bins_without_declared_edge_are_rejected():
    stub = _Stub({})
    histograms = pd.DataFrame({"bins": [0, 1000, 3000], "component": [0, 0, 4]})
    with pytest.raises(ValueError, match="bins_upper_edge"):
        stub.get_approximate_flaw_growth_solution_for_single_flaw_location(
            1.0, 1, 1.0, histograms, "external", 1, "circumferential")


# --- #4431 follow-ups (#4349): bin-start validation and a single warning ---

def _approximate_with_bins(bins, histogram_cfg):
    stub = _Stub(histogram_cfg)
    histograms = pd.DataFrame({"bins": bins, "component": [0] * len(bins)})
    stub.get_approximate_flaw_growth_solution_for_single_flaw_location(
        1.0, 1, 1.0, histograms, "external", 1, "circumferential")


@pytest.mark.parametrize("bins, histogram_cfg, message", [
    # A NaN start used to give a NaN flaw size without an error.
    pytest.param([0, 1000, float("nan")], {"bins_upper_edge": 3000}, "finite", id="nan-start"),
    pytest.param([0, 1000, float("inf")], {"bins_upper_edge": 3000}, "finite", id="inf-start"),
    # Unsorted starts used to evaluate a row at the wrong midpoint.
    pytest.param([0, 2000, 1000], {"bins_upper_edge": 3000}, "strictly increasing", id="unsorted"),
    pytest.param([0, 1000, 1000], {"bins_upper_edge": 3000}, "strictly increasing", id="repeated"),
    # Empty bins used to raise IndexError from starts[-1].
    pytest.param([], {"bins_upper_edge": 3000}, "no bins", id="empty-with-edge"),
    pytest.param([], {}, "no bins", id="empty-without-edge"),
    # A single bin used to report "not uniform".
    pytest.param([0], {}, "single histogram bin", id="single-bin-without-edge"),
])
def test_invalid_bin_starts_are_rejected(bins, histogram_cfg, message):
    with pytest.raises(ValueError, match=message):
        _approximate_with_bins(bins, histogram_cfg)


def test_single_bin_with_declared_edge_grows_at_its_midpoint():
    # [0, 3000): midpoint 1500 kPa -> dK 15 -> 3.375e-5 mm x 2 cycles.
    stub = _Stub({"bins_upper_edge": 3000})
    histograms = pd.DataFrame({"bins": [0], "component": [4]})
    stub.get_approximate_flaw_growth_solution_for_single_flaw_location(
        1.0, 1, 1.0, histograms, "external", 1, "circumferential")
    table = stub.approximate_flaw_growth_for_single_flaw_location_and_length_df
    assert table.loc[table.initial_flaw_depth == 1.0, "a"].iloc[0] == pytest.approx(
        1.0 + 6.75e-5, rel=1e-12)


# The legacy solvers concatenate onto an empty DataFrame; pandas' FutureWarning
# about that is unrelated to the histogram bins.
_LEGACY_CONCAT = pytest.mark.filterwarnings(
    "ignore:The behavior of DataFrame concatenation:FutureWarning")


def _run_both_solvers(histogram_cfg):
    stub = _Stub({**histogram_cfg, "component_index": [1]})
    settings = stub.cfg.default["settings"]
    settings.update(multi_process=False, factor_of_safety=1.0,
                    location_array=["external", "internal"],
                    orientation_array=["circumferential"])
    histograms = _histograms([0, 6, 4])
    stub.get_approximate_flaw_growth_due_to_histograms(histograms, 1.0)
    stub.get_flaw_growth_due_to_histograms(histograms, 1.0)


def _edge_warnings(caplog):
    return [r for r in caplog.records if "bins_upper_edge not declared" in r.getMessage()]


@_LEGACY_CONCAT
def test_inferred_edge_warns_once_per_run(caplog):
    # Two solvers x two locations used to log the inferred edge four times.
    with caplog.at_level("WARNING"):
        _run_both_solvers({})
    assert len(_edge_warnings(caplog)) == 1


@_LEGACY_CONCAT
def test_declared_edge_does_not_warn(caplog):
    with caplog.at_level("WARNING"):
        _run_both_solvers({"bins_upper_edge": 3000})
    assert _edge_warnings(caplog) == []


def test_per_location_solver_does_not_warn(caplog):
    # The per-location solvers are the Pool worker targets.
    with caplog.at_level("WARNING"):
        _approximate_final_depth([0, 0, 4], {})
        _first_year_depth([0, 0, 4], {})
    assert _edge_warnings(caplog) == []


class _DepthStub(_Stub):
    """FAD properties that follow the current flaw depth: K_r = a / 100, L_r = a / 10."""

    def get_flaw_fad_properties(self):
        super().get_flaw_fad_properties()
        depth = self.flaw.dimensions["a"]
        self.K_r, self.L_r = depth / 100, depth / 10

    def get_K_r_allowable(self):
        self.K_r_allowable = 1.0 - self.L_r / 10


@pytest.mark.parametrize("counts, growth", [
    pytest.param([0, 6, 4], MIDDLE_ROW_GROWTH + TOP_ROW_GROWTH, id="growth"),
    pytest.param([0, 0, 0], 0.0, id="no-cycles"),
])
def test_approximate_acceptance_uses_the_grown_depth(counts, growth):
    # #4435 review P1: K_r and L_r were those of the depth before the last bin's
    # growth, and without cycles those of the previously evaluated flaw.
    stub = _DepthStub({"bins_upper_edge": 3000})
    stub.get_approximate_flaw_growth_solution_for_single_flaw_location(
        1.0, 1, 1.0, _histograms(counts), "external", 1, "circumferential")
    table = stub.approximate_flaw_growth_for_single_flaw_location_and_length_df
    for start, row in zip((1.0, 2.0), table.itertuples(), strict=True):
        depth = start + growth
        assert (row.a, row.K_r, row.L_r, row.K_r_allowable) == pytest.approx(
            (depth, depth / 100, depth / 10, 1.0 - depth / 100), rel=1e-12)


@pytest.mark.parametrize("start", [-1000, "0"])
def test_stress_range_starts_are_nonnegative_measurements(start):
    # [-1000, 1000) would turn 400000 half cycles into zero growth.
    stub = _Stub({"bins_upper_edge": 1000})
    histogram = pd.DataFrame({"bins": [start], "component": [400000]})
    with pytest.raises(ValueError, match="bin starts"):
        stub.get_approximate_flaw_growth_solution_for_single_flaw_location(
            1, 1, 1, histogram, "external", 1, "circumferential")


@pytest.mark.parametrize("indices", [[], [0], [2], [True], [None], ["1"]])
def test_histogram_component_must_select_counts(indices):
    # Column 0 holds kPa. Misreading 1000 and 2000 as half cycles adds
    # 500 * 1e-8 * 15**3 + 1000 * 1e-8 * 25**3 = 0.173125 mm.
    stub = _Stub({"bins_upper_edge": 3000, "component_index": indices})
    stub.cfg.default["settings"].update(
        multi_process=False, factor_of_safety=1, location_array=["external"],
        orientation_array=["circumferential"])
    with pytest.raises(ValueError, match="component_index"):
        stub.get_approximate_flaw_growth_due_to_histograms(_histograms([0, 0, 4]), 1)


@pytest.mark.parametrize("values", [[1, float("nan")], [1, False], [1, -1], [1, None], [], None])
@pytest.mark.parametrize("approximate", [True, False])
def test_growth_validates_all_requested_lives_before_max(values, approximate):
    stub = _Stub({"bins_upper_edge": 3000, "component_index": [1]})
    stub.cfg.default["settings"].update(
        multi_process=False, factor_of_safety=1, location_array=["external"],
        orientation_array=["circumferential"], service_life=dict(values=values, solution_step=1))
    # A valid one-year entry adds TOP_ROW_GROWTH. It cannot validate the other entry.
    with pytest.raises(ValueError, match="service life"):
        if approximate:
            stub.get_approximate_flaw_growth_due_to_histograms(_histograms([0, 0, 4]), 1)
        else:
            stub.get_flaw_growth_for_single_flaw_location(
                1, 1, 1, _histograms([0, 0, 4]), "external", "circumferential")
