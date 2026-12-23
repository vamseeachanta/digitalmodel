"""Weather window and scatter workability lookup tables (P14 module 28)."""

from __future__ import annotations

import json
import math
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.lookup import Monotone, check
from digitalmodel.lookup import weather as wl

DATA = Path(__file__).parent / "data" / "weather_deckhand_cells.json"
SUMMARY = Path(__file__).resolve().parents[2] / "docs" / "lookup" / "weather" / "summary.json"

SMALL = {
    "scatter_ndbc": {"hs_limit_m": [0.5, 1.5 * (1 - 1e-8), 1.5, 2.0, 8.0], "tp_limit_s": [3.0, 8.0, 10.0, 25.0]},
    "scatter_default": {"hs_limit_m": [0.5, 2.0, 6.0], "tp_limit_s": [3.0, 10.0, 25.0]},
    "persistence": {"hs_limit_m": [0.75, 1.5, 3.0], "duration_h": [3.0, 6.0, 24.0],
                    "contingency_h": [0.0, 3.0]},
    "access": {"hs_limit_m": [1.0, 2.5], "tp_limit_s": [8.0, wl.TP_NONE], "task_h": [1.0, 12.0],
               "alpha": [0.8, 1.0]},
    "persistence_tool": {"hs_limit_m": [1.0, 2.0, 3.0], "duration_h": [3.0, 12.0, 48.0],
                         "contingency_h": [0.0, 9.0]},
}


def _small(name):
    return wl.build_table(name, SMALL[name], refine=False)


@pytest.mark.parametrize("name", wl.TABLES)
def test_every_invariant_break_has_a_known_cause(name):
    table = _small(name)
    rep = check(table, wl.invariants(name))
    unexplained = [v for v in rep.violations if v.invariant not in wl.KNOWN_BREAKS]
    assert not unexplained, unexplained[:3]
    assert all(n > 0 for k, n in rep.checked.items() if "wait" not in k), rep.checked


def test_series_file():
    times, hs, tp = wl.load_series()
    assert len(times) == 8760 and times[0] == "2019-01-01T00:00" and times[-1] == "2019-12-31T23:00"
    assert sum(not math.isnan(h) for h in hs) == 8665
    assert all(math.isnan(h) == math.isnan(t) for h, t in zip(hs, tp))


def test_scatter_counts_every_valid_hour():
    hs_b, tp_b, counts = wl.scatter("ndbc")
    assert sum(sum(r) for r in counts) == 8665
    assert (len(counts), len(counts[0])) == (len(wl.HS_EDGES), len(wl.TP_EDGES))


def test_scatter_from_series_bins_at_upper_edges():
    counts = wl.scatter_from_series([0.5, 0.51, 1.0, math.nan], [4.0, 4.01, 5.0, 6.0], [0.5, 1.0], [4.0, 5.0])
    assert counts == [[1.0, 0.0], [0.0, 2.0]]
    with pytest.raises(ValueError):
        wl.scatter_from_series([1.5], [4.0], [0.5, 1.0], [4.0, 5.0])


# Hand calculations (docs/lookup/weather/README.md)
def test_h1_h2_scatter_cells():
    assert wl.scatter_cell(2.0, 25.0)["op_dm_hs_only_pct"] == pytest.approx(100 * 4562 / 8665, rel=1e-14)
    row = wl.scatter_cell(1.5, 10.0)
    assert row["op_dm_pct"] == pytest.approx(100 * 802 / 8665, rel=1e-14)
    assert row["td_pct"] == pytest.approx(100 * 802 / 8760, rel=1e-14)  # scatter = time domain at edges
    assert row["op_prob_pct"] == 9.3


def test_h3_alpha_scales_the_hs_limit():
    a = wl.access_cell(2.5, wl.TP_NONE, 1.0, 0.8)
    b = wl.access_cell(2.0, wl.TP_NONE, 1.0, 1.0)
    assert a == b
    assert a["workable_pct"] == pytest.approx(100 * 4562 / 8760, rel=1e-14)


def test_h4_to_h7_persistence_cell():
    row = wl.persistence_cell(0.75, 6.0, 0.0)
    assert row["num_windows"] == 15 and row["num_viable_windows"] == 3
    assert row["workability_pct"] == pytest.approx(100 * 35 / 8760, rel=1e-14)
    assert row["first_window_start_h"] == 5312.0
    assert row["mean_wait_h"] == pytest.approx(2155.2915026964, rel=1e-12)
    assert wl.persistence_cell(0.75, 3.0, 3.0)["workability_pct"] == row["workability_pct"]


def test_h8_default_scatter_all_operable_is_above_100_pct_6409():
    """Every bin operable: 100 % by hand; the module returns 100.00000000000003 (#6409)."""
    row = wl.scatter_cell(6.0, 25.0, scatter_name="default")
    assert row["op_dm_hs_only_pct"] == pytest.approx(100.0, rel=1e-15)
    assert row["op_prob_pct"] == 100.0


def test_counts_scatter_breaks_the_0_100_range_6408():
    row = wl.scatter_cell(2.0, 25.0)
    assert row["op_prob_pct"] == 52.6
    if row["op_pct"] > 100:  # #6408 open: counts read as probabilities
        assert row["op_pct"] == pytest.approx(100 * 4562, rel=1e-12)


def test_mean_wait_falls_for_a_longer_operation_6410():
    a = wl.tool_cell(1.4375, 30.0, 0.0)["mean_wait_h"]
    b = wl.tool_cell(1.4375, 36.0, 0.0)["mean_wait_h"]
    assert wl.KNOWN_BREAKS["longer operation never shortens the mean wait"] == 6410
    assert a == pytest.approx(260.19272727272727, rel=1e-12) or a <= b


def test_monotone_and_sum_invariants_catch_planted_breaks():
    table = _small("persistence")
    # 6 h + 0 h has the same T_POP + T_C as 3 h + 3 h, and 24 h comes after it.
    row = next(r for r in table if r["hs_limit_m"] == 3.0 and r["duration_h"] == 24.0
               and r["contingency_h"] == 0.0)
    row["workability_pct"] += 5.0
    twin = next(r for r in table if r["hs_limit_m"] == 3.0 and r["duration_h"] == 6.0
                and r["contingency_h"] == 0.0)
    twin["workability_pct"] += 1e-6
    assert not check(table, [Monotone("workability_pct", "duration_h", "non_increasing")]).ok
    assert not check(table, [wl.SumOnly(["workability_pct"])]).ok


def test_deckhand_tools_match_the_table():
    doc = json.loads(DATA.read_text(encoding="utf-8"))
    assert len(doc["cells"]) == 104
    for c in doc["cells"]:
        res = c["result"]
        assert not c["is_error"], c
        if c["tool"] == "scatter_workability":
            row = wl.scatter_cell(**c["node"], scatter_name="ndbc" if c["table"] == "scatter_ndbc" else "default")
            want = min(row[c["column"]], 100.0)  # the tool keeps the 100 % endpoint (#6409)
            if c["table"] == "scatter_ndbc":
                assert res["operability_pct"] == want  # integer counts: exact
            else:
                assert res["operability_pct"] == pytest.approx(want, rel=1e-15, abs=0)
        else:
            row = wl.tool_cell(**c["node"])
            assert res["workability_pct"] == row["workability_pct"]
            assert res["calm_hours_pct"] == row["calm_hours_pct"]
            assert res["number_of_windows"] == row["num_windows"]
            assert res["number_of_windows_long_enough"] == row["num_viable_windows"]
            assert res["longest_window_hours"] == row["longest_window_h"]
            assert res["mean_window_hours"] == row["mean_window_h"]
            assert (res["pass_fail"] == "PASS") == row["fits"]


def test_every_unexpected_probe_has_a_known_cause():
    for p in wl.range_probes():
        if not p["as_expected"]:
            assert (p["function"], p["input"], p["value"]) in wl.KNOWN_CAUSES, p


def test_numpy_inputs_equal_floats():
    assert wl.scatter_cell(np.int64(2), np.float32(10.0)) == wl.scatter_cell(2.0, 10.0)
    assert wl.persistence_cell(np.float64(1.5), np.int64(6), np.int32(0)) == wl.persistence_cell(1.5, 6.0, 0.0)
    assert wl.access_cell(np.int64(2), 12.0, np.int64(12), np.float64(0.8)) == wl.access_cell(2.0, 12.0, 12.0, 0.8)


@pytest.fixture(scope="module")
def persistence_table():
    return _small("persistence")


def test_lookup_refuses_bad_points(persistence_table):
    good = {"hs_limit_m": 1.5, "duration_h": 6.0, "contingency_h": 0.0}
    assert wl.lookup_weather(persistence_table, ["workability_pct"], **good).trusted
    assert wl.lookup_weather(persistence_table, ["workability_pct"],
                             **{**good, "duration_h": np.int64(6)}).values == \
        wl.lookup_weather(persistence_table, ["workability_pct"], **good).values
    for bad in ({"hs_limit_m": math.nan}, {"duration_h": 0.0}, {"contingency_h": -1.0},
                {"hs_limit_m": True}, {"duration_h": math.inf}):
        with pytest.raises(ValueError):
            wl.lookup_weather(persistence_table, ["workability_pct"], **{**good, **bad})
    with pytest.raises(KeyError):
        wl.lookup_weather(persistence_table, ["workability_pct"], hs_limit_m=1.5)


def test_summary_matches_the_tables():
    s = json.loads(SUMMARY.read_text(encoding="utf-8"))
    assert s["total_cells"] == sum(t["cells"] for t in s["tables"].values())
    for name, t in s["tables"].items():
        assert set(t["invariant_breaks"]) <= set(wl.KNOWN_BREAKS), name
        assert all(t["break_issues"][k] == wl.KNOWN_BREAKS[k] for k in t["invariant_breaks"])
    assert s["tables"]["access"]["breaks_total"] == 0
    assert all(h["abs_diff"] < 1e-12 for h in s["hand_cells"])
