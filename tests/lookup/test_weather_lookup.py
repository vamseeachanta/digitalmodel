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


def test_h8_default_scatter_all_operable_is_100_pct_6409():
    """All upper edges are at or below 6 m, so all occurrences count."""
    row = wl.scatter_cell(6.0, 25.0, scatter_name="default")
    assert row["op_dm_hs_only_pct"] == 100.0
    assert row["op_prob_pct"] == 100.0


def test_counts_and_probabilities_match_6408():
    row = wl.scatter_cell(2.0, 25.0)
    assert row["op_prob_pct"] == 52.6
    assert row["op_pct"] == 52.6  # 4562 / 8665


def test_mean_wait_falls_for_a_longer_operation_6410():
    a = wl.tool_cell(1.4375, 30.0, 0.0)["mean_wait_h"]
    b = wl.tool_cell(1.4375, 36.0, 0.0)["mean_wait_h"]
    assert wl.KNOWN_BREAKS["longer operation never shortens the mean wait"] == 6410
    # Brute-force sums over the excerpt up to each last feasible start.
    assert a <= b or (a == pytest.approx(71553 / 275) and b == pytest.approx(4455 / 60))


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
            want = row[c["column"]]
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


def test_only_unexpected_probes_have_known_causes():
    for p in wl.range_probes():
        key = (p["function"], p["input"], p["value"])
        assert (key in wl.KNOWN_CAUSES) == (not p["as_expected"]), p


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


BAD = (math.nan, math.inf, -math.inf, None, True, False, np.bool_(True), "1", "", [], -1, 10**400)


@pytest.mark.parametrize("func,args", [
    (wl.scatter_cell, (2, 10)),
    (wl.tool_cell, (2, 6, 3)),
    (wl.persistence_cell, (2, 6, 3)),
    (wl.access_cell, (2, 10, 6, 1)),
])
def test_cell_checks_each_axis_before_conversion_or_addition(func, args):
    for i in range(len(args)):
        for bad in (*BAD, 0):
            if len(args) == 3 and i == 2 and type(bad) is int and bad == 0:
                continue  # exactly zero contingency is valid
            with pytest.raises(ValueError):
                func(*args[:i], bad, *args[i + 1:])
    if len(args) == 3:
        with pytest.raises(ValueError):
            func(2, 1e308, 1e308)


def test_bad_scatter_data_cannot_count_as_calm_or_disappear():
    for bad in (*BAD[1:], 0):
        for h, t in ((bad, 4), (1, bad), (math.nan, bad)):
            with pytest.raises(ValueError):
                wl.scatter_from_series([h], [t])
    for hs, tp in (([], []), ([1, 2], [4]), ([1], [4, 5])):
        with pytest.raises(ValueError):
            wl.scatter_from_series(hs, tp)
    for edges in ([], [0, 1], [2, 1], [1, 1], [True], [math.nan], [math.inf]):
        with pytest.raises(ValueError):
            wl.scatter_from_series([1], [4], hs_edges=edges)
        with pytest.raises(ValueError):
            wl.per_tp_limits(edges, 2, 10)
    for bad in (*BAD, 0):
        with pytest.raises(ValueError):
            wl.per_tp_limits([4], bad, 3)
        with pytest.raises(ValueError):
            wl.per_tp_limits([4], 2, bad)
    assert wl.per_tp_limits([4, 5], 2, 4) == [2, 0]


def test_grid_and_lookup_validate_the_original_inputs():
    name = "access"
    point = dict(hs_limit_m=1, tp_limit_s=8, task_h=1, alpha=1)
    grid = {k: [v] for k, v in point.items()}
    table = wl.build_table(name, grid, refine=False)
    assert wl.lookup_weather(table, **point).trusted
    for bad in (*BAD, 0, 1.000001):
        with pytest.raises(ValueError):
            wl.lookup_weather(table, **{**point, "alpha": bad})
        with pytest.raises(ValueError):
            wl.build_table(name, {**grid, "alpha": [bad]}, refine=False)
    for bad in (True, math.nan, math.inf, -1, 0, 1.5, "2"):
        with pytest.raises(ValueError):
            wl.build_table(name, grid, max_cells=bad)
    with pytest.raises(ValueError):
        wl.build_table(name, {**grid, "alhpa": [1]})
    with pytest.raises(ValueError):
        wl.lookup_weather(table, **point, unknown=0)
    assert not wl.lookup_weather(table, **{**point, "hs_limit_m": 1e300}).trusted


def test_scatter_lookup_checks_fixed_dataset_and_bin_steps():
    table = _small("scatter_ndbc")
    point = dict(hs_limit_m=1.5, tp_limit_s=10)
    assert wl.lookup_weather(table, **point, scatter_name="ndbc").trusted
    with pytest.raises(ValueError):
        wl.lookup_weather(table, **point, scatter_name="default")
    # Halfway across the probe gap, Hs=1.5 m is still outside the limit.
    p = {**point, "hs_limit_m": 1.5 * (1 - 5e-9)}
    result = wl.lookup_weather(table, ["op_dm_pct"], **p)
    assert not result.trusted or result.values["op_dm_pct"] == wl.scatter_cell(**p)["op_dm_pct"]


def test_bad_series_input(tmp_path):
    from scripts.lookup.prepare_weather_data import read_raw

    path = tmp_path / "data"
    for bad in ("-1", "0", "nan", "inf", "1e400"):
        path.write_text(f"2019 01 01 00 50 0 0 0 {bad} 5\n")
        with pytest.raises(ValueError):
            read_raw(path)
        path.write_text(f"time_utc,hs_m,tp_s\n2019-01-01T00:00,1,{bad}\n")
        with pytest.raises(ValueError):
            wl.load_series(str(path))
    for data in ("", "2019 01 01 00 50 0 0 0 99.00 99.00", "2020 01 01 00 50 0 0 0 1 5"):
        path.write_text(data)
        with pytest.raises(ValueError):
            read_raw(path)
    with pytest.raises(ValueError):
        wl.load_series("")


def test_summary_reflects_normalised_counts_and_current_probes():
    s = json.loads(SUMMARY.read_text(encoding="utf-8"))
    for name in ("scatter_ndbc", "scatter_default"):
        assert s["tables"][name]["breaks_total"] == 0
    for saved, actual in zip(s["range_probes"], wl.range_probes(), strict=True):
        assert saved["as_expected"] == actual["as_expected"]


def test_builder_refuses_nonpositive_sample_size():
    from scripts.lookup.build_weather_table import accuracy
    for n in (0, -1, True, math.nan, None, "1", ""):
        with pytest.raises(ValueError):
            accuracy(None, "access", "workable_pct", n, None)


@pytest.mark.parametrize("func,hs,limit,wait", [
    (wl.persistence_cell, 0.75, 16, 3425),
    (wl.tool_cell, 1.4375, 51, 81),
])
def test_wait_obeys_window_fit_tolerance(func, hs, limit, wait):
    # One feasible start at hour 6850 (hour 162 for the excerpt).
    # The mean of the descending sequence to zero is half that time.
    for duration in (limit, limit + 1e-10):
        cell = func(hs, duration, 0)
        assert cell["fits"] and cell["mean_wait_h"] == wait
    cell = func(hs, limit + 0.01, 0)
    assert not cell["fits"] and math.isnan(cell["mean_wait_h"])


def test_replay_uses_the_same_inclusive_height_limit_and_minimum_step():
    # Unique minima in the CSV and excerpt are at hours 6858 and 198.
    for func, hs, start in ((wl.persistence_cell, 0.57, 6858), (wl.tool_cell, 1.03, 198)):
        cell = func(hs * (1 - 5e-10), 1, 0)
        assert cell["fits"] and cell["first_window_start_h"] == start
        assert cell["mean_wait_h"] == start / 2
        assert func(hs, 5e-324, 0)["mean_wait_h"] == start / 2


def test_bad_build_options_do_not_silently_use_defaults():
    for value in (0, 1, "False", math.nan, None):
        with pytest.raises(ValueError):
            wl.build_table("access", SMALL["access"], refine=value)
    for value in ("", [], {"typo": [1]}):
        with pytest.raises(ValueError):
            wl.build_all(grid=value)
        with pytest.raises(ValueError):
            wl.build_all(max_cells=value)


def test_sum_only_requires_output_columns():
    for outputs in ([], "", "workability_pct", [""], [True]):
        with pytest.raises(ValueError):
            wl.SumOnly(outputs)


@pytest.mark.parametrize("name", ["scatter_ndbc", "scatter_default"])
def test_scatter_percentages_round_trip_as_numbers(name, tmp_path):
    from digitalmodel.lookup import read_csv, save

    table = _small(name)
    restored = read_csv(save(table, tmp_path / name)["csv"])
    for row in table:
        point = table.inputs_of(row)
        result = wl.lookup_weather(restored, **point)
        assert result.trusted
        for col in table.outputs:
            # repr of a NumPy 2 scalar includes its type and cannot be read as CSV float.
            assert type(row[col]) is float
            assert result.values[col] == row[col]
