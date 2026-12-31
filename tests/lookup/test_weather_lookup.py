"""Weather window and scatter workability lookup tables (P14 module 28)."""

from __future__ import annotations

import hashlib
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


def test_hourly_csv_matches_ndbc_archive():
    # Digest of the NOAA 46042h2019.txt rebuild in docs/lookup/weather/README.md.
    hourly = wl.SERIES_CSV.read_bytes().replace(b"\r\n", b"\n")
    assert hashlib.sha256(hourly).hexdigest() == "df1d8f4169a946292da38d7fbb14468e3b4db53db9a52ed6e97af83e30cb54c7"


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


@pytest.mark.parametrize("bad", [None, True, 1, np.array(1), b"1"])
def test_weather_sequences_cannot_be_scalars_or_encoded_text(bad):
    with pytest.raises(ValueError, match="hs_limit_m"):
        wl.build_table("persistence", {"hs_limit_m": bad, "duration_h": [6],
                                       "contingency_h": [0]}, refine=False)
    with pytest.raises(ValueError, match="hs_edges"):
        wl.scatter_from_series([2], [5], hs_edges=bad)
    with pytest.raises(ValueError, match="hs"):
        wl.scatter_from_series(bad, [5])
    with pytest.raises(ValueError, match="tp_bins"):
        wl.per_tp_limits(bad, 2, 10)


def test_interpolation_cannot_invent_a_start_or_viable_window_count():
    grid = {"hs_limit_m": [1], "duration_h": [1, 2], "contingency_h": [0]}
    table = wl.build_table("persistence", grid, refine=False)
    # NDBC 46042, 2019. A 1.5 h task needs two consecutive readings.
    hs = wl.load_series()[1]
    assert hs[2588:2590] == (2.41, 2.26)
    pairs = [i for i in range(len(hs) - 1) if hs[i] <= 1 and hs[i + 1] <= 1]
    starts = [i for i in pairs if not i or not hs[i - 1] <= 1]
    assert (starts[0], len(starts)) == (3863, 25)
    assert next(i for i in pairs if hs[i] < 1 and hs[i + 1] < 1) == 3938
    for col in ("first_window_start_h", "first_window_start_strict_h", "num_viable_windows",
                "workability_pct", "mean_wait_h"):
        result = wl.lookup_weather(table, [col], hs_limit_m=1, duration_h=1.5, contingency_h=0)
        assert not result.trusted and col in result.flag_boundary
        assert wl.lookup_weather(table, [col], hs_limit_m=1, duration_h=2, contingency_h=0).trusted


def test_interpolation_cannot_invent_access_windows():
    grid = {"hs_limit_m": [2], "tp_limit_s": [10], "task_h": [1, 2], "alpha": [0.75]}
    table = wl.build_table("access", grid, refine=False)
    # Count runs of at least two hours at Hs <= 1.5 m and Tp <= 10 s.
    _, hs, tp = wl.load_series()
    ok = [h <= 1.5 and t <= 10 for h, t in zip(hs, tp)]
    assert sum(ok[i] and ok[i + 1] and (not i or not ok[i - 1]) for i in range(len(ok) - 1)) == 103
    result = wl.lookup_weather(table, hs_limit_m=2, tp_limit_s=10, task_h=1.5, alpha=0.75)
    assert not result.trusted
    assert set(result.flag_boundary) == {"usable_window_count", "usable_window_pct"}


def test_interpolated_height_cannot_invent_window_statistics():
    grid = {"hs_limit_m": [1.5, 2], "duration_h": [6], "contingency_h": [0]}
    table = wl.build_table("persistence_tool", grid, refine=False)
    # NDBC excerpt at 1.75 m. The 90 qualifying samples form 14 runs,
    # including 12 with at least two samples. The longest has 21 samples.
    cell = wl.tool_cell(1.75, 6, 0)
    assert cell["num_windows"] == 14 and cell["num_viable_windows"] == 12
    assert cell["longest_window_h"] == 21 * 3
    assert cell["mean_window_h"] == round(90 * 3 / 14, 1)
    # 299 observed starts. Sum the 3 h steps to the next viable start.
    assert cell["mean_wait_h"] == pytest.approx(14532 / 299)
    for col in ("num_windows", "longest_window_h", "mean_window_h", "mean_wait_h"):
        result = wl.lookup_weather(table, [col], hs_limit_m=1.75, duration_h=6, contingency_h=0)
        assert not result.trusted and col in result.flag_boundary


def test_equal_mean_windows_do_not_certify_interpolation_between_heights():
    grid = {"hs_limit_m": [1.18, 1.32], "duration_h": [3], "contingency_h": [0]}
    table = wl.build_table("persistence_tool", grid, refine=False)
    col = "mean_window_h"
    task = dict(duration_h=np.int32(3), contingency_h=np.int32(0))
    for limit, expected in zip(grid["hs_limit_m"], (18 / 2, 72 / 8), strict=True):
        node = wl.lookup_weather(table, [col], hs_limit_m=limit, **task)
        assert node.trusted and node.values[col] == expected

    # Six runs in the bundled three-hour excerpt at the intermediate limit.
    runs = [3, 3, 6, 6, 12, 3]
    assert wl.tool_cell(1.23, **task)[col] == sum(runs) / len(runs)
    result = wl.lookup_weather(table, [col], hs_limit_m=1.23, **task)
    assert result.values[col] == pytest.approx(9)
    assert not result.trusted and result.flag_boundary == [col]


@pytest.mark.parametrize("header,extra", [
    ("time_utc", "2019-01-01T01:00"), ("hs_m", "3"), ("tp_s", "12"),
])
def test_hourly_record_rejects_duplicate_required_headers(tmp_path, header, extra):
    path = tmp_path / "hourly.csv"
    path.write_text(f"{header},time_utc,hs_m,tp_s\n{extra},2019-01-01T00:00,1,5\n")
    with pytest.raises(ValueError, match=header):
        wl.load_series(path)


def test_reload_replaced_hourly_record(tmp_path):
    path = tmp_path / "hourly.csv"
    for h in (1, 3):
        path.write_text(f"time_utc,hs_m,tp_s\n2019-01-01T00:00,{h},5\n")
        assert wl.load_series(path)[1] == (h,)


@pytest.mark.parametrize("row", [
    "2019-01-01T00:00,1,5", "2019-01-01T02:00,1,5", ",1,5", "2019-01-01T01:00,1",
])
def test_hourly_record_needs_one_complete_row_per_hour(tmp_path, row):
    path = tmp_path / "hourly.csv"
    path.write_text(f"time_utc,hs_m,tp_s\n2019-01-01T00:00,1,5\n{row}\n")
    with pytest.raises(ValueError, match="time_utc|tp_s"):
        wl.load_series(path)


def test_hourly_record_rejects_surplus_fields(tmp_path):
    # An unquoted decimal-comma height would otherwise read as Hs 1 m, Tp 8 s.
    path = tmp_path / "hourly.csv"
    path.write_text("time_utc,hs_m,tp_s\n2019-01-01T00:00,1,8,15\n")
    with pytest.raises(ValueError, match="more fields"):
        wl.load_series(path)


def test_hourly_record_rejects_unterminated_quote(tmp_path):
    # Lenient parsing would fold the second hour into the open note.
    path = tmp_path / "hourly.csv"
    rows = ["2019-01-01T00:00,1,8,{}", "2019-01-01T01:00,3,15,rough"]
    path.write_text("time_utc,hs_m,tp_s,note\n" + "\n".join(rows).format('"ok') + "\n")
    with pytest.raises(ValueError, match="malformed"):
        wl.load_series(path)
    path.write_text("time_utc,hs_m,tp_s,note\n" + "\n".join(rows).format('"ok"') + "\n")
    assert wl.load_series(path)[1] == (1, 3)


def test_equal_counts_can_hide_merged_windows_between_height_limits():
    grid = {"hs_limit_m": [2, 2.5], "duration_h": [1, 3], "contingency_h": [0]}
    table = wl.build_table("persistence_tool", grid, refine=False)
    point = dict(hs_limit_m=2.05, duration_h=np.int32(3), contingency_h=np.int32(0))
    # Count consecutive qualifying samples in the bundled three-hour excerpt.
    hs = wl.load_series()[1][2080:2980:3]
    edges = np.flatnonzero(np.diff(np.r_[False, np.array(hs) <= 2.05, False]))
    lengths = 3 * (edges[1::2] - edges[::2])
    assert lengths.tolist() == [3, 39, 12, 75, 27, 30, 30, 75, 42, 99]
    direct = wl.tool_cell(**point)
    for col in ("num_viable_windows", "num_windows"):
        assert direct[col] == len(lengths) == 10
        for limit in grid["hs_limit_m"]:
            # At fixed Hs, either duration requires just one sample.
            at_limit = wl.lookup_weather(table, [col], hs_limit_m=limit, duration_h=2, contingency_h=0)
            assert at_limit.trusted and at_limit.values[col] == 12
        result = wl.lookup_weather(table, [col], **point)
        assert result.values[col] == pytest.approx(12)
        assert not result.trusted and result.flag_boundary == [col]


@pytest.mark.parametrize("axis,limits,point,endpoint_count,interior_count", [
    ("tp_limit_s", [10, 21.05], dict(hs_limit_m=1.5, tp_limit_s=19.05, task_h=1, alpha=1), 241, 242),
    ("alpha", [0.78, 0.8], dict(hs_limit_m=3, tp_limit_s=10, task_h=1, alpha=0.79), 460, 459),
])
def test_equal_access_counts_do_not_certify_interpolation(axis, limits, point, endpoint_count, interior_count):
    grid = {k: [v] for k, v in point.items()}
    grid[axis] = limits
    table = wl.build_table("access", grid, refine=False)
    direct = wl.access_cell(**point)
    for col in ("window_count", "usable_window_count"):
        assert [row[col] for row in table] == [endpoint_count, endpoint_count]
        assert direct[col] == interior_count
        result = wl.lookup_weather(table, [col], **point)
        assert not result.trusted and result.flag_boundary == [col]


@pytest.mark.parametrize("first,second", [
    ("00:00", "01:00"),
    ("2019-01-01", "2019-01-01T01:00"),
    ("2018-12-31T23:00", "2019-01-01"),
    ("2019-01-01T00:00:1", "2019-01-01T01:00:1"),
])
def test_hourly_record_requires_explicit_dates_and_times(tmp_path, first, second):
    path = tmp_path / "hourly.csv"
    path.write_text(f"time_utc,hs_m,tp_s\n{first},1,5\n{second},1,5\n")
    with pytest.raises(ValueError, match="time_utc"):
        wl.load_series(path)


def test_lookup_weather_validates_point_and_column_types():
    from datetime import datetime, timedelta

    point = dict(hs_limit_m=np.int32(2), tp_limit_s=np.int32(10), task_h=np.int32(1), alpha=np.int32(1))
    table = wl.build_table("access", {k: [v] for k, v in point.items()}, refine=False)
    assert wl.lookup_weather(table, ["window_count"], **point).trusted
    for bad in (False, np.bool_(True), np.ma.masked, np.ma.array(1, mask=True), math.nan,
                np.timedelta64(1, "h"), np.datetime64("2019-01-01"), timedelta(hours=1),
                datetime(2019, 1, 1), 1 + 0j, "", None):
        for axis in point:
            with pytest.raises(ValueError, match=axis):
                wl.lookup_weather(table, ["window_count"], **{**point, axis: bad})
        with pytest.raises(ValueError, match="outputs"):
            wl.lookup_weather(table, [bad], **point)
    with pytest.raises(ValueError, match="outputs"):
        wl.lookup_weather(table, False, **point)
