"""A missing demand statistic stays unknown, with a reason (#3279, A89).

``format_table_statistics_df`` and ``format_table_statistics_df_for_extreme_events``
used to fill a missing statistic with 0, so an unknown maximum load read as a
zero demand. A missing value now stays NaN and is listed, with its column,
start time and reason, in ``attrs["unknown_statistics"]``. A cell that is not a
real number (a boolean, complex, date, time span, infinity or malformed text)
is refused.
"""

import datetime

import numpy as np
import pandas as pd
import pytest

from digitalmodel.asset_integrity.common.database import Database

T0 = "2020-01-01 00:00:00"
T1 = "2020-01-01 01:00:00"
START0 = datetime.datetime(2020, 1, 1, 0, 0)


def make_db():
    return Database.__new__(Database)


def rows(values, column="load", data_type="float", table="T"):
    starts = [T0, T1][: len(values)]
    return pd.DataFrame({
        "TableName": [table] * len(values),
        "StatisticsClassId": [2] * len(values),
        "ColumnName": [column] * len(values),
        "ColumnDataType": [data_type] * len(values),
        "StartTime": starts,
        "EndTime": starts,
        "maximum": pd.Series(values),
    })


PLOT_CFG = {"x": ["StartTime"], "y": ["load"], "statistic": "maximum"}
EVENT_CFG = {"column_name": "load", "statistic": "maximum"}


def plot(values, **kw):
    return make_db().format_table_statistics_df(rows(values, **kw), PLOT_CFG)


def events(values, **kw):
    return make_db().format_table_statistics_df_for_extreme_events(EVENT_CFG, rows(values, **kw))


@pytest.mark.parametrize("missing", [np.nan, None, pd.NA, np.float32("nan")],
                         ids=["nan", "none", "pd_na", "float32_nan"])
@pytest.mark.parametrize("build,column", [(plot, "load"), (events, "load_maximum")],
                         ids=["plot", "events"])
def test_missing_statistic_is_not_zero_demand(build, column, missing):
    # Audit probe: one float 'load' row with maximum=NaN returned 0.0.
    df = build([missing])
    assert np.isnan(df[column].iloc[0])
    assert df.attrs["unknown_statistics"] == [
        {"column": column, "StartTime": START0, "reason": "maximum statistic missing"}]


def test_known_rows_kept_and_only_missing_row_listed():
    df = events([np.nan, 12.5])  # first element missing, last known
    assert np.isnan(df["load_maximum"].iloc[0])
    assert df["load_maximum"].iloc[1] == 12.5
    assert [r["StartTime"] for r in df.attrs["unknown_statistics"]] == [START0]


@pytest.mark.parametrize("value,expected", [
    (0.0, 0.0), (np.int32(3), 3.0), (np.float32(1.5), 1.5), ("12.5", 12.5), (-2, -2.0)])
def test_real_values_accepted(value, expected):
    df = plot([value])
    assert df["load"].iloc[0] == expected
    assert isinstance(df["load"].iloc[0], float)
    assert df.attrs["unknown_statistics"] == []


@pytest.mark.parametrize("bad", [
    True, np.bool_(False), 1 + 2j, np.inf, -np.inf, "abc", "nan", "",
    datetime.datetime(2020, 1, 1), datetime.timedelta(1), np.ma.masked],
    ids=["bool", "np_bool", "complex", "inf", "-inf", "text", "nan_text", "empty",
         "datetime", "timedelta", "masked"])
@pytest.mark.parametrize("build", [plot, events], ids=["plot", "events"])
def test_non_real_statistic_refused(build, bad):
    with pytest.raises((TypeError, ValueError)):
        build([bad])


def test_known_bigint_events_remain_distinct_with_missing_maximum():
    db = make_db()
    data = pd.concat([rows([1, 2], data_type="bigint"), rows([None], data_type="bigint")],
                     ignore_index=True)
    data["maximum"] = pd.Series([2**53, 2**53 + 1, None], dtype=object)
    data["StartTime"] = data["EndTime"] = ["2020-01-01", "2020-01-02", "2020-01-03"]
    db.input_df = data
    cfg = dict(EVENT_CFG, df="input_df", table_name="T", number_of_events=1,
               related_quantities=[])
    result = db.perform_extreme_event_analysis({"sets": [cfg]})[0]
    assert result.StartTime.iloc[0] == pd.Timestamp("2020-01-02")
    assert int(result.load_maximum.iloc[0]) == 2**53 + 1


def test_non_float_column_keeps_missing_value_unknown():
    df = plot([np.nan], data_type="varchar")
    assert pd.isna(df["load"].iloc[0])
    assert df.attrs["unknown_statistics"][0]["reason"] == "maximum statistic missing"


def test_extreme_event_missing_related_quantity_has_reason():
    db = make_db()
    load = rows([10.0], table="A")
    db.input_df = load  # no rows for related table B
    cfg = {"sets": [{"df": "input_df", "table_name": "A", "column_name": "load",
                     "statistic": "maximum", "number_of_events": 1,
                     "related_quantities": [{"table_name": "B", "column_name": "tension",
                                             "statistic": "maximum"}]}]}
    result = db.perform_extreme_event_analysis(cfg)[0]
    assert result["load_maximum"].iloc[0] == 10.0
    assert result["tension_maximum"].iloc[0] is None
    assert result.attrs["unknown_statistics"] == [
        {"column": "tension_maximum", "StartTime": START0,
         "reason": "no tension maximum statistic for this event"}]


def _rank(data, count=1, related=()):
    db = make_db()
    db.data = data
    cfg = dict(EVENT_CFG, df="data", table_name="T", number_of_events=count,
               related_quantities=related)
    return db.perform_extreme_event_analysis({"sets": [cfg]})[0]


@pytest.mark.parametrize("dtype", ["int", "decimal", "FLOAT"])
def test_numeric_extremes_are_ranked_by_value(dtype):
    # The larger load occurs in the second interval, even in text storage.
    result = _rank(rows(["9", "100"], data_type=dtype))
    assert result.load_maximum.tolist() == [100]
    assert result.StartTime.iloc[0] == pd.Timestamp(T1)


@pytest.mark.parametrize("bad", [-1, None, True, "1", float("nan"), 1.5])
def test_event_count_is_an_integer_count(bad):
    with pytest.raises(ValueError, match="number_of_events"):
        _rank(rows([9, 100]), bad)


def test_empty_extremes_and_missing_related_column():
    assert _rank(rows([1]).iloc[:0]).empty
    result = _rank(rows([100]), related=[dict(EVENT_CFG, table_name="T", column_name="pressure")])
    assert result.load_maximum.tolist() == [100]
    assert pd.isna(result.pressure_maximum.iloc[0])
    assert result.attrs["unknown_statistics"][0]["column"] == "pressure_maximum"


def test_related_quantity_cannot_replace_governing_load():
    data = pd.concat([rows([100]), rows([2], table="B")])
    with pytest.raises(ValueError, match="load_maximum"):
        _rank(data, related=[dict(EVENT_CFG, table_name="B")])


def test_statistics_align_by_time_when_samples_are_missing():
    pressure = rows([120, 5], column="pressure")
    pressure.StartTime = pressure.EndTime = [T1, "2020-01-01 02:00:00"]
    data = pd.concat([rows([10, 20]), pressure])
    result = make_db().format_table_statistics_df(data, dict(PLOT_CFG, y=["load", "pressure"]))
    # Only 01:00 has both measurements.
    assert result.dropna()[["load", "pressure"]].values.tolist() == [[20, 120]]
    assert result.pressure.iloc[2] == 5
    assert len(result.attrs["unknown_statistics"]) == 2


def test_event_times_from_sql_and_invalid_time():
    data = rows([9, 100])
    for col in ("StartTime", "EndTime"):
        data[col] = pd.to_datetime(data[col])
    assert _rank(data).StartTime.iloc[0] == pd.Timestamp(T1)
    data.StartTime = None
    with pytest.raises(ValueError, match="StartTime"):
        _rank(data)


def _intervals(hours):
    db = make_db()
    db.get_schema_statistics_class = lambda: None
    db.get_table_statistics_from_db = lambda table: pd.DataFrame({
        "ColumnName": ["load", "time"], "Minimum": [9, T0], "Maximum": [100, T1]})
    windows = []
    db.get_table_timetrace_statistics = lambda table, start, end, *_: windows.append(
        (start.hour, end.hour))
    db.get_timeline_statistics({
        "sets": [{"table": "T", "columns": ["load"], "time": "time"}],
        "schema": "S", "time_interval_in_hours": hours}, [])
    return windows


def test_time_column_can_follow_load_column():
    # Two hourly observations, at 00:00 and 01:00, require two bins.
    assert _intervals(1) == [(0, 1), (1, 2)]


@pytest.mark.parametrize("hours", [True, -1, 0, None, float("nan"), "1"])
def test_invalid_time_interval_is_not_a_window(hours):
    with pytest.raises((ValueError, TypeError), match="time_interval_in_hours"):
        _intervals(hours)


def test_repeated_records_are_kept_per_window():
    # A rerun appends the same statistics again; every record stays a row.
    data = pd.concat([rows([10, 20]), rows([10, 20])], ignore_index=True)
    result = make_db().format_table_statistics_df(data, PLOT_CFG)
    assert result.load.tolist() == [10, 10, 20, 20]
    pressure = rows([120], column="pressure")
    data = pd.concat([data, pressure], ignore_index=True)
    result = make_db().format_table_statistics_df(data, dict(PLOT_CFG, y=["load", "pressure"]))
    # One pressure record at 00:00 pairs with the first 00:00 load record only.
    assert result.load.tolist() == [10, 10, 20, 20]
    assert result.pressure.iloc[0] == 120
    assert result.pressure.iloc[1:].isna().all()


def test_parsed_bounds_clear_the_whole_fractional_second():
    db = make_db()
    db.get_schema_statistics_class = lambda: None
    db.get_table_statistics_from_db = lambda table: pd.DataFrame({
        "ColumnName": ["time"],
        "Minimum": [pd.Timestamp("2020-01-01 00:15:00.1234567")],
        "Maximum": [pd.Timestamp("2020-01-01 01:45:00.1234564")]})
    windows = []
    db.get_table_timetrace_statistics = lambda table, start, end, *_: windows.append(
        (start, end))
    db.get_timeline_statistics({
        "sets": [{"table": "T", "columns": ["load"], "time": "time"}],
        "schema": "S", "time_interval_in_hours": 1}, [])
    # Readings at 00:15 and 01:45 fall in the 00:00 and 01:00 hourly bins.
    assert [(s.hour, e.hour) for s, e in windows] == [(0, 1), (1, 2)]
    assert all(s.nanosecond == 0 for s, _ in windows)


PRESSURE = dict(EVENT_CFG, table_name="T", column_name="pressure")
BOTH = dict(PLOT_CFG, y=["load", "pressure"])


def test_peak_uses_the_same_repeat_even_after_ranking():
    # In acquisition order the two (load, pressure) pairs are (10, 5), (100, 120).
    data = pd.concat([rows([10, 100]), rows([5, 120], column="pressure")])
    data["StartTime"] = T0
    data["EndTime"] = T1
    assert _rank(data, related=[PRESSURE]).pressure_maximum.tolist() == [120]
    # A missing second measurement cannot be filled from the first run.
    result = _rank(data.iloc[:-1], related=[PRESSURE])
    assert pd.isna(result.pressure_maximum.iloc[0])
    assert result.attrs["unknown_statistics"][0]["column"] == "pressure_maximum"


@pytest.mark.parametrize("boundary", ["end", "tick"])
def test_peak_and_plot_use_the_exact_measurement_window(boundary):
    # Only the last pressure covers the load's interval, so (100, 120) governs.
    data = pd.concat([rows([100]), rows([5, 120], column="pressure")])
    data["StartTime"] = T0
    data["EndTime"] = T1
    if boundary == "end":
        data["EndTime"] = [T1, "2020-01-01 00:30:00", T1]
    else:
        # SQL datetime2(7) ticks differ by 100 ns.
        data["StartTime"] = [T0 + ".0000002", T0 + ".0000001", T0 + ".0000002"]
    result = _rank(data, related=[PRESSURE])
    assert result.pressure_maximum.tolist() == [120]
    plot_df = make_db().format_table_statistics_df(data, BOTH)
    assert plot_df.dropna()[["load", "pressure"]].values.tolist() == [[100, 120]]


def test_reversed_measurement_interval_cannot_supply_a_peak():
    data = rows([100])
    data["StartTime"] = T1  # 00:00 - 01:00 = -1 hour
    with pytest.raises(ValueError, match="EndTime"):
        _rank(data)
    with pytest.raises(ValueError, match="EndTime"):
        make_db().format_table_statistics_df(data, PLOT_CFG)


@pytest.mark.parametrize("dtype", ["FLOAT", "real", "int", "bigint", "decimal"])
@pytest.mark.parametrize("bad", [True, "", "error", np.inf])
def test_numeric_plot_statistics_require_finite_measurements(dtype, bad):
    with pytest.raises((TypeError, ValueError), match="load"):
        plot([bad], data_type=dtype)


def test_bigint_text_preserves_the_peak_and_its_pressure():
    # SQL text for 2**53 and 2**53 + 1. Only the latter has pressure 120.
    data = pd.concat([rows(["9007199254740992", "9007199254740993"], data_type="bigint"),
                      rows([5, 120], column="pressure")])
    result = _rank(data, related=[PRESSURE])
    assert result.pressure_maximum.tolist() == [120]
    assert result.load_maximum.iloc[0] == 2**53 + 1


def test_bigint_text_after_a_gap_remains_exact():
    data = pd.concat([rows(["9007199254740993"], data_type="bigint"),
                      rows([5], column="pressure")])
    data["StartTime"] = data["EndTime"] = [T1, T0]
    result = make_db().format_table_statistics_df(data, BOTH)
    assert pd.isna(result.load.iloc[0])
    assert result.load.iloc[1] == 2**53 + 1


def test_numeric_plot_text_has_numeric_order():
    # The lexicographic maximum would be "9".
    assert plot(["9", "100"], data_type="FLOAT").load.max() == 100


@pytest.mark.parametrize("statistic", ["minimum", "mean"])
def test_empty_related_table_without_its_statistic_keeps_the_peak(statistic):
    # The query returned only 'maximum'; related table B has no rows at all.
    result = _rank(rows([100]), related=[dict(PRESSURE, table_name="B", statistic=statistic)])
    label = "pressure_" + statistic
    assert result.load_maximum.tolist() == [100]
    assert result[label].iloc[0] is None
    assert result.attrs["unknown_statistics"] == [
        {"column": label, "StartTime": START0,
         "reason": "no pressure {} statistic for this event".format(statistic)}]


def test_empty_governing_table_without_its_statistic_has_no_events():
    data = rows([1]).iloc[:0].drop(columns="maximum")
    assert _rank(data).empty
