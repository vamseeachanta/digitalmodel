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
