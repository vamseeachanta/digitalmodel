"""Age and inspection-history inputs to the cross-asset RBI PoF (#5947)."""

import datetime as dt
import io

import numpy as np
import pandas as pd
import pytest

from digitalmodel.asset_integrity.cross_asset_rbi import (
    adjusted_pof_category,
    load_asset_register,
    prioritize_backlog,
)


def _register():
    return pd.DataFrame(
        {
            "asset_id": ["BR-1", "PL-1", "VS-1", "WT-1"],
            "asset_class": ["bridge", "pipeline", "vessel", "turbine"],
            "condition_rating": [4, 7, 6, 3],
            "consequence_class": ["D", "E", "B", "C"],
            "years_since_inspection": [1.0, 3.0, 2.5, 0.5],
            "statutory_interval_yr": [2.0, 2.0, 5.0, 1.0],
            "est_cost": [50.0, 30.0, 10.0, 80.0],
            "age_yr": [45.0, 12.0, 31.0, 8.0],
            "effective_inspections": [0, 3, 1, 4],
        }
    )


@pytest.mark.parametrize(
    "base, age, n_insp, expected",
    [
        (3, 10.0, 0, 3),   # below both age edges, no credit
        (3, 20.0, 0, 4),   # one age edge reached (20 >= 20)
        (3, 40.0, 0, 5),   # both age edges reached
        (5, 40.0, 0, 5),   # capped at 5
        (3, 10.0, 2, 2),   # one inspection edge reached
        (3, 10.0, 5, 1),   # both inspection edges reached
        (1, 10.0, 5, 1),   # floored at 1
        (3, 40.0, 2, 4),   # +2 age, -1 credit
    ],
)
def test_steps_count_edges_reached_and_clamp(base, age, n_insp, expected):
    got = adjusted_pof_category(
        base, age_yr=age, age_edges=(20, 40),
        effective_inspections=n_insp, inspection_edges=(2, 5),
    )
    assert got == expected


def test_no_edges_returns_base_without_inputs():
    assert adjusted_pof_category(4) == 4


@pytest.mark.parametrize(
    "bad",
    [True, np.bool_(False), np.nan, np.inf, -1.0, None, "12", 3 + 0j,
     dt.timedelta(days=1), dt.datetime(2020, 1, 1), np.ma.masked],
)
def test_bad_age_or_count_refused(bad):
    with pytest.raises((TypeError, ValueError)):
        adjusted_pof_category(3, age_yr=bad, age_edges=(20,))
    with pytest.raises((TypeError, ValueError)):
        adjusted_pof_category(3, effective_inspections=bad, inspection_edges=(2,))


@pytest.mark.parametrize("bad", [0, 6, 2.5, True, np.nan, "3", None])
def test_bad_base_refused(bad):
    with pytest.raises((TypeError, ValueError)):
        adjusted_pof_category(bad)


@pytest.mark.parametrize("edges", [(40, 20), (20, 20), (-1,), (np.nan,), (True,), "20"])
def test_edges_must_be_ascending_non_negative_numbers(edges):
    with pytest.raises((TypeError, ValueError)):
        adjusted_pof_category(3, age_yr=10.0, age_edges=edges)


def test_defaults_leave_backlog_unchanged():
    base = _register().drop(columns=["age_yr", "effective_inspections"])
    pd.testing.assert_frame_equal(prioritize_backlog(_register()), prioritize_backlog(base))


def test_age_and_history_reorder_backlog():
    df = _register()
    df["effective_inspections"] = df["effective_inspections"].astype(np.int32)
    out = prioritize_backlog(df, age_edges=(30.0,), inspection_edges=(3,))
    row = out.set_index("asset_id")
    # BR-1: NBI 4 -> 4, age 45 >= 30 -> 5; risk 5 x 4 = 20.
    # VS-1: NBI 6 -> 2, age 31 >= 30 -> 3; risk 3 x 2 = 6.
    # WT-1: NBI 3 -> 5, 4 inspections >= 3 -> 4; risk 4 x 3 = 12.
    # PL-1: NBI 7 -> 1, credit floored at 1; risk 1 x 5 = 5, still overdue.
    assert row.loc["BR-1", "pof_category"] == 5
    assert row.loc["VS-1", "pof_category"] == 3
    assert row.loc["WT-1", "pof_category"] == 4
    assert row.loc["PL-1", "pof_category"] == 1
    assert list(out["asset_id"]) == ["PL-1", "BR-1", "WT-1", "VS-1"]
    assert row.loc["BR-1", "risk_score"] == 20
    assert row.loc["WT-1", "risk_score"] == 12


def test_edges_need_their_column_and_bad_cells_name_the_asset():
    df = _register().drop(columns="age_yr")
    with pytest.raises(ValueError, match=r"missing columns \['age_yr'\]"):
        prioritize_backlog(df, age_edges=(30.0,))
    df = _register()
    df.loc[2, "effective_inspections"] = np.nan
    with pytest.raises(ValueError, match="VS-1"):
        prioritize_backlog(df, inspection_edges=(3,))


def test_csv_parses_optional_columns():
    text = (
        "asset_id,asset_class,condition_rating,consequence_class,"
        "years_since_inspection,statutory_interval_yr,est_cost,age_yr,effective_inspections\n"
        "BR-1,bridge,4,D,1,2,50,45,0\n"
        "WT-1,turbine,3,C,0.5,1,80,8,4\n"
    )
    df = load_asset_register(io.StringIO(text))
    assert df["age_yr"].dtype == np.float64
    out = prioritize_backlog(df, age_edges=(30.0,), inspection_edges=(3,))
    assert list(out["pof_category"]) == [5, 4]
    with pytest.raises(ValueError, match="'WT-1': age_yr"):
        load_asset_register(io.StringIO(text.replace(",8,4", ",nan,4")))


# Second-reader round 2, point 1: iterating a DataFrame yields its column
# labels, so a headerless threshold table granted labels 0, 1, 2, 3 as edges.
def _headerless_edges():
    return pd.read_csv(io.StringIO("3,4,6,8\n"), header=None)


@pytest.mark.parametrize(
    "edges",
    [
        _headerless_edges(),
        pd.DataFrame(columns=[0, 1, 2, 3]),  # all four threshold cells missing
        np.array([[3, 4, 6, 8]]),
        np.array([[3], [4]], dtype=np.int32),
    ],
)
def test_inspection_threshold_table_refused(edges):
    with pytest.raises(ValueError, match="one-dimensional"):
        adjusted_pof_category(5, effective_inspections=2, inspection_edges=edges)
    with pytest.raises(ValueError, match="one-dimensional"):
        adjusted_pof_category(5, age_yr=2, age_edges=edges)


def test_threshold_table_refused_by_backlog_before_ranking():
    reg = pd.DataFrame(
        {
            "asset_id": ["A", "B"],
            "asset_class": ["pipe", "pipe"],
            "condition_rating": [3, 4],
            "consequence_class": ["E", "E"],
            "years_since_inspection": [1.0, 1.0],
            "statutory_interval_yr": [5.0, 5.0],
            "est_cost": [10.0, 10.0],
            "effective_inspections": [2, 0],
        }
    )
    # Valid edges [3, 4, 6, 8]: neither count reaches 3, so PoF 5 x CoF 5 = 25
    # for A and PoF 4 x 5 = 20 for B; a budget of 10 funds A.
    out = prioritize_backlog(reg, budget=10, inspection_edges=[3, 4, 6, 8])
    assert dict(zip(out["asset_id"], out["risk_score"])) == {"A": 25, "B": 20}
    assert list(out.loc[out["funded"], "asset_id"]) == ["A"]
    for edges in (_headerless_edges(), pd.DataFrame(columns=[0, 1, 2, 3])):
        with pytest.raises(ValueError, match="one-dimensional"):
            prioritize_backlog(reg, budget=10, inspection_edges=edges)


def test_one_dimensional_series_and_int32_edges_still_accepted():
    edges = pd.Series([3, 4, 6, 8], dtype="int32")
    assert adjusted_pof_category(5, effective_inspections=np.int32(4), inspection_edges=edges) == 3
    assert adjusted_pof_category(5, effective_inspections=2, inspection_edges=edges) == 5
    with pytest.raises(ValueError):
        adjusted_pof_category(5, effective_inspections=2, inspection_edges=[3, np.nan])
