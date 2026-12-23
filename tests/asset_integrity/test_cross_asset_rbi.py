"""Cross-asset RBI backlog prioritizer (#5827, first slice)."""

import numpy as np
import pandas as pd
import pytest

from digitalmodel.asset_integrity.cross_asset_rbi import (
    condition_pof_category,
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
        }
    )


@pytest.mark.parametrize(
    "rating, cat", [(9, 1), (7, 1), (6, 2), (5, 3), (4, 4), (3, 5), (0, 5)]
)
def test_nbi_rating_maps_to_pof(rating, cat):
    assert condition_pof_category(rating) == cat


def test_overdue_first_then_risk_and_budget_queue():
    out = prioritize_backlog(_register(), budget=100.0)
    # PL-1 is overdue (3 > 2 yr) so it leads despite risk 1*5 = 5.
    assert list(out["asset_id"]) == ["PL-1", "BR-1", "WT-1", "VS-1"]
    assert list(out["statutory_overdue"]) == [True, False, False, False]
    # Then risk score: BR-1 PoF 4 x CoF 4 = 16 (HIGH) above WT-1 PoF 5 x
    # CoF 3 = 15 (MEDIUM-HIGH) with the default (4, 9, 15) band edges.
    row = out.set_index("asset_id")
    assert row.loc["BR-1", "risk_score"] == 16
    assert row.loc["BR-1", "risk_band"] == "HIGH"
    assert row.loc["WT-1", "risk_score"] == 15
    assert row.loc["WT-1", "risk_band"] == "MEDIUM-HIGH"
    # Greedy fund in rank order: PL-1 30, BR-1 50 (80), WT-1 80 does not
    # fit (160 > 100), VS-1 10 fits (90).
    assert list(out["funded"]) == [True, True, False, True]
    assert out["cumulative_funded_cost"].iloc[-1] == pytest.approx(90.0)


def test_no_budget_funds_everything():
    out = prioritize_backlog(_register())
    assert out["funded"].all()


def test_numpy_int32_columns_accepted():
    df = _register()
    df["condition_rating"] = df["condition_rating"].astype(np.int32)
    df["est_cost"] = df["est_cost"].astype(np.int32)
    out = prioritize_backlog(df, budget=np.int32(100))
    assert out["funded"].sum() == 3


def test_nan_rating_rejected_with_row():
    df = _register()
    df.loc[2, "condition_rating"] = np.nan
    with pytest.raises(ValueError, match="VS-1"):
        prioritize_backlog(df)


def test_missing_column_named():
    with pytest.raises(ValueError, match="statutory_interval_yr"):
        prioritize_backlog(_register().drop(columns="statutory_interval_yr"))


def test_rating_out_of_scale_and_negative_budget_rejected():
    with pytest.raises(ValueError):
        condition_pof_category(10)
    with pytest.raises(ValueError):
        prioritize_backlog(_register(), budget=-1.0)
