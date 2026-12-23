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


# --- after-merge read of #5948 -------------------------------------------


def test_exact_budget_fit_is_funded():
    # PL-1 (overdue) 0.10 first, then BR-1 0.20: 0.10 + 0.20 = 0.30 exactly,
    # but in binary floats 0.1 + 0.2 = 0.30000000000000004 > 0.30.
    df = _register().iloc[:2].assign(est_cost=[0.20, 0.10])
    out = prioritize_backlog(df, budget=0.30)
    assert list(out["asset_id"]) == ["PL-1", "BR-1"]
    assert list(out["funded"]) == [True, True]
    assert out["cumulative_funded_cost"].iloc[-1] == 0.30


def test_one_unit_overrun_is_not_funded():
    # Same queue, cap one cent short: 0.10 + 0.20 = 0.30 > 0.29.
    df = _register().iloc[:2].assign(est_cost=[0.20, 0.10])
    out = prioritize_backlog(df, budget=0.29)
    assert list(out["funded"]) == [True, False]
    assert out["cumulative_funded_cost"].iloc[-1] == 0.10


def test_exact_fit_with_numpy_integer_costs():
    # 30 + 50 + 10 = 90 with WT-1 (80) skipped; cap 90 fits exactly.
    df = _register()
    df["est_cost"] = df["est_cost"].astype(np.int64)
    out = prioritize_backlog(df, budget=np.int64(90))
    assert list(out["funded"]) == [True, True, False, True]
    assert out["cumulative_funded_cost"].iloc[-1] == 90.0


@pytest.mark.parametrize(
    "bad", [1.9, 5.9, 0.5, 0, 6, float("inf"), float("nan"), True, np.float64(2.5), None, "F"]
)
def test_invalid_consequence_class_rejected_with_asset(bad):
    df = _register().astype({"consequence_class": object})
    df.at[0, "consequence_class"] = bad
    with pytest.raises(ValueError, match="BR-1"):
        prioritize_backlog(df)


@pytest.mark.parametrize("good, cof", [(4, 4), (4.0, 4), (np.int32(4), 4), (np.float64(4.0), 4), ("d", 4)])
def test_integral_consequence_class_accepted(good, cof):
    df = _register().astype({"consequence_class": object})
    df.at[0, "consequence_class"] = good
    row = prioritize_backlog(df).set_index("asset_id").loc["BR-1"]
    assert row["cof_category"] == cof
    assert row["risk_score"] == 16  # PoF 4 x CoF 4


@pytest.mark.parametrize(
    "edges",
    [(4, 5, 6, 7), (), (7, 6, 5), (7, 6, 5, 4, 3), (7, 6, 6, 4), (7, 6, 5, float("nan")),
     (7, 6, 5, float("-inf")), (7, 6, 5, True), (10, 6, 5, 4), (7, 6, 5, -1)],
)
def test_malformed_condition_edges_rejected(edges):
    with pytest.raises(ValueError, match="condition_edges"):
        prioritize_backlog(_register(), condition_edges=edges)
    with pytest.raises(ValueError, match="condition_edges"):
        condition_pof_category(4, edges)


@pytest.mark.parametrize(
    "band_edges",
    [(25, 9, 15), (4, 9), (4, 9, 15, 20), (4, 9, 9), (4, float("nan"), 15),
     (4, 9, float("inf")), (True, 9, 15)],
)
def test_malformed_risk_band_edges_rejected(band_edges):
    from digitalmodel.asset_integrity.rbi_screening import RBIParameters

    with pytest.raises(ValueError, match="risk_band_edges"):
        prioritize_backlog(_register(), params=RBIParameters(risk_band_edges=band_edges))


def test_valid_custom_edges_still_rank():
    # Edges (8, 6, 4, 2): BR-1 rating 4 -> PoF 3; x CoF 4 = 12 MEDIUM-HIGH.
    out = prioritize_backlog(_register(), condition_edges=(8, 6, 4, 2))
    row = out.set_index("asset_id").loc["BR-1"]
    assert (row["pof_category"], row["risk_score"], row["risk_band"]) == (3, 12, "MEDIUM-HIGH")
    # NumPy integer edges are accepted too.
    out = prioritize_backlog(_register(), condition_edges=np.array([7, 6, 5, 4], dtype=np.int32))
    assert out.set_index("asset_id").loc["BR-1", "risk_score"] == 16


@pytest.mark.parametrize("missing", [np.nan, None, "", "  ", pd.NA])
def test_missing_asset_id_rejected_with_row(missing):
    df = _register().astype({"asset_id": object})
    df.at[1, "asset_id"] = missing
    with pytest.raises(ValueError, match=r"row 1 .*asset_id"):
        prioritize_backlog(df, budget=30)


@pytest.mark.parametrize("missing", [np.nan, None, ""])
def test_missing_asset_class_rejected_with_asset(missing):
    df = _register().astype({"asset_class": object})
    df.at[1, "asset_class"] = missing
    with pytest.raises(ValueError, match=r"PL-1.*asset_class"):
        prioritize_backlog(df)


def test_fully_missing_id_column_rejected():
    df = _register().assign(asset_id=np.nan)
    with pytest.raises(ValueError, match="asset_id"):
        prioritize_backlog(df)


def test_numeric_asset_id_kept_as_text():
    df = _register().assign(asset_id=[101, 102, 103, np.int64(104)])
    out = prioritize_backlog(df)
    assert set(out["asset_id"]) == {"101", "102", "103", "104"}


def test_nbi_n_code_rejected_and_fractional_rating_banded():
    # NBI "N" (component absent) is not a condition; 6.5 is an operator
    # interpolation: 6.5 < 7 and >= 6 -> PoF 2.
    df = _register().astype({"condition_rating": object})
    df.at[0, "condition_rating"] = "N"
    with pytest.raises(ValueError, match="BR-1"):
        prioritize_backlog(df)
    assert condition_pof_category(6.5) == 2
