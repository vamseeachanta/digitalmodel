"""Cross-asset RBI backlog prioritizer (#5827, first slice)."""

from decimal import Decimal

import numpy as np
import pandas as pd
import pytest

from digitalmodel.asset_integrity.cross_asset_rbi import (
    adjusted_pof_category,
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


_BLANK_ARRAYS = [np.array(""), np.array("  "), np.array(np.nan), np.array(None, dtype=object)]


@pytest.mark.parametrize(
    "missing", [np.nan, None, "", "  ", pd.NA, np.ma.masked, *_BLANK_ARRAYS]
)
def test_missing_asset_id_rejected_with_row(missing):
    df = _register().astype({"asset_id": object})
    df.at[1, "asset_id"] = missing
    with pytest.raises(ValueError, match=r"row 1 .*asset_id"):
        prioritize_backlog(df, budget=30)


@pytest.mark.parametrize(
    "missing", [np.nan, None, "", "  ", pd.NA, np.ma.masked, *_BLANK_ARRAYS]
)
def test_missing_asset_class_rejected_with_asset(missing):
    df = _register().astype({"asset_class": object})
    df.at[1, "asset_class"] = missing
    with pytest.raises(ValueError, match=r"PL-1.*asset_class"):
        prioritize_backlog(df)


def test_masked_fields_rejected_before_funding():
    # np.ma.masked is NumPy's missing-entry sentinel: pd.isna() returns it
    # (falsy) and str() makes it "--", which used to fund at 30 of 30.
    for field, match in (("asset_id", r"row 1 .*asset_id"), ("asset_class", r"PL-1.*asset_class")):
        df = _register().iloc[:2].astype({field: object})
        df.at[1, field] = np.ma.masked
        assert np.ma.is_masked(df[field].iloc[1])
        with pytest.raises(ValueError, match=match):
            prioritize_backlog(df, budget=30)


def test_blank_zero_dim_array_rejected_before_funding():
    # A 0-d ndarray is not a str, and pd.isna(np.array("")) is False, so a
    # blank used to pass: the empty ID or class funded PL-1 at 30 of 30.
    for blank in (np.array(""), np.array("   ")):
        for field, match in (("asset_id", r"row 1 .*asset_id"), ("asset_class", r"PL-1.*asset_class")):
            df = _register().iloc[:2].astype({field: object})
            df.at[1, field] = blank
            assert isinstance(df[field].iloc[1], np.ndarray)
            with pytest.raises(ValueError, match=match):
                prioritize_backlog(df, budget=30)


def test_zero_dim_array_text_kept_as_given():
    df = _register().astype({"asset_id": object, "asset_class": object})
    df.at[1, "asset_id"] = np.array(" A ")
    df.at[2, "asset_id"] = np.array("--")
    df.at[3, "asset_id"] = np.array(101, dtype=np.int32)
    df.at[0, "asset_class"] = np.array("bridge")
    out = prioritize_backlog(df, budget=30)
    assert {" A ", "--", "101", "BR-1"} == set(out["asset_id"])
    row = out.set_index("asset_id").loc[" A "]
    assert (row["est_cost"], bool(row["funded"])) == (30.0, True)
    assert out.set_index("asset_id").loc["BR-1", "asset_class"] == "bridge"


def test_literal_dash_text_is_not_the_masked_sentinel():
    df = _register().astype({"asset_id": object, "asset_class": object})
    df.at[1, "asset_id"] = "--"
    df.at[2, "asset_class"] = "--"
    out = prioritize_backlog(df)
    assert "--" in set(out["asset_id"])
    assert "--" in set(out["asset_class"])


@pytest.mark.parametrize(
    "field",
    ["condition_rating", "consequence_class", "years_since_inspection",
     "statutory_interval_yr", "est_cost"],
)
def test_masked_numeric_field_rejected(field):
    df = _register().astype({field: object})
    df.at[1, field] = np.ma.masked
    with pytest.raises((ValueError, TypeError)):
        prioritize_backlog(df, budget=30)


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


# --- second reader, round 2 ----------------------------------------------


def test_one_cent_overrun_not_funded_at_low_decimal_precision():
    # PL-1 (overdue) 1000.00 first, then BR-1 0.01: 1000.00 + 0.01 = 1000.01
    # > 1000.00. A 5-digit Decimal context rounds 1000.01 to 1000.0.
    from decimal import localcontext

    df = _register().iloc[:2].assign(est_cost=[0.01, 1000.0])
    with localcontext() as ctx:
        ctx.prec = 5
        out = prioritize_backlog(df, budget=1000.0)
    assert list(out["asset_id"]) == ["PL-1", "BR-1"]
    assert list(out["funded"]) == [True, False]
    assert list(out["cumulative_funded_cost"]) == [1000.0, 1000.0]


def test_one_unit_overrun_not_funded_at_default_precision():
    # 1e26 + 1 needs 27 digits, which the default 28-digit context keeps, but
    # 1e26 + 0.01 needs 29: 1e26 + 0.01 > 1e26 must still be unfunded.
    df = _register().iloc[:2].astype({"est_cost": object})
    df["est_cost"] = [Decimal("0.01"), Decimal("1e26")]
    out = prioritize_backlog(df, budget=Decimal("1e26"))
    assert list(out["funded"]) == [True, False]


def test_large_int64_cost_one_over_cap_not_funded():
    # 2**53 + 1 = 9007199254740993 rounds to 2**53 = 9007199254740992 as a
    # float; exactly, the cost exceeds the cap by one unit.
    df = _register().iloc[:1].assign(est_cost=[np.int64(9007199254740993)])
    out = prioritize_backlog(df, budget=np.int64(9007199254740992))
    assert list(out["funded"]) == [False]
    out = prioritize_backlog(df, budget=np.int64(9007199254740993))
    assert list(out["funded"]) == [True]


def test_decimal_cost_one_cent_over_cap_not_funded():
    # 2**47 = 140737488355328; .01 over the cap is below float resolution.
    df = _register().iloc[:1].astype({"est_cost": object})
    df["est_cost"] = [Decimal("140737488355328.01")]
    out = prioritize_backlog(df, budget=Decimal("140737488355328.00"))
    assert list(out["funded"]) == [False]


@pytest.mark.parametrize("bad", [np.nan, None, float("inf"), -1, "5", True])
def test_invalid_cost_rejected_with_asset(bad):
    df = _register().astype({"est_cost": object})
    df.at[0, "est_cost"] = bad
    with pytest.raises(ValueError, match="BR-1"):
        prioritize_backlog(df)


def test_tiny_negative_decimal_budget_rejected():
    with pytest.raises(ValueError, match="budget"):
        prioritize_backlog(_register(), budget=Decimal("-1e-400"))


def test_fully_missing_cost_column_rejected():
    with pytest.raises(ValueError, match="est_cost"):
        prioritize_backlog(_register().assign(est_cost=np.nan))


def test_int32_costs_and_budget():
    df = _register().assign(est_cost=_register()["est_cost"].astype(np.int32))
    out = prioritize_backlog(df, budget=np.int32(90))
    assert list(out["funded"]) == [True, True, False, True]


def test_asset_ids_differing_by_whitespace_kept_distinct():
    # PL-1 " A " (overdue) costs 30 = cap, funded; BR-1 "A" would make
    # 30 + 50 = 80 > 30, unfunded. Trimming would label both rows "A".
    out = prioritize_backlog(_register().iloc[:2].assign(asset_id=["A", " A "]), budget=30)
    assert list(out["asset_id"]) == [" A ", "A"]
    assert list(out["funded"]) == [True, False]


# --- second reader, round 3 ----------------------------------------------


def test_float32_budget_read_in_its_own_dtype():
    # float32 1000000.10 is shortest "1000000.1" in float32, but widened to
    # float64 it reads 1000000.125. 1000000.11 > 1000000.10 by 0.01.
    cap = np.float32("1000000.10")
    df = _register().iloc[:1].astype({"est_cost": object})
    df["est_cost"] = [Decimal("1000000.11")]
    assert list(prioritize_backlog(df, budget=cap)["funded"]) == [False]
    df["est_cost"] = [Decimal("1000000.10")]
    assert list(prioritize_backlog(df, budget=cap)["funded"]) == [True]


@pytest.mark.parametrize("dtype", [np.float32, np.float16])
def test_float32_costs_sum_exactly_to_budget(dtype):
    # PL-1 0.10 then BR-1 0.20 = 0.30. Widened float32 values sum to
    # 0.30000000447034836 > 0.30 and rejected BR-1.
    df = _register().iloc[:2].assign(est_cost=np.array([0.20, 0.10], dtype=dtype))
    out = prioritize_backlog(df, budget=0.30)
    assert list(out["asset_id"]) == ["PL-1", "BR-1"]
    assert list(out["funded"]) == [True, True]


def test_decimal_condition_edge_kept_exact():
    # Rating 4 < 4.0000000000000001 (third edge), >= 2 (fourth): PoF 4.
    # BR-1 then scores 4 x 4 = 16 HIGH; the rounded edge gave 3 x 4 = 12.
    edges = (8, 6, Decimal("4.0000000000000001"), 2)
    assert condition_pof_category(4, edges) == 4
    row = prioritize_backlog(_register(), condition_edges=edges).set_index("asset_id").loc["BR-1"]
    assert (row["pof_category"], row["risk_score"], row["risk_band"]) == (4, 16, "HIGH")


def test_decimal_rating_kept_exact():
    # 3.9999999999999999 < 4, the last default edge: PoF 5, not 4.
    assert condition_pof_category(Decimal("3.9999999999999999")) == 5
    assert condition_pof_category(Decimal("4.0000000000000000")) == 4


def test_float32_condition_edge_read_in_its_own_dtype():
    # float32(0.1) widens to 0.10000000149..., above a rating of 0.1; its
    # shortest float32 decimal is 0.1, which the rating reaches: PoF 4.
    assert condition_pof_category(0.1, (7, 6, 5, np.float32(0.1))) == 4


@pytest.mark.parametrize(
    "edges",
    [("9.0000000000000001", 6, 5, 4), (7, 6, 5, "-1e-400")],
)
def test_condition_edge_just_off_scale_rejected(edges):
    edges = tuple(Decimal(e) if isinstance(e, str) else e for e in edges)
    with pytest.raises(ValueError, match="condition_edges"):
        condition_pof_category(4, edges)


@pytest.mark.parametrize("bad", ["9.0000000000000001", "-1e-400"])
def test_rating_just_off_scale_rejected(bad):
    with pytest.raises(ValueError, match="condition_rating"):
        condition_pof_category(Decimal(bad))


def test_overdue_compared_exactly():
    # BR-1: 2.0000000000000001 years > 2-year interval by 1e-16, so it is
    # overdue; float() reads both as 2.0.
    df = _register().astype({"years_since_inspection": object})
    df.at[0, "years_since_inspection"] = Decimal("2.0000000000000001")
    row = prioritize_backlog(df).set_index("asset_id").loc["BR-1"]
    assert bool(row["statutory_overdue"]) is True


def test_tie_broken_on_exact_rating():
    # Same overdue flag and score (PoF 4 x CoF 4 = 16); rating 4 is worse
    # than 4.0000000000000001, so Y ranks first. float() tied them.
    df = _register().iloc[:2].assign(
        asset_id=["X", "Y"], consequence_class=["D", "D"], years_since_inspection=[1.0, 1.0]
    ).astype({"condition_rating": object})
    df["condition_rating"] = [Decimal("4.0000000000000001"), 4]
    assert list(prioritize_backlog(df)["asset_id"]) == ["Y", "X"]


def test_large_numeric_ids_read_from_their_column():
    # An all-numeric row is upcast to float64 by iterrows(): both IDs read
    # 9007199254740992.0. PL-1 (overdue, 30) fits 30; BR-1 would make 80.
    df = _register().iloc[:2].assign(
        asset_id=[2**53, 2**53 + 1], asset_class=[1, 2], consequence_class=[4, 5]
    )
    out = prioritize_backlog(df, budget=30)
    assert list(out["asset_id"]) == ["9007199254740993", "9007199254740992"]
    assert list(out["funded"]) == [True, False]
    assert list(out["asset_class"]) == [2, 1]


def test_int32_ids_and_classes():
    df = _register().assign(
        asset_id=np.array([1, 2, 3, 4], dtype=np.int32),
        asset_class=np.array([1, 2, 3, 4], dtype=np.int32),
        consequence_class=np.array([4, 5, 2, 3], dtype=np.int32),
    )
    out = prioritize_backlog(df, budget=100)
    assert list(out["asset_id"]) == ["2", "1", "4", "3"]
    assert list(out["funded"]) == [True, True, False, True]


def test_repeated_required_column_rejected():
    df = pd.concat([_register(), _register()[["est_cost"]]], axis=1)
    with pytest.raises(ValueError, match="repeats columns"):
        prioritize_backlog(df)


def test_cumulative_total_beyond_float_range_shown_as_inf():
    # 1e308 + 1e308 = 2e308 exceeds the float maximum (about 1.8e308).
    df = _register().iloc[:2].assign(est_cost=[1e308, 1e308])
    out = prioritize_backlog(df)
    assert list(out["funded"]) == [True, True]
    assert list(out["cumulative_funded_cost"]) == [1e308, float("inf")]


def test_fraction_with_numpy_int_edge_does_not_overflow():
    # 16 <= 1/10**18 multiplies 16 by 10**18 = 1.6e19 > 2**63 - 1 in int64.
    from fractions import Fraction

    from digitalmodel.asset_integrity.rbi_screening import RBIParameters, risk_band

    edge = Fraction(np.int64(1), np.int64(10**18))
    params = RBIParameters(risk_band_edges=(edge, 9, 15))
    assert risk_band(4, 4, params) == (16, "HIGH")
    df = _register().iloc[:1].assign(est_cost=[16])
    assert prioritize_backlog(df, budget=edge)["funded"].tolist() == [False]


@pytest.mark.parametrize("dtype, power", [(np.int64, 62), (np.int32, 30)])
def test_fraction_with_numpy_int_costs_sum_exactly(dtype, power):
    # 2**62 + 2**62 = 2**63 wraps to -2**63 in int64 (2**31 to -2**31 in
    # int32); the cap is 2**power, so only the first row fits.
    from fractions import Fraction

    x = Fraction(dtype(2**power), dtype(1))
    df = _register().iloc[:2].assign(est_cost=[x, x])
    out = prioritize_backlog(df, budget=2**power)
    assert out["funded"].tolist() == [True, False]
    assert out["cumulative_funded_cost"].tolist() == [float(2**power)] * 2


@pytest.mark.parametrize("big", [2**53 + 1, np.int64(2**53 + 1)])
def test_mixed_float_and_int_classes_stay_distinct(big):
    # 2**53 = 9007199254740992 has binary64 spacing 2, so a float64 class
    # column would round 9007199254740993 down to PL-1's neighbour's class.
    df = _register().iloc[:2].copy()
    df["asset_class"] = pd.Series([float(2**53), big], dtype=object)
    assert df.asset_class.nunique() == 2
    out = prioritize_backlog(df, budget=30)
    assert out["asset_id"].tolist() == ["PL-1", "BR-1"]
    assert out["asset_class"].dtype == object
    assert out["asset_class"].nunique() == 2
    first, second = out["asset_class"].tolist()
    assert first == 2**53 + 1 and not isinstance(first, float)
    assert second == 2**53 and isinstance(second, float)
    assert out["funded"].tolist() == [True, False]
    assert out["cumulative_funded_cost"].tolist() == [30.0, 30.0]


@pytest.mark.parametrize("field, match", [("asset_id", "row 1 .*asset_id"),
                                         ("asset_class", "PL-1.*asset_class")])
@pytest.mark.parametrize("missing", [Decimal("sNaN"), [], np.array([""]), b"  "])
def test_invalid_label_cannot_take_budget(field, match, missing):
    df = _register().iloc[:2].astype({field: object})
    df.at[1, field] = missing
    with pytest.raises(ValueError, match=match):
        prioritize_backlog(df, budget=30)


def test_class_outside_float_range_is_preserved():
    df = _register().iloc[:1].astype({"asset_class": object})
    df.at[0, "asset_class"] = 10**400
    assert prioritize_backlog(df).asset_class.tolist() == [10**400]


@pytest.mark.parametrize("edges", [bytes([7, 6, 5, 4]), {7: 0, 6: 0, 5: 0, 4: 0}])
def test_condition_edges_require_ordered_numbers(edges):
    with pytest.raises(ValueError, match="condition_edges"):
        condition_pof_category(4, edges)


def test_inspection_below_edge_does_not_reduce_risk():
    # Hand check using #5947. Below 2 inspections there is no credit.
    # BR scores 4 x 4 = 16, ahead of WT at 5 x 3 = 15. Spending 50 leaves 30 < 80.
    df = _register().iloc[[0, 3]].assign(effective_inspections=[Decimal("1.9999999999999999"), 0])
    out = prioritize_backlog(df, inspection_edges=(2,), budget=80)
    assert out.asset_id.tolist() == ["BR-1", "WT-1"]
    assert out.risk_score.tolist() == [16, 15]
    assert out.funded.tolist() == [True, False]


def test_adjustments_keep_exact_age_edge():
    # Age 20 falls short of the first step, so the base remains 3.
    assert adjusted_pof_category(3, age_yr=20, age_edges=(Decimal("20.0000000000000001"),)) == 3


@pytest.mark.parametrize("options", [
    {"base": Decimal("3.0000000000000001")},
    {"base": 3, "age_yr": Decimal("-1e-400"), "age_edges": (20,)},
    {"base": 3, "effective_inspections": 1, "inspection_edges": (Decimal("-1e-400"),)},
])
def test_adjustments_refuse_exactly_invalid_inputs(options):
    with pytest.raises(ValueError):
        adjusted_pof_category(**options)


def test_missing_register_names_argument():
    with pytest.raises(TypeError, match="register_df"):
        prioritize_backlog(None)


@pytest.mark.timeout(3)
def test_cyclic_array_is_not_an_asset_id():
    value = np.empty((), dtype=object)
    value[()] = value
    df = _register().astype({"asset_id": object})
    df.at[1, "asset_id"] = value
    with pytest.raises(ValueError, match="row 1 .*asset_id"):
        prioritize_backlog(df, budget=30)


@pytest.mark.parametrize("key", ["age_edges", "inspection_edges"])
def test_empty_text_is_not_an_optional_edge_sequence(key):
    with pytest.raises(ValueError, match="edges"):
        adjusted_pof_category(3, **{key: ""})
