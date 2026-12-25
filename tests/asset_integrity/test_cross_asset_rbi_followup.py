"""Follow-up to #5948 (after-merge read): exact budget fit, missing IDs and
classes, strict consequence class and checked condition edges."""

import math
from decimal import Decimal, Inexact, localcontext

import numpy as np
import pandas as pd
import pytest

from digitalmodel.asset_integrity.cross_asset_rbi import (
    condition_pof_category,
    prioritize_backlog,
)
from digitalmodel.asset_integrity.rbi_screening import cof_category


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


# ------------------------------------------------------- point 1: exact fit
def test_exact_decimal_fit_is_funded():
    # PL-1 (overdue, 1.1) first, then BR-1 2.2: 1.1 + 2.2 = 3.3 fits 3.3
    # exactly. In binary floats the sum is 3.3000000000000003 > 3.3.
    out = prioritize_backlog(_register().iloc[:2].assign(est_cost=[2.2, 1.1]), budget=3.3)
    assert list(out["asset_id"]) == ["PL-1", "BR-1"]
    assert list(out["funded"]) == [True, True]
    assert out["cumulative_funded_cost"].tolist() == [1.1, 3.3]


def test_exact_fit_point_one_plus_point_two():
    out = prioritize_backlog(_register().iloc[:2].assign(est_cost=[0.2, 0.1]), budget=0.3)
    assert list(out["funded"]) == [True, True]
    assert out["cumulative_funded_cost"].iloc[-1] == 0.3


def test_overrun_by_one_unit_is_refused():
    # 1.1 + 2.2 = 3.3 > 3.29 by 0.01: BR-1 is not funded.
    out = prioritize_backlog(_register().iloc[:2].assign(est_cost=[2.2, 1.1]), budget=3.29)
    assert list(out["funded"]) == [True, False]
    assert out["cumulative_funded_cost"].tolist() == [1.1, 1.1]


@pytest.mark.parametrize("budget, n_funded", [(170.0, 4), (169.999, 3), (np.int64(170), 4)])
def test_full_example_budget_edges(budget, n_funded):
    # Rank order PL 30, BR 50, WT 80, VS 10: cumulative 30, 80, 160, 170.
    # At 169.999 VS-1 (10) is skipped: 30 + 50 + 80 = 160.
    out = prioritize_backlog(_register(), budget=budget)
    assert out["funded"].sum() == n_funded



@pytest.mark.parametrize(
    "costs, budget, prec",
    [([4, 12340], 12341, 4), ([0.04, 12345.6], 12345.61, 6), ([4, 12340], 12341, None)],
)
def test_budget_sum_ignores_caller_decimal_context(costs, budget, prec):
    # PL-1 first. 12340 + 4 = 12344 > 12341 and 12345.6 + 0.04 = 12345.64
    # > 12345.61, so BR-1 is refused; at prec 4 or 6 the sum rounds to fit.
    with localcontext() as ctx:
        if prec:
            ctx.prec = prec
        out = prioritize_backlog(_register().iloc[:2].assign(est_cost=costs), budget=budget)
    assert list(out["funded"]) == [True, False]
    assert out["cumulative_funded_cost"].tolist() == [costs[1], costs[1]]


def test_budget_sum_wide_spread_exact_with_inexact_trapped():
    # 1e20 + 1e-9 > 1e20: BR-1 refused, no rounding even at 28 digits.
    with localcontext() as ctx:
        ctx.traps[Inexact] = True
        out = prioritize_backlog(_register().iloc[:2].assign(est_cost=[1e-9, 1e20]), budget=1e20)
    assert list(out["funded"]) == [True, False]
    assert out["cumulative_funded_cost"].tolist() == [1e20, 1e20]

def test_random_two_decimal_pairs_fit_exactly():
    rng = np.random.default_rng(5948)
    for _ in range(500):
        a, b = (int(x) for x in rng.integers(1, 100_000, size=2))
        costs = [a / 100, b / 100]
        budget = float(Decimal(a + b) / 100)
        out = prioritize_backlog(_register().iloc[:2].assign(est_cost=costs), budget=budget)
        assert out["funded"].all(), (costs, budget)


def test_numpy_float32_costs_accepted():
    df = _register()
    df["est_cost"] = df["est_cost"].astype(np.float32)
    out = prioritize_backlog(df, budget=np.float32(100))
    assert list(out["funded"]) == [True, True, False, True]
    assert out["cumulative_funded_cost"].iloc[-1] == 90.0


# ------------------------------------------- point 2: missing ID and class
@pytest.mark.parametrize("missing", [np.nan, None, pd.NA, "", "  "])
def test_missing_asset_id_refused_with_row_index(missing):
    df = _register().astype({"asset_id": object})
    df.at[0, "asset_id"] = missing
    with pytest.raises(ValueError, match=r"row 0: asset_id is missing"):
        prioritize_backlog(df, budget=30)


def test_missing_asset_id_names_non_default_index():
    df = _register().astype({"asset_id": object})
    df.index = [10, 3, 7, 1]
    df.at[7, "asset_id"] = np.nan
    with pytest.raises(ValueError, match=r"row 7: asset_id"):
        prioritize_backlog(df)


@pytest.mark.parametrize("missing", [np.nan, None, pd.NA, ""])
def test_missing_asset_class_refused_with_asset(missing):
    df = _register().astype({"asset_class": object})
    df.at[0, "asset_class"] = missing
    with pytest.raises(ValueError, match=r"BR-1.*asset_class is missing"):
        prioritize_backlog(df)


def test_fully_missing_id_column_refused():
    df = _register()
    df["asset_id"] = np.nan
    with pytest.raises(ValueError, match="asset_id is missing"):
        prioritize_backlog(df)


def test_numpy_integer_asset_id_kept_as_text():
    df = _register()
    df["asset_id"] = np.array([101, 102, 103, 104], dtype=np.int32)
    out = prioritize_backlog(df)
    assert list(out["asset_id"]) == ["102", "101", "104", "103"]


# --------------------------------------- point 3: strict consequence class
@pytest.mark.parametrize("bad", [1.9, 5.9, 4.5, True, False, np.bool_(True)])
def test_non_whole_or_bool_class_refused_with_asset(bad):
    df = _register().astype({"consequence_class": object})
    df.at[0, "consequence_class"] = bad
    with pytest.raises(ValueError, match="BR-1"):
        prioritize_backlog(df)


@pytest.mark.parametrize("bad", [math.inf, -math.inf, np.nan, None, pd.NA])
def test_infinite_or_missing_class_refused_with_asset(bad):
    df = _register().astype({"consequence_class": object})
    df.at[0, "consequence_class"] = bad
    with pytest.raises(ValueError, match="BR-1"):
        prioritize_backlog(df)


@pytest.mark.parametrize(
    "good, cat",
    [(1, 1), (5, 5), (1.0, 1), (2.0, 2), (np.int64(3), 3), (np.int32(4), 4),
     (np.float64(4.0), 4), ("e", 5), (" d ", 4)],
)
def test_whole_class_accepted(good, cat):
    assert cof_category(good)[0] == cat


@pytest.mark.parametrize("bad", [1.9, 4.5, True, np.bool_(False), math.inf, math.nan, 0, 6, "F", ""])
def test_cof_category_refuses_bad_class(bad):
    with pytest.raises((TypeError, ValueError)):
        cof_category(bad)


def test_integer_class_column_keeps_example_score():
    df = _register()
    df["consequence_class"] = np.array([4, 5, 2, 3], dtype=np.int64)
    out = prioritize_backlog(df).set_index("asset_id")
    assert out.loc["BR-1", "risk_score"] == 16  # 4 x 4
    assert out.loc["WT-1", "risk_score"] == 15  # 5 x 3


# ------------------------------------------ point 4: checked condition edges
@pytest.mark.parametrize(
    "edges",
    [(), (7, 6, 5), (7, 6, 5, 4, 3), (4, 5, 6, 7), (7, 6, 6, 4),
     (math.nan, 6, 5, 4), (7, 6, 5, math.inf), (10, 6, 5, 4), (7, 6, 5, -1),
     (True, 6, 5, 4), "7654"],
)
def test_bad_condition_edges_refused(edges):
    with pytest.raises((TypeError, ValueError), match="condition_edges"):
        prioritize_backlog(_register(), condition_edges=edges)
    with pytest.raises((TypeError, ValueError), match="condition_edges"):
        condition_pof_category(5, edges)


def test_valid_custom_edges_accepted():
    edges = (np.int64(8), 6.5, np.float32(5.0), 3)
    assert [condition_pof_category(r, edges) for r in range(10)] == [5, 5, 5, 4, 4, 3, 3, 2, 1, 1]
    assert prioritize_backlog(_register(), condition_edges=np.array([7.0, 6.0, 5.0, 4.0])).shape[0] == 4


def test_default_edges_unchanged():
    assert [condition_pof_category(r) for r in range(10)] == [5, 5, 5, 5, 4, 3, 2, 1, 1, 1]
