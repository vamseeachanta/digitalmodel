# ABOUTME: Cross-asset RBI backlog prioritizer — condition rating -> PoF, CoF
# ABOUTME: class, statutory-overdue flag and a budget-constrained work queue.
"""Cross-asset risk-ranked inspection and maintenance backlog (#5827).

Mixed asset classes (bridge, pipeline, vessel, turbine, utility) share the
5x5 matrix of :mod:`digitalmodel.asset_integrity.rbi_screening`:

* **PoF category 1-5** from a 0-9 condition rating on the FHWA NBI scale
  (9 excellent ... 0 failed). Default mapping (practice parameter, not an
  NBI rule): >= 7 -> 1, 6 -> 2, 5 -> 3, 4 -> 4, <= 3 -> 5.
* **CoF category 1-5** from the operator consequence class A-E or 1-5.
* **Statutory overdue** when ``years_since_inspection`` exceeds
  ``statutory_interval_yr``.

Rank: overdue first, risk score desc, condition rating asc. The budget queue
funds greedily in rank order, skipping rows that no longer fit (screening
queue, not an optimiser).
"""

from __future__ import annotations

import math
from typing import Optional, Sequence

import pandas as pd

from digitalmodel.common import validate as _v

from .rbi_screening import RBIParameters, cof_category, risk_band

REQUIRED_COLUMNS: tuple[str, ...] = (
    "asset_id", "asset_class", "condition_rating", "consequence_class",
    "years_since_inspection", "statutory_interval_yr", "est_cost",
)

# Descending edges on the 0-9 NBI condition scale -> PoF category 1-5.
DEFAULT_CONDITION_EDGES: tuple[float, float, float, float] = (7.0, 6.0, 5.0, 4.0)


def condition_pof_category(
    rating: float, edges: Sequence[float] = DEFAULT_CONDITION_EDGES
) -> int:
    """PoF category 1-5 from a 0-9 condition rating (9 best)."""
    value = _v.in_range("condition_rating", rating, 0.0, 9.0)
    for i, edge in enumerate(edges):
        if value >= edge:
            return i + 1
    return len(edges) + 1


def prioritize_backlog(
    register_df: pd.DataFrame,
    *,
    budget: Optional[float] = None,
    condition_edges: Sequence[float] = DEFAULT_CONDITION_EDGES,
    params: RBIParameters = RBIParameters(),
) -> pd.DataFrame:
    """Risk-ranked backlog with overdue flags and a budget-constrained queue.

    ``register_df`` needs :data:`REQUIRED_COLUMNS`. Raises ValueError naming
    missing columns, or naming the asset of a row with a NaN, infinite or
    out-of-range value. ``budget=None`` funds every row; costs and budget
    share one (caller-chosen) currency unit.
    """
    missing = [c for c in REQUIRED_COLUMNS if c not in register_df.columns]
    if missing:
        raise ValueError(f"asset register is missing columns {missing}")
    if register_df.empty:
        raise ValueError("asset register has no rows")
    cap = math.inf if budget is None else _v.non_negative("budget", budget)

    rows = []
    for _, rec in register_df.iterrows():
        asset = str(rec["asset_id"])
        try:
            pof = condition_pof_category(rec["condition_rating"], condition_edges)
            cof, cof_cls = cof_category(rec["consequence_class"])
            since = _v.non_negative("years_since_inspection", rec["years_since_inspection"])
            interval = _v.positive("statutory_interval_yr", rec["statutory_interval_yr"])
            cost = _v.non_negative("est_cost", rec["est_cost"])
        except (TypeError, ValueError) as exc:
            raise ValueError(f"asset {asset!r}: {exc}") from exc
        score, band = risk_band(pof, cof, params)
        rows.append(
            {
                "asset_id": asset,
                "asset_class": rec["asset_class"],
                "condition_rating": float(rec["condition_rating"]),
                "pof_category": pof,
                "cof_category": cof,
                "cof_class": cof_cls,
                "risk_score": score,
                "risk_band": band,
                "statutory_overdue": since > interval,
                "years_overdue": max(0.0, since - interval),
                "est_cost": cost,
            }
        )

    out = (
        pd.DataFrame(rows)
        .sort_values(
            ["statutory_overdue", "risk_score", "condition_rating"],
            ascending=[False, False, True],
            kind="mergesort",
        )
        .reset_index(drop=True)
    )
    spent, funded, cumulative = 0.0, [], []
    for cost in out["est_cost"]:
        fits = spent + cost <= cap
        spent += cost if fits else 0.0
        funded.append(fits)
        cumulative.append(spent)
    out["funded"] = funded
    out["cumulative_funded_cost"] = cumulative
    out.insert(0, "rank", range(1, len(out) + 1))
    return out
