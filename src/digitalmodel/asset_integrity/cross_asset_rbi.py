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
queue, not an optimiser). Cap and running total are exact fractions of the
input amounts (integers and Decimals as given, floats by their shortest
repr), independent of the caller's Decimal context, so a queue that sums
exactly to the budget is funded and a one-unit overrun is not.
Fractional condition ratings (e.g. 6.5) are accepted as operator
interpolations; NBI itself codes whole digits 0-9 (and N, which is rejected).
"""

from __future__ import annotations

from fractions import Fraction
from typing import Optional, Sequence

import numpy as np
import pandas as pd

from digitalmodel.common import validate as _v

from .rbi_screening import RBIParameters, check_risk_band_edges, cof_category, risk_band

REQUIRED_COLUMNS: tuple[str, ...] = (
    "asset_id", "asset_class", "condition_rating", "consequence_class",
    "years_since_inspection", "statutory_interval_yr", "est_cost",
)

# Descending edges on the 0-9 NBI condition scale -> PoF category 1-5.
DEFAULT_CONDITION_EDGES: tuple[float, float, float, float] = (7.0, 6.0, 5.0, 4.0)


def check_condition_edges(edges: object) -> tuple[float, ...]:
    """Four finite, strictly descending edges within the 0-9 scale."""
    try:
        values = tuple(_v.in_range("condition_edges", e, 0.0, 9.0) for e in edges)
    except (TypeError, ValueError) as exc:
        raise ValueError(f"condition_edges: {exc}") from exc
    if len(values) != 4 or any(a <= b for a, b in zip(values, values[1:])):
        raise ValueError(
            "condition_edges must be four finite, strictly descending values "
            f"in [0, 9], got {edges!r}"
        )
    return values


def _exact_amount(name: str, value: object) -> Fraction:
    """Exact non-negative amount, with no float or Decimal-context rounding.

    Integers (Python or NumPy) and Decimals keep their exact value; floats
    use their shortest repr, so 0.1 + 0.2 == 0.3. Fraction arithmetic does
    not depend on the caller's Decimal precision.
    """
    _v.non_negative(name, value)  # type, NaN and infinity checks
    scalar = _v._real_scalar(name, value)
    if isinstance(scalar, (np.floating, float)):
        exact = Fraction(repr(float(scalar)))
    elif isinstance(scalar, np.integer):
        exact = Fraction(int(scalar))
    else:  # int, Decimal, Fraction and other exact Real types
        exact = Fraction(scalar)
    if exact < 0:  # e.g. Decimal("-1e-400") converts to float -0.0
        raise ValueError(f"{name} must be finite and nonnegative, got {value!r}")
    return exact


def _missing_text(value: object) -> bool:
    if value is None or (not isinstance(value, str) and bool(pd.isna(value))):
        return True
    return isinstance(value, str) and not value.strip()


def condition_pof_category(
    rating: float, edges: Sequence[float] = DEFAULT_CONDITION_EDGES
) -> int:
    """PoF category 1-5 from a 0-9 condition rating (9 best)."""
    edges = check_condition_edges(edges)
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
    missing columns, the row of a missing ``asset_id``, or the asset of a row
    with a missing ``asset_class`` or a NaN, infinite or out-of-range value;
    and on malformed ``condition_edges`` or ``params.risk_band_edges``.
    ``budget=None`` funds every row; costs and budget share one
    (caller-chosen) currency unit.
    """
    missing = [c for c in REQUIRED_COLUMNS if c not in register_df.columns]
    if missing:
        raise ValueError(f"asset register is missing columns {missing}")
    if register_df.empty:
        raise ValueError("asset register has no rows")
    cap = None if budget is None else _exact_amount("budget", budget)
    condition_edges = check_condition_edges(condition_edges)
    check_risk_band_edges(params.risk_band_edges)

    rows = []
    # Costs from the column itself: a row Series may upcast int64 to float.
    costs = register_df["est_cost"]
    for pos, (_, rec) in enumerate(register_df.iterrows()):
        # Check identity before str(): str(nan) is "nan", a real-looking ID.
        if _missing_text(rec["asset_id"]):
            raise ValueError(f"row {pos} (index {rec.name!r}): asset_id is missing")
        # Keep the ID as given: trimming would merge "A" and " A ".
        asset = str(rec["asset_id"])
        if _missing_text(rec["asset_class"]):
            raise ValueError(f"asset {asset!r}: asset_class is missing")
        try:
            pof = condition_pof_category(rec["condition_rating"], condition_edges)
            cof, cof_cls = cof_category(rec["consequence_class"])
            since = _v.non_negative("years_since_inspection", rec["years_since_inspection"])
            interval = _v.positive("statutory_interval_yr", rec["statutory_interval_yr"])
            amount = _exact_amount("est_cost", costs.iloc[pos])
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
                "est_cost": float(amount),
                "_amount": amount,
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
    # Exact running total: binary floats give 0.1 + 0.2 > 0.3 and would skip
    # an exact fit; Decimal sums round to the caller's context precision.
    spent, funded, cumulative = Fraction(0), [], []
    for amount in out.pop("_amount"):
        fits = cap is None or spent + amount <= cap
        if fits:
            spent += amount
        funded.append(fits)
        cumulative.append(float(spent))
    out["funded"] = funded
    out["cumulative_funded_cost"] = cumulative
    out.insert(0, "rank", range(1, len(out) + 1))
    return out
