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

import math
from fractions import Fraction
from typing import Optional, Sequence

import numpy as np
import pandas as pd

from .rbi_screening import (
    RBIParameters,
    check_risk_band_edges,
    cof_category,
    exact_value,
    risk_band,
)

REQUIRED_COLUMNS: tuple[str, ...] = (
    "asset_id", "asset_class", "condition_rating", "consequence_class",
    "years_since_inspection", "statutory_interval_yr", "est_cost",
)

# Descending edges on the 0-9 NBI condition scale -> PoF category 1-5.
DEFAULT_CONDITION_EDGES: tuple[float, float, float, float] = (7.0, 6.0, 5.0, 4.0)


def _exact_in_scale(name: str, value: object) -> Fraction:
    """Exact value within the 0-9 condition scale, else ValueError."""
    exact = exact_value(name, value)
    if not 0 <= exact <= 9:
        raise ValueError(f"{name} must be in [0, 9], got {value!r}")
    return exact


def check_condition_edges(edges: object) -> tuple[Fraction, ...]:
    """Four finite, strictly descending edges within the 0-9 scale.

    Returns the exact supplied values, so ``Decimal("4.0000000000000001")``
    stays above a rating of 4 and ``Decimal("9.0000000000000001")`` is
    rejected as off the scale.
    """
    try:
        values = tuple(_exact_in_scale("condition_edges", e) for e in edges)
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
    use their shortest decimal in their own dtype, so 0.1 + 0.2 == 0.3 and
    float32(1000000.10) is 1000000.1. Fraction arithmetic does not depend on
    the caller's Decimal precision.
    """
    exact = exact_value(name, value)
    if exact < 0:  # Decimal("-1e-400") is negative though it floats to -0.0
        raise ValueError(f"{name} must be finite and nonnegative, got {value!r}")
    return exact


def _display_float(value: Fraction) -> float:
    """Float for the display columns; a total beyond the float range is inf."""
    try:
        return float(value)
    except OverflowError:
        return math.inf


def _missing_text(value: object) -> bool:
    # np.ma.masked first: pd.isna() returns it unchanged and it is falsy,
    # while str() turns it into "--". A real string "--" is not masked.
    if np.ma.is_masked(value):
        return True
    # A 0-d ndarray is not a str and pd.isna(np.array("")) is False, so read
    # its scalar first; masked 0-d arrays give np.ma.masked, caught next.
    while isinstance(value, np.ndarray) and value.ndim == 0:
        value = value[()]
    if np.ma.is_masked(value):
        return True
    if value is None or (not isinstance(value, str) and bool(pd.isna(value))):
        return True
    return isinstance(value, str) and not value.strip()


def condition_pof_category(
    rating: float, edges: Sequence[float] = DEFAULT_CONDITION_EDGES
) -> int:
    """PoF category 1-5 from a 0-9 condition rating (9 best).

    Rating and edges are compared exactly, as supplied.
    """
    edges = check_condition_edges(edges)
    value = _exact_in_scale("condition_rating", rating)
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
    repeated = [c for c in REQUIRED_COLUMNS if list(register_df.columns).count(c) > 1]
    if repeated:
        raise ValueError(f"asset register repeats columns {repeated}")
    if register_df.empty:
        raise ValueError("asset register has no rows")
    cap = None if budget is None else _exact_amount("budget", budget)
    condition_edges = check_condition_edges(condition_edges)
    check_risk_band_edges(params.risk_band_edges)

    rows = []
    # Read every value from its own column: iterrows() builds each row as one
    # Series, which upcasts an all-numeric row to float64 and turns the ID
    # 2**53 + 1 into 9007199254740992.0.
    cols = {c: register_df[c] for c in REQUIRED_COLUMNS}
    for pos in range(len(register_df)):
        rec = {c: col.iloc[pos] for c, col in cols.items()}
        # Check identity before str(): str(nan) is "nan", a real-looking ID.
        if _missing_text(rec["asset_id"]):
            label = register_df.index[pos]
            raise ValueError(f"row {pos} (index {label!r}): asset_id is missing")
        # Keep the ID as given: trimming would merge "A" and " A ".
        asset = str(rec["asset_id"])
        if _missing_text(rec["asset_class"]):
            raise ValueError(f"asset {asset!r}: asset_class is missing")
        try:
            rating = _exact_in_scale("condition_rating", rec["condition_rating"])
            pof = condition_pof_category(rec["condition_rating"], condition_edges)
            cof, cof_cls = cof_category(rec["consequence_class"])
            since = exact_value("years_since_inspection", rec["years_since_inspection"])
            if since < 0:
                raise ValueError(
                    "years_since_inspection must be finite and nonnegative, "
                    f"got {rec['years_since_inspection']!r}"
                )
            interval = exact_value("statutory_interval_yr", rec["statutory_interval_yr"])
            if interval <= 0:
                raise ValueError(
                    "statutory_interval_yr must be finite and positive, "
                    f"got {rec['statutory_interval_yr']!r}"
                )
            amount = _exact_amount("est_cost", rec["est_cost"])
        except (TypeError, ValueError) as exc:
            raise ValueError(f"asset {asset!r}: {exc}") from exc
        score, band = risk_band(pof, cof, params)
        rows.append(
            {
                "asset_id": asset,
                "asset_class": rec["asset_class"],
                "condition_rating": float(rating),
                "pof_category": pof,
                "cof_category": cof,
                "cof_class": cof_cls,
                "risk_score": score,
                "risk_band": band,
                # Exact: Decimal("3.0000000000000001") years is overdue on 3.
                "statutory_overdue": since > interval,
                "years_overdue": float(max(Fraction(0), since - interval)),
                "est_cost": _display_float(amount),
                "_rating": rating,
                "_amount": amount,
            }
        )

    # Stable sort on the exact rating: float() ties Decimal("4.0000000000000001")
    # with 4. Python's sort is stable, so equal keys keep register order.
    rows.sort(key=lambda r: (not r["statutory_overdue"], -r["risk_score"], r["_rating"]))
    out = pd.DataFrame(rows).drop(columns="_rating")
    # The class is the caller's value: let pandas infer a dtype and a mixed
    # float/int column becomes float64, merging 2**53 + 1 into 2**53.
    out["asset_class"] = pd.Series([r["asset_class"] for r in rows], dtype=object)
    # Exact running total: binary floats give 0.1 + 0.2 > 0.3 and would skip
    # an exact fit; Decimal sums round to the caller's context precision.
    spent, funded, cumulative = Fraction(0), [], []
    for amount in out.pop("_amount"):
        fits = cap is None or spent + amount <= cap
        if fits:
            spent += amount
        funded.append(fits)
        cumulative.append(_display_float(spent))
    out["funded"] = funded
    out["cumulative_funded_cost"] = cumulative
    out.insert(0, "rank", range(1, len(out) + 1))
    return out
