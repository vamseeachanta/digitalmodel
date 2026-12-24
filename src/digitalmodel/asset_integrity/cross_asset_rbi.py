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

:func:`load_asset_register` reads the register from a CSV file (#5947).
"""

from __future__ import annotations

import math
import os
import warnings
from typing import IO, Optional, Sequence, Union

import pandas as pd

from digitalmodel.common import validate as _v

from .rbi_screening import RBIParameters, cof_category, risk_band

REQUIRED_COLUMNS: tuple[str, ...] = (
    "asset_id", "asset_class", "condition_rating", "consequence_class",
    "years_since_inspection", "statutory_interval_yr", "est_cost",
)

NUMERIC_COLUMNS: tuple[str, ...] = (
    "condition_rating", "years_since_inspection", "statutory_interval_yr",
    "est_cost",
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


def _parse_number(asset: str, column: str, text: str) -> float:
    try:
        value = float(text)
    except ValueError:
        value = math.nan
    if not math.isfinite(value):
        raise ValueError(
            f"asset {asset!r}: {column} must be a finite number, got {text!r}"
        )
    return value


def load_asset_register(
    source: Union[str, os.PathLike, IO[str]],
) -> pd.DataFrame:
    """Read an asset register CSV for :func:`prioritize_backlog`.

    ``source`` is a path or an open text file. The header must hold
    :data:`REQUIRED_COLUMNS` (any order; extra columns kept as text). Header
    names and cells are stripped of surrounding spaces; header names that are
    equal after the strip are refused. Every cell is read as text, so
    ``asset_id`` "007" keeps its zeros.

    Refused with ValueError naming the asset: a blank or duplicate
    ``asset_id``; a :data:`NUMERIC_COLUMNS` cell that is blank, not a number,
    NaN or infinite (``float`` syntax, so "1,5" and "True" are refused); a
    ``consequence_class`` other than A-E (any case) or 1-5. Digit classes are
    returned as int, letters upper-case. Range checks (rating 0-9, costs and
    intervals) stay in :func:`prioritize_backlog`. A missing column, a row
    with more fields than the header, or an empty register is refused; a source that is not a path or file raises
    TypeError.
    """
    if not isinstance(source, (str, os.PathLike)) and not hasattr(source, "read"):
        raise TypeError(
            f"source must be a path or a text file, got {type(source).__name__}"
        )
    # index_col=False: a row longer than the header must not shift columns
    # (pandas would take the first column as the index). pandas then drops the
    # extra fields with only a ParserWarning, so refuse instead of losing data.
    with warnings.catch_warnings():
        warnings.simplefilter("error", pd.errors.ParserWarning)
        try:
            raw = pd.read_csv(
                source, dtype=str, keep_default_na=False, index_col=False
            )
        except pd.errors.ParserWarning as exc:
            raise ValueError(
                "asset register has a row with more fields than the header"
            ) from exc
    raw.columns = [str(c).strip() for c in raw.columns]
    # "asset_id" and "asset_id " are distinct to read_csv but equal after the
    # strip; to_dict would keep only the last and hide the first's cells.
    names = list(raw.columns)
    dup = sorted({c for c in names if names.count(c) > 1})
    if dup:
        raise ValueError(f"asset register has duplicate columns {dup}")
    missing = [c for c in REQUIRED_COLUMNS if c not in raw.columns]
    if missing:
        raise ValueError(f"asset register is missing columns {missing}")
    if raw.empty:
        raise ValueError("asset register has no rows")
    df = raw.apply(lambda col: col.str.strip())

    seen: set[str] = set()
    classes: list[Union[int, str]] = []
    numbers: dict[str, list[float]] = {c: [] for c in NUMERIC_COLUMNS}
    for line, rec in enumerate(df.to_dict("records"), start=2):
        asset = rec["asset_id"]
        if not asset:
            raise ValueError(f"CSV line {line}: asset_id is blank")
        if asset in seen:
            raise ValueError(f"duplicate asset_id {asset!r} at CSV line {line}")
        seen.add(asset)
        for column in NUMERIC_COLUMNS:
            numbers[column].append(_parse_number(asset, column, rec[column]))
        text = rec["consequence_class"]
        cls: Union[int, str] = int(text) if text.isascii() and text.isdigit() else text.upper()
        try:
            cof_category(cls)
        except ValueError as exc:
            raise ValueError(f"asset {asset!r}: {exc}") from exc
        classes.append(cls)

    for column, values in numbers.items():
        df[column] = pd.Series(values, index=df.index, dtype="float64")
    df["consequence_class"] = pd.Series(classes, index=df.index, dtype=object)
    return df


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
