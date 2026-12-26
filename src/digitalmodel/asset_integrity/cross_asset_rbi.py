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
:func:`adjusted_pof_category` steps the PoF category for age and inspection
history (#5947). The edges are caller-supplied: no published public rule is
embedded, so the defaults (no edges) leave every result unchanged.
"""

from __future__ import annotations

import math
import os
import re
import warnings
from decimal import (
    Context,
    Decimal,
    DivisionByZero,
    InvalidOperation,
    Overflow,
    ROUND_HALF_EVEN,
    localcontext,
)
from typing import IO, Optional, Sequence, Union

import numpy as np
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

# Optional columns, parsed as numbers by load_asset_register when present and
# required by prioritize_backlog when their edges are given.
OPTIONAL_NUMERIC_COLUMNS: tuple[str, ...] = ("age_yr", "effective_inspections")

# Descending edges on the 0-9 NBI condition scale -> PoF category 1-5.
DEFAULT_CONDITION_EDGES: tuple[float, float, float, float] = (7.0, 6.0, 5.0, 4.0)


def _checked_condition_edges(edges: Sequence[float]) -> tuple[float, ...]:
    """Four finite edges in [0, 9], strictly descending, or ValueError.

    Empty edges mapped every rating, even 0 (failed), to PoF 1; short or
    ascending edges gave some ratings too low a PoF category, so a bad value
    would hide high risk.
    """
    if isinstance(edges, (str, bytes)):
        raise TypeError(f"condition_edges must be a sequence of numbers, got {edges!r}")
    arr = _v.finite_values("condition_edges", list(edges))
    if arr.shape != (4,):
        raise ValueError(f"condition_edges must hold 4 edges, got {list(edges)!r}")
    if np.any((arr < 0.0) | (arr > 9.0)):
        raise ValueError(f"condition_edges must lie in [0, 9], got {list(edges)!r}")
    if np.any(np.diff(arr) >= 0):
        raise ValueError(f"condition_edges must be strictly descending, got {list(edges)!r}")
    return tuple(float(e) for e in arr)


def condition_pof_category(
    rating: float, edges: Sequence[float] = DEFAULT_CONDITION_EDGES
) -> int:
    """PoF category 1-5 from a 0-9 condition rating (9 best).

    ``edges`` are four finite, strictly descending values in [0, 9]; rating
    >= edges[i] gives category i + 1, below the last edge 5. Fractional
    ratings (an averaged rating such as 6.5) are accepted on purpose, though
    NBI codes themselves are whole numbers.
    """
    checked = _checked_condition_edges(edges)
    value = _v.in_range("condition_rating", rating, 0.0, 9.0)
    for i, edge in enumerate(checked):
        if value >= edge:
            return i + 1
    return len(checked) + 1


def _has_edges(name: str, edges: Sequence[float]) -> bool:
    if isinstance(edges, (str, bytes)):
        raise ValueError(f"{name} edges must be a sequence of numbers, got text")
    try:
        return len(edges) > 0
    except TypeError as exc:
        raise ValueError(f"{name} edges must be a sequence of numbers") from exc


def _edge_steps(name: str, value: object, edges: Sequence[float]) -> int:
    """Number of ascending ``edges`` that ``value`` reaches (>=)."""
    if not _has_edges(name, edges):
        return 0
    arr = _v.non_negative_values(f"{name} edges", list(edges))
    if arr.ndim != 1:
        raise ValueError(f"{name} edges must be one-dimensional")
    if np.any(np.diff(arr) <= 0):
        raise ValueError(f"{name} edges must be strictly ascending, got {list(edges)}")
    return int(np.sum(_v.non_negative(name, value) >= arr))


def adjusted_pof_category(
    base: int,
    *,
    age_yr: Optional[float] = None,
    age_edges: Sequence[float] = (),
    effective_inspections: Optional[float] = None,
    inspection_edges: Sequence[float] = (),
) -> int:
    """PoF category 1-5 stepped for age and inspection history.

    Up one category for each of ``age_edges`` (years, ascending) that
    ``age_yr`` reaches; down one for each of ``inspection_edges`` (ascending)
    that ``effective_inspections`` (count of effective past inspections, real
    >= 0) reaches; result clamped to 1-5. The edges come from the operator's
    RBI procedure: none are embedded. An input is needed only when its edges
    are non-empty; it must then be real, finite and >= 0 (booleans, NaN,
    None, text, complex and time values refused). ``base`` must be a whole
    number 1-5; edges must be non-negative and strictly ascending.
    """
    cat = _v.in_range("pof_category", base, 1.0, 5.0)
    if not cat.is_integer():
        raise ValueError(f"pof_category must be a whole number 1-5, got {base!r}")
    cat += _edge_steps("age_yr", age_yr, age_edges)
    cat -= _edge_steps("effective_inspections", effective_inspections, inspection_edges)
    return int(min(5.0, max(1.0, cat)))


# read_csv's name for the Nth exact repeat of a header name X: "X.N".
_MANGLED = re.compile(r"(.+)\.(\d+)", re.DOTALL)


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
    equal after the strip are refused, exact repeats included. pandas renames
    an exact repeat ``X`` to ``X.1``, so a header holding both ``X`` and
    ``X.N`` (N a whole number) is refused as a duplicate, even when ``X.N``
    was written in the file. Every cell is read as text, so ``asset_id``
    "007" keeps its zeros.

    Refused with ValueError naming the asset: a blank or duplicate
    ``asset_id``; a :data:`NUMERIC_COLUMNS` cell that is blank, not a number,
    NaN or infinite (``float`` syntax, so "1,5" and "True" are refused); a
    ``consequence_class`` other than A-E (any case) or 1-5. Digit classes are
    returned as int, letters upper-case. Range checks (rating 0-9, costs and
    intervals) stay in :func:`prioritize_backlog`. The
    :data:`OPTIONAL_NUMERIC_COLUMNS`, when present, are parsed the same way.
    A missing column, a row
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
            # The C parser silently truncates a field at an embedded NUL.
            raw = pd.read_csv(
                source, dtype=str, keep_default_na=False, index_col=False, engine="python"
            )
        except pd.errors.ParserWarning as exc:
            raise ValueError(
                "asset register has a row with more fields than the header"
            ) from exc
    raw.columns = [str(c).strip() for c in raw.columns]
    # "asset_id" and "asset_id " are distinct to read_csv but equal after the
    # strip; to_dict would keep only the last and hide the first's cells.
    # An exact repeat is renamed by read_csv before the strip ("est_cost" ->
    # "est_cost.1"), and its cells would skip every check; refuse it too.
    names = list(raw.columns)
    dup = {c for c in names if names.count(c) > 1}
    dup |= {
        base
        for c in names
        if (m := _MANGLED.fullmatch(c)) and (base := m.group(1).strip()) in names
    }
    dup = sorted(dup)
    if dup:
        raise ValueError(f"asset register has duplicate columns {dup}")
    missing = [c for c in REQUIRED_COLUMNS if c not in raw.columns]
    if missing:
        raise ValueError(f"asset register is missing columns {missing}")
    if raw.empty:
        raise ValueError("asset register has no rows")
    df = raw.fillna("").apply(lambda col: col.str.strip())

    seen: set[str] = set()
    classes: list[Union[int, str]] = []
    optional = [c for c in OPTIONAL_NUMERIC_COLUMNS if c in df.columns]
    numbers: dict[str, list[float]] = {c: [] for c in (*NUMERIC_COLUMNS, *optional)}
    for line, rec in enumerate(df.to_dict("records"), start=2):
        asset = rec["asset_id"]
        if not asset:
            raise ValueError(f"CSV line {line}: asset_id is blank")
        if asset in seen:
            raise ValueError(f"duplicate asset_id {asset!r} at CSV line {line}")
        seen.add(asset)
        for column in numbers:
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


def _missing_text(value: object) -> bool:
    """True for None, NaN, pd.NA, NaT or blank text in a scalar cell."""
    if isinstance(value, str):
        return not value.strip()
    try:
        return bool(pd.isna(value))
    except (TypeError, ValueError):  # array-like cell: not a scalar label
        return False


# Every float's shortest repr has at most 17 digits between 10**308 and
# 10**-324, so a sum of floats spans fewer than 700 digits: 800 digits keep the
# budget sums exact whatever decimal context the caller has set.
_SUM_CONTEXT = Context(
    prec=800,
    rounding=ROUND_HALF_EVEN,
    Emin=-999999,
    Emax=999999,
    traps=[InvalidOperation, DivisionByZero, Overflow],
    flags=[],
)


def _exact(value: float) -> Decimal:
    """Decimal value of a float's shortest repr: 1.1 -> Decimal('1.1')."""
    return Decimal(repr(float(value)))


def prioritize_backlog(
    register_df: pd.DataFrame,
    *,
    budget: Optional[float] = None,
    condition_edges: Sequence[float] = DEFAULT_CONDITION_EDGES,
    params: RBIParameters = RBIParameters(),
    age_edges: Sequence[float] = (),
    inspection_edges: Sequence[float] = (),
) -> pd.DataFrame:
    """Risk-ranked backlog with overdue flags and a budget-constrained queue.

    ``register_df`` needs :data:`REQUIRED_COLUMNS`. Raises ValueError naming
    missing columns, or naming the asset of a row with a NaN, infinite or
    out-of-range value; a missing (None, NaN, NA or blank) ``asset_id`` is
    refused naming the row index, a missing ``asset_class`` naming the
    asset. ``consequence_class`` must be A-E or a finite whole number 1-5
    (not a bool). ``condition_edges`` must be four finite, strictly
    descending edges in [0, 9]. ``budget=None`` funds every row; costs and
    budget share one (caller-chosen) currency unit. The budget test sums the
    decimal values of the costs (shortest float repr), so costs 1.1 and 2.2
    exactly fit a budget of 3.3; the sums are exact (an 800-digit local
    decimal context) whatever decimal context the caller has set.

    Non-empty ``age_edges`` / ``inspection_edges`` also need column
    ``age_yr`` / ``effective_inspections`` and step ``pof_category`` as in
    :func:`adjusted_pof_category`; the defaults leave the result unchanged.
    """
    if not isinstance(register_df, pd.DataFrame):
        raise ValueError("register_df must be a DataFrame")
    needed = list(REQUIRED_COLUMNS)
    needed += ["age_yr"] if _has_edges("age_yr", age_edges) else []
    needed += ["effective_inspections"] if _has_edges("effective_inspections", inspection_edges) else []
    missing = [c for c in needed if c not in register_df.columns]
    if missing:
        raise ValueError(f"asset register is missing columns {missing}")
    if register_df.empty:
        raise ValueError("asset register has no rows")
    cap = None if budget is None else _exact(_v.non_negative("budget", budget))
    edges = _checked_condition_edges(condition_edges)

    rows = []
    for index, rec in register_df.iterrows():
        if _missing_text(rec["asset_id"]):
            raise ValueError(f"row {index!r}: asset_id is missing, got {rec['asset_id']!r}")
        asset = str(rec["asset_id"])
        if _missing_text(rec["asset_class"]):
            raise ValueError(
                f"asset {asset!r}: asset_class is missing, got {rec['asset_class']!r}"
            )
        try:
            pof = adjusted_pof_category(
                condition_pof_category(rec["condition_rating"], edges),
                age_yr=rec.get("age_yr"),
                age_edges=age_edges,
                effective_inspections=rec.get("effective_inspections"),
                inspection_edges=inspection_edges,
            )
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
    # Exact decimal sums: in floats 1.1 + 2.2 is 3.3000000000000003 > 3.3.
    # A local 800-digit context keeps them exact under any caller context.
    spent, funded, cumulative = Decimal(0), [], []
    with localcontext(_SUM_CONTEXT):
        for cost in out["est_cost"]:
            exact = _exact(cost)
            fits = cap is None or spent + exact <= cap
            spent += exact if fits else Decimal(0)
            funded.append(fits)
            cumulative.append(float(spent))
    out["funded"] = funded
    out["cumulative_funded_cost"] = cumulative
    out.insert(0, "rank", range(1, len(out) + 1))
    return out
