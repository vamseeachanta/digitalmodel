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

import io
import math
import os
import re
import warnings
from decimal import Decimal
from fractions import Fraction
from typing import IO, Optional, Sequence, Union

import numpy as np
import pandas as pd

from .rbi_screening import (
    RBIParameters,
    check_risk_band_edges,
    cof_category,
    exact_category,
    exact_edges,
    exact_value,
    risk_band,
)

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
    values = exact_edges("condition_edges", edges)
    if (
        len(values) != 4
        or any(not 0 <= edge <= 9 for edge in values)
        or any(a <= b for a, b in zip(values, values[1:]))
    ):
        raise ValueError(
            "condition_edges must be four finite, strictly descending values "
            f"in [0, 9], got {edges!r}"
        )
    return values


def _exact_amount(name: str, value: object) -> Fraction:
    """Exact non-negative quantity, with no float or Decimal-context rounding.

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
    """Reject missing or non-scalar labels before conversion to text."""
    seen = set()
    while isinstance(value, np.ndarray) and value.ndim == 0:
        # An object array can hold itself instead of a scalar.
        if id(value) in seen or np.ma.is_masked(value):
            return True
        seen.add(id(value))
        value = value[()]
    if isinstance(value, (str, bytes)):
        return not value.strip()
    if isinstance(value, Decimal):
        return value.is_nan()
    return not pd.api.types.is_scalar(value) or bool(pd.isna(value))


def condition_pof_category(
    rating: float, edges: Sequence[float] = DEFAULT_CONDITION_EDGES
) -> int:
    """PoF category 1-5 from a 0-9 condition rating (9 best).

    ``edges`` are four finite, strictly descending values in [0, 9]; rating
    >= edges[i] gives category i + 1, below the last edge 5. Fractional
    ratings (an averaged rating such as 6.5) are accepted on purpose, though
    NBI codes themselves are whole numbers.
    The comparison uses the exact supplied rating and edges.
    """
    edges = check_condition_edges(edges)
    value = _exact_in_scale("condition_rating", rating)
    for i, edge in enumerate(edges):
        if value >= edge:
            return i + 1
    return len(edges) + 1


def _edge_steps(name: str, value: object, edges: Sequence[float]) -> int:
    """Number of ascending ``edges`` that ``value`` reaches (>=)."""
    cutoffs = exact_edges(f"{name} edges", edges)
    if not cutoffs:
        return 0
    if any(edge < 0 for edge in cutoffs) or any(a >= b for a, b in zip(cutoffs, cutoffs[1:])):
        raise ValueError(f"{name} edges must be nonnegative and strictly ascending")
    measured = _exact_amount(name, value)
    return sum(measured >= edge for edge in cutoffs)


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
    cat = exact_category("pof_category", base)
    cat += _edge_steps("age_yr", age_yr, age_edges)
    cat -= _edge_steps("effective_inspections", effective_inspections, inspection_edges)
    return min(5, max(1, cat))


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

    ``source`` is read whole as UTF-8 text. Empty lines and lines of only
    spaces or tabs are skipped, leading ones included; any other record is kept, so one holding only a quoted
    empty or blank field (``""``) is refused as a blank ``asset_id``. CSV
    line numbers in messages count the header as line 1 and do not count
    skipped empty lines. A NUL character anywhere is refused (pandas would
    cut the field at it and keep the rest).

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
    if hasattr(source, "read"):
        text = source.read()
    else:
        with open(source, encoding="utf-8", newline="") as handle:
            text = handle.read()
    if isinstance(text, bytes):
        text = text.decode("utf-8")
    if not isinstance(text, str):
        raise TypeError(f"source.read() must return text, got {type(text).__name__}")
    # The C parser cuts a field at a NUL ("7\x00bad" reads as "7"). It is
    # kept (not the Python parser) because it refuses a record with more
    # fields than the header ("Expected 7 fields in line 3, saw 8"), even
    # when the surplus field is empty, which the Python parser drops.
    if "\x00" in text:
        line = text.count("\n", 0, text.index("\x00")) + 1
        raise ValueError(f"asset register has a NUL character on line {line}")
    # index_col=False: a row longer than the header must not shift columns
    # (pandas would take the first column as the index). pandas then drops the
    # extra fields with only a ParserWarning, so refuse instead of losing data.
    with warnings.catch_warnings():
        warnings.simplefilter("error", pd.errors.ParserWarning)
        try:
            raw = pd.read_csv(
                io.StringIO(text), dtype=str, keep_default_na=False, index_col=False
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
    df = raw.apply(lambda col: col.str.strip())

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
    budget share one (caller-chosen) currency unit. Exact fractions preserve
    integers and Decimals and use each float's shortest decimal in its own
    type, independent of the caller's Decimal context. Risk band edges must
    be three finite, strictly ascending values.

    Non-empty ``age_edges`` / ``inspection_edges`` also need column
    ``age_yr`` / ``effective_inspections`` and step ``pof_category`` as in
    :func:`adjusted_pof_category`; the defaults leave the result unchanged.
    """
    if not isinstance(register_df, pd.DataFrame):
        raise TypeError("register_df must be a pandas DataFrame")
    needed = list(REQUIRED_COLUMNS)
    # Read the edges before len(): len() of a DataFrame counts its rows, so an
    # empty four-column threshold table would otherwise pass as "no edges".
    needed += ["age_yr"] if exact_edges("age_yr edges", age_edges) else []
    needed += (
        ["effective_inspections"]
        if exact_edges("effective_inspections edges", inspection_edges)
        else []
    )
    missing = [c for c in needed if c not in register_df.columns]
    if missing:
        raise ValueError(f"asset register is missing columns {missing}")
    repeated = [c for c in needed if list(register_df.columns).count(c) > 1]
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
    cols = {c: register_df[c] for c in needed}
    for pos in range(len(register_df)):
        rec = {c: col.iloc[pos] for c, col in cols.items()}
        # Check identity before str(): str(nan) is "nan", a real-looking ID.
        if _missing_text(rec["asset_id"]):
            label = register_df.index[pos]
            raise ValueError(f"row {pos} by position, index row {label!r}: asset_id is missing")
        # Keep the ID as given: trimming would merge "A" and " A ".
        asset = str(rec["asset_id"])
        if _missing_text(rec["asset_class"]):
            raise ValueError(f"asset {asset!r}: asset_class is missing")
        try:
            rating = _exact_in_scale("condition_rating", rec["condition_rating"])
            pof = adjusted_pof_category(
                condition_pof_category(rec["condition_rating"], condition_edges),
                age_yr=rec.get("age_yr"),
                age_edges=age_edges,
                effective_inspections=rec.get("effective_inspections"),
                inspection_edges=inspection_edges,
            )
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
    # Extract classes before pandas can round mixed integers or overflow
    # while inferring a float column. Keep the original column order.
    classes = pd.Series([row.pop("asset_class") for row in rows], dtype=object)
    out = pd.DataFrame(rows).drop(columns="_rating")
    out.insert(1, "asset_class", classes)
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
