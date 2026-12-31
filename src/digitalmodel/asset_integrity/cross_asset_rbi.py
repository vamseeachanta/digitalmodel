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

import csv
import io
import math
import os
import re
from decimal import Decimal
from fractions import Fraction
from typing import IO, Optional, Sequence, Union

import numpy as np
import pandas as pd

from digitalmodel.common.validate import finite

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


# Preserve the ban on ambiguous pairs of header names such as X and X.1.
_MANGLED = re.compile(r"(.+)\.(\d+)", re.DOTALL)


def load_asset_register(
    source: Union[str, os.PathLike, IO[str], IO[bytes]],
) -> pd.DataFrame:
    """Read a UTF-8 CSV path or a stream returning text or UTF-8 bytes.

    The header must include :data:`REQUIRED_COLUMNS` in any order. Strip
    surrounding whitespace from names and cells, keeping extra columns and
    IDs such as "007" as text. Reject duplicate names and ambiguous pairs
    such as "X" and "X.1".

    Skip empty lines and lines containing only spaces or tabs. Quoted blanks
    are data. Reject NUL characters and any record wider than the header,
    including an empty trailing field. Record numbers count the header as
    one and omit skipped lines. NUL errors identify the physical line.

    Require at least one asset, unique nonblank IDs, a consequence class
    A-E (case insensitive) or 1-5, and finite float syntax in required and
    present optional numeric columns. Return letter classes in uppercase
    and digit classes as integers. Range checks stay in
    :func:`prioritize_backlog`.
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
    if "\x00" in text:
        line = text.count("\n", 0, text.index("\x00")) + 1
        raise ValueError(f"asset register has a NUL character on line {line}")

    # Parse once. pandas can discard an empty surplus field on the first
    # record without warning, so check every width before building the frame.
    text = text.removeprefix("\ufeff")
    stream = io.StringIO(text, newline="")
    reader = csv.reader(stream, strict=True)
    names: list[str] = []
    rows: list[list[str]] = []
    start = 0
    try:
        for row in reader:
            # Inspect the original record to distinguish spaces from quoted
            # spaces without splitting a multiline quoted field.
            end = stream.tell()
            blank = len(row) <= 1 and not text[start:end].strip(" \t\r\n")
            start = end
            if blank:
                continue
            if not names:
                names = [(name or f"Unnamed: {i}").strip() for i, name in enumerate(row)]
                continue
            if len(row) > len(names):
                raise ValueError(
                    "asset register has a row with more fields than the header. "
                    f"Expected {len(names)} fields in line {len(rows) + 2}, saw {len(row)}"
                )
            # Keep short records so a missing measurement names its asset and column.
            row.extend([""] * (len(names) - len(row)))
            rows.append([cell.strip() for cell in row])
    except csv.Error as exc:
        raise ValueError(f"invalid CSV on line {reader.line_num}: {exc}") from exc

    dup = {c for c in names if names.count(c) > 1}
    dup |= {
        base
        for c in names
        if (m := _MANGLED.fullmatch(c)) and (base := m.group(1).strip()) in names
    }
    dup = sorted(dup)
    if dup:
        raise ValueError(f"asset register has duplicate columns {dup}")
    missing = [c for c in REQUIRED_COLUMNS if c not in names]
    if missing:
        raise ValueError(f"asset register is missing columns {missing}")
    if not rows:
        raise ValueError("asset register has no rows")

    seen: set[str] = set()
    classes: list[Union[int, str]] = []
    optional = [c for c in OPTIONAL_NUMERIC_COLUMNS if c in names]
    numbers: dict[str, list[float]] = {c: [] for c in (*NUMERIC_COLUMNS, *optional)}
    for line, row in enumerate(rows, start=2):
        rec = dict(zip(names, row, strict=True))
        asset = rec["asset_id"]
        if not asset:
            raise ValueError(f"CSV line {line}: asset_id is blank")
        if asset in seen:
            raise ValueError(f"duplicate asset_id {asset!r} at CSV line {line}")
        seen.add(asset)
        for column in numbers:
            try:
                numbers[column].append(finite(column, float(rec[column])))
            except ValueError as exc:
                raise ValueError(
                    f"asset {asset!r}: {column} must be a finite number, got {rec[column]!r}"
                ) from exc
        text = rec["consequence_class"]
        cls: Union[int, str] = int(text) if text.isascii() and text.isdigit() else text.upper()
        try:
            cof_category(cls)
        except ValueError as exc:
            raise ValueError(f"asset {asset!r}: {exc}") from exc
        classes.append(cls)

    df = pd.DataFrame(rows, columns=names)
    for column, values in numbers.items():
        # Keep float64 when its shortest decimal reproduces the CSV. Otherwise
        # preserve the column's decimals for exact rating, time and cost checks.
        exact = []
        for asset, cell, value in zip(df["asset_id"], df[column], values, strict=True):
            try:
                number = Decimal(cell)
            except ArithmeticError as exc:
                raise ValueError(f"asset {asset!r}: invalid {column} {cell!r}") from exc
            if value == 0 and not number.is_zero():
                raise ValueError(f"asset {asset!r}: {column} underflows float64")
            exact.append(number)
        if any(n != Decimal(str(v)) for n, v in zip(exact, values, strict=True)):
            df[column] = pd.Series(exact, index=df.index, dtype=object)
        else:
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
