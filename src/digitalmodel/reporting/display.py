# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""How a report shows a result value or a verdict to its reader (#5438).

Display only: no verdict is computed here and no calculated number changes.

* A missing result (``None``, NaN) reads :data:`NOT_EVALUATED`; it is never
  shown as an empty cell, ``0``, ``-``, ``nan`` or ``None``.
* A ratio that would round to its limit while the full value lies beyond the
  limit gets more digits (``1.004`` -> ``"1.004"``, not ``"1.00"``), so the
  number shown beside a FAIL never reads as the limit. The digit search uses
  :func:`digitalmodel.common.limits.display_round`.
"""

from __future__ import annotations

import math
from typing import Any, Optional

from digitalmodel.common.limits import display_round

#: Text shown for a result that is missing or was not evaluated.
NOT_EVALUATED = "not evaluated"


def is_missing(value: Any) -> bool:
    """True for ``None`` and for a float NaN (a result that is not there)."""
    if value is None:
        return True
    try:
        return isinstance(value, (int, float)) and not isinstance(value, bool) and math.isnan(value)
    except TypeError:
        return False


def format_ratio(value: Optional[float], digits: int = 3, limit: float = 1.0) -> str:
    """Format a utilisation (or any ratio against ``limit``) for a reader.

    ``None``/NaN reads :data:`NOT_EVALUATED`. Otherwise the value is shown with
    ``digits`` decimals, plus as many more as are needed for a value beyond the
    limit not to read as the limit itself.
    """
    if is_missing(value):
        return NOT_EVALUATED
    value = float(value)
    if not math.isfinite(value):
        return f"{value:.{digits}f}"
    shown = display_round(value, digits, limit)
    n = digits
    while n < 12 and round(value, n) != shown:
        n += 1
    return f"{shown:.{n}f}"


def format_value(value: Any, fmt: str = "g") -> str:
    """Format a result value; a missing value reads :data:`NOT_EVALUATED`."""
    if is_missing(value):
        return NOT_EVALUATED
    return format(value, fmt)


def format_result_table(
    table: Any,
    ratio_columns: tuple = ("max_utilisation",),
    verdict_column: Optional[str] = "is_safe",
    digits: int = 3,
) -> Any:
    """Reader view of a pandas results table, ready for ``to_html``.

    Ratio columns are formatted with :func:`format_ratio`; the boolean
    ``verdict_column`` reads ``PASS``/``FAIL`` (``not evaluated`` when the
    verdict, or a passing row's first ratio, is missing); any other missing
    value reads :data:`NOT_EVALUATED`. The input table is not modified.
    """
    shown = table.astype(object).copy()
    ratios = [c for c in ratio_columns if c in table.columns]
    for column in ratios:
        shown[column] = [format_ratio(v, digits) for v in table[column]]
    if verdict_column is not None and verdict_column in table.columns:
        first = list(table[ratios[0]]) if ratios else [0.0] * len(table)
        shown[verdict_column] = [
            NOT_EVALUATED if is_missing(safe)
            else "FAIL" if not bool(safe)
            else NOT_EVALUATED if is_missing(ratio)
            else "PASS"
            for safe, ratio in zip(table[verdict_column], first)
        ]
    return shown.where(table.notna(), NOT_EVALUATED)


__all__ = [
    "NOT_EVALUATED",
    "format_ratio",
    "format_result_table",
    "format_value",
    "is_missing",
]
