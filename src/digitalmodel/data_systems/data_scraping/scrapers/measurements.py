"""Numeric tokens in marine equipment and vessel tables."""

import re

from digitalmodel.common.validate import finite

# Capture the whole token before deciding what its separators mean.
NUMBER = r"[+-]?(?:\d[\d.,]*(?:[ \u00a0\u202f]+\d[\d.,]*)*|[.,]\d+)"


def number(text: str, *, decimal_comma: bool = True) -> float | None:
    """Read one signed, finite decimal token or return None.

    Thousands groups require a nonzero first digit and a consistent comma
    or space separator. When decimal_comma is True, a single ungrouped
    comma is a decimal point, including in 0,750.
    """
    if not isinstance(text, str) or not isinstance(decimal_comma, bool):
        return None
    grouped = re.fullmatch(
        r"[+-]?[1-9]\d{0,2}([, \u00a0\u202f])\d{3}(?:\1\d{3})*(?:\.\d+)?", text
    )
    if grouped:
        text = text.replace(grouped[1], "")
    elif decimal_comma and re.fullmatch(r"[+-]?\d*,\d+", text):
        text = text.replace(",", ".")
    if not re.fullmatch(r"[+-]?(?:\d+(?:\.\d*)?|\.\d+)", text):
        return None
    try:
        return finite("measurement", float(text))
    except ValueError:
        return None
