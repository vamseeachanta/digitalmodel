"""Numeric tokens in marine equipment and vessel tables."""

import math
import re

# Capture the whole token before deciding what its separators mean.
NUMBER = r"[+-]?(?:\d[\d.,]*(?:[ \u00a0\u202f]+\d[\d.,]*)*|[.,]\d+)"


def number(text: str, *, decimal_comma: bool = True) -> float | None:
    """Accept groups of three, or a single decimal comma when the source allows it."""
    if re.fullmatch(r"[+-]?\d{1,3}(?:[,\s]\d{3})+(?:\.\d+)?", text):
        text = re.sub(r"[,\s]", "", text)
    elif decimal_comma and re.fullmatch(r"[+-]?\d*,\d+", text):
        text = text.replace(",", ".")
    if not re.fullmatch(r"[+-]?(?:\d+(?:\.\d*)?|\.\d+)", text):
        return None
    value = float(text)
    return value if math.isfinite(value) else None
