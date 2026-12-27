"""Refuse NaN and out-of-range numeric inputs, naming the input and its range (#5364)."""

import math

import numpy as np

#: rule -> (test, description of the valid range)
_RULES = {
    "finite": (lambda v: True, "finite"),
    "positive": (lambda v: v > 0, "finite and > 0"),
    "nonnegative": (lambda v: v >= 0, "finite and >= 0"),
    "fraction": (lambda v: 0 < v <= 1, "in (0, 1]"),
    "count": (lambda v: v >= 1 and float(v).is_integer(), "a whole number >= 1"),
}


def require_scalars(**inputs) -> None:
    """Apply the numeric rules to required real scalar fields before arithmetic."""
    for name, (value, _) in inputs.items():
        if (isinstance(value, (bool, np.timedelta64))
                or not isinstance(value, (int, float, np.integer, np.floating))):
            raise ValueError(f"{name} must be a real number")
    require_inputs(**inputs)


def require_inputs(**inputs) -> None:
    """Raise ``ValueError`` for the first input outside its rule.

    Each keyword is ``name=(value, rule)``. ``rule`` is one of ``finite``,
    ``positive``, ``nonnegative``, ``fraction`` or ``count``; a sequence value
    is checked element by element. A ``None`` value is skipped, for optional
    inputs.
    """
    for name, (value, rule) in inputs.items():
        if value is None:
            continue
        test, valid = _RULES[rule]
        values = np.asarray(value, dtype=float).ravel()
        for item in values:
            if not math.isfinite(item) or not test(item):
                shown = value if values.size == 1 else f"an element {item}"
                raise ValueError(f"{name} must be {valid}, got {shown}")
