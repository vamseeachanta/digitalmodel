"""Validate engineering data before Matplotlib can treat text as categories."""

import math
from numbers import Real


def check_series(values, name):
    """Allow gaps, but require at least one numeric measurement."""
    measured = False
    for value in values:
        if not isinstance(value, Real) or isinstance(value, bool):
            raise ValueError(f"{name} requires numeric values")
        measured |= math.isfinite(value)
    if not measured:
        raise ValueError(f"{name} requires at least one finite value")


def check_limit(value):
    if not isinstance(value, Real) or isinstance(value, bool) or not math.isfinite(value):
        raise ValueError("Axhline must be a finite number")
