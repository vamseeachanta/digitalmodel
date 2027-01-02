"""Input checks shared by the naval-architecture helpers (#4979)."""

from __future__ import annotations

import math
from numbers import Real


def finite_real(value: object) -> bool:
    """Accept real measurements, excluding Python and NumPy booleans."""
    return isinstance(value, Real) and not isinstance(value, bool) and math.isfinite(value)


def finite(**values: float) -> None:
    """Raise ValueError naming the first value that is NaN or infinite."""
    for name, value in values.items():
        if not finite_real(value):
            raise ValueError(f"{name} must be finite, got {value}")


def positive(**values: float) -> None:
    """Raise ValueError naming the first value that is not finite and > 0."""
    for name, value in values.items():
        if not (finite_real(value) and value > 0.0):
            raise ValueError(f"{name} must be finite and > 0, got {value}")


def non_negative(**values: float) -> None:
    """Raise ValueError naming the first value that is not finite and >= 0."""
    for name, value in values.items():
        if not (finite_real(value) and value >= 0.0):
            raise ValueError(f"{name} must be finite and >= 0, got {value}")


_SALT_LABELS = frozenset({"saltwater", "seawater", "salt", "sea", "sw"})
_FRESH_LABELS = frozenset({"freshwater", "fresh", "fw"})


def water_kind(water: object) -> str:
    """Return "saltwater" or "freshwater" for a water label (#6055).

    Case, spaces, hyphens and underscores are ignored, so "Sea Water" and
    "SALTWATER" both mean salt water. Any other label raises ValueError
    rather than silently falling back to fresh water.
    """
    if isinstance(water, str):
        key = "".join(water.lower().split()).replace("-", "").replace("_", "")
        if key in _SALT_LABELS:
            return "saltwater"
        if key in _FRESH_LABELS:
            return "freshwater"
    raise ValueError(
        f"water must be one of {sorted(_SALT_LABELS | _FRESH_LABELS)} "
        f"(case-insensitive), got {water!r}"
    )
