"""Input checks shared by the marine-operations helpers (#5364)."""

from __future__ import annotations

import math


def finite(**values: float) -> None:
    """Raise ValueError naming the first value that is NaN or infinite."""
    for name, value in values.items():
        if not math.isfinite(value):
            raise ValueError(f"{name} must be finite, got {value}")


def positive(**values: float) -> None:
    """Raise ValueError naming the first value that is not finite and > 0."""
    for name, value in values.items():
        if not (math.isfinite(value) and value > 0.0):
            raise ValueError(f"{name} must be finite and > 0, got {value}")


def non_negative(**values: float) -> None:
    """Raise ValueError naming the first value that is not finite and >= 0."""
    for name, value in values.items():
        if not (math.isfinite(value) and value >= 0.0):
            raise ValueError(f"{name} must be finite and >= 0, got {value}")


def fraction(**values: float) -> None:
    """Raise ValueError naming the first value that is not finite and in [0, 1]."""
    for name, value in values.items():
        if not (math.isfinite(value) and 0.0 <= value <= 1.0):
            raise ValueError(f"{name} must be finite and in [0, 1], got {value}")


def finite_all(name: str, values) -> None:
    """Raise ValueError if any element of ``values`` is NaN or infinite."""
    for i, value in enumerate(values):
        if not math.isfinite(value):
            raise ValueError(f"{name}[{i}] must be finite, got {value}")
