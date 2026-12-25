"""Shared physical input checks."""

import math

import numpy as np

from digitalmodel.common import validate


def number(name: str, value: object) -> float:
    """Return a float from a real scalar; refuse every other input with ValueError.

    Delegates to :func:`digitalmodel.common.validate.real`, which accepts
    Python and NumPy integers and floats, Decimal, Fraction and a 0-d numeric
    array, and refuses booleans (also ``np.array(True)``), complex values,
    text, None, dates, masked values and arrays. Its TypeError is re-raised
    as ValueError so every towing check fails the same way (#6920).
    """
    if isinstance(value, (bool, np.bool_)):
        raise ValueError(f"{name} must be a number, not a boolean")
    return _as_value_error(validate.real, name, value)


def _as_value_error(check, name: str, value: object) -> float:
    try:
        return check(name, value)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc


def vector(name: str, value: object) -> tuple[float, float]:
    """Return two finite float components; refuse any other shape or entry."""
    if isinstance(value, (str, bytes)):
        raise ValueError(f"{name} must have two finite components, got {value!r}")
    try:
        x, y = value
    except (TypeError, ValueError) as exc:
        raise ValueError(f"{name} must have two finite components") from exc
    return (
        _as_value_error(validate.finite, f"{name}[0]", x),
        _as_value_error(validate.finite, f"{name}[1]", y),
    )


def positive(**values: float) -> None:
    for name, value in values.items():
        value = number(name, value)
        if not math.isfinite(value) or value <= 0:
            raise ValueError(f"{name} must be finite and positive")


def nonnegative(**values: float) -> None:
    for name, value in values.items():
        value = number(name, value)
        if not math.isfinite(value) or value < 0:
            raise ValueError(f"{name} must be finite and nonnegative")


def efficiency(value: object) -> float:
    """Return a towing efficiency in (0, 1]; NaN and booleans are refused."""
    value = number("efficiency", value)
    if not 0 < value <= 1:
        raise ValueError("efficiency must be in (0, 1]")
    return value
