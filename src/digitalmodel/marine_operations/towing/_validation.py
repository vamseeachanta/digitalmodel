"""Shared physical input checks."""

import math


def number(name: str, value: object) -> float:
    """Return a float; refuse booleans, text, None and non-numbers.

    A bool is an int subclass, so ``True`` would otherwise be read as 1.
    Python and NumPy integers and floats are accepted.
    """
    if isinstance(value, bool) or type(value).__name__ == "bool_":
        raise ValueError(f"{name} must be a number, not a boolean")
    if isinstance(value, (str, bytes)) or value is None:
        raise ValueError(f"{name} must be a number, got {value!r}")
    try:
        return float(value)
    except (TypeError, ValueError) as exc:
        raise ValueError(f"{name} must be a number, got {value!r}") from exc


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
