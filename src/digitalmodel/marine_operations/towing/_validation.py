"""Shared physical input checks."""

import math

import numpy as np


def number(name: str, value: object) -> float:
    """Return a float; refuse booleans, text, None and non-numbers.

    A bool is an int subclass, so ``True`` would otherwise be read as 1.
    Python and NumPy integers and floats are accepted, also inside a 0-d
    array. Arrays with ndim > 0, masked arrays and complex numbers are refused.
    """
    # A masked array loses its mask through .item(), so refuse it outright.
    if isinstance(value, np.ma.MaskedArray):
        raise ValueError(f"{name} must be a number, got a masked array")
    # Unwrap a 0-d array (np.asarray(True) must not read as 1.0); refuse
    # any array with ndim > 0, and a 0-d object array that holds an array.
    if isinstance(value, np.ndarray):
        if value.ndim != 0:
            raise ValueError(f"{name} must be a number, got an array of shape {value.shape}")
        value = value.item()
        if isinstance(value, np.ndarray):
            raise ValueError(f"{name} must be a number, got a nested array")
    if isinstance(value, (bool, np.bool_)):
        raise ValueError(f"{name} must be a number, not a boolean")
    # float() drops the imaginary part of a NumPy complex with only a warning.
    if isinstance(value, (complex, np.complexfloating)):
        raise ValueError(f"{name} must be a real number, not complex: {value!r}")
    if isinstance(value, (str, bytes)) or value is None:
        raise ValueError(f"{name} must be a number, got {value!r}")
    try:
        return float(value)
    except (TypeError, ValueError, OverflowError) as exc:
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
