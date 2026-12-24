"""Shared scalar input check for the tug calculations."""

import math

import numpy as np


def _number(name: str, value) -> float:
    """Return ``value`` as a float; refuse booleans, text, None and non-numbers.

    A bool is an int subclass, so ``True`` would otherwise be read as 1.
    Python and NumPy integers and floats are accepted. Range and finiteness
    checks stay with the caller, except that the result is a plain float.
    """
    # numpy.bool_ is not a bool subclass; its type name is "bool" under
    # NumPy 2, so test the class, not the name (#6289).
    if isinstance(value, (bool, np.bool_)):
        raise ValueError(f"{name} must be a number, not a boolean")
    if isinstance(value, (str, bytes)) or value is None:
        raise ValueError(f"{name} must be a number, got {value!r}")
    try:
        return float(value)
    except (TypeError, ValueError) as exc:
        raise ValueError(f"{name} must be a number, got {value!r}") from exc


def _finite(name: str, value) -> float:
    """Return ``value`` as a finite float (see :func:`_number`)."""
    x = _number(name, value)
    if not math.isfinite(x):
        raise ValueError(f"{name} must be finite, got {value!r}")
    return x
