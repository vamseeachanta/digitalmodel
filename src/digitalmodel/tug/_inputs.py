"""Shared scalar input check for the tug calculations."""

import math

import numpy as np


def _number(name: str, value) -> float:
    """Return ``value`` as a float; refuse booleans, text, None and non-numbers.

    A bool is an int subclass, so ``True`` would otherwise be read as 1.
    Python and NumPy integers and floats are accepted, also inside a 0-d
    array. Arrays with ndim > 0, masked arrays and complex numbers are
    refused. Range and finiteness checks stay with the caller, except that
    the result is a plain float.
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
    # numpy.bool_ is not a bool subclass; its type name is "bool" under
    # NumPy 2, so test the class, not the name (#6289).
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


def _finite(name: str, value) -> float:
    """Return ``value`` as a finite float (see :func:`_number`)."""
    x = _number(name, value)
    if not math.isfinite(x):
        raise ValueError(f"{name} must be finite, got {value!r}")
    return x
