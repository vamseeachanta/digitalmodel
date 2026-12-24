"""Shared scalar input check for the tug calculations."""

import math

import numpy as np


def _number(name: str, value) -> float:
    """Return ``value`` as a float; refuse booleans, text, None and non-numbers.

    A bool is an int subclass, so ``True`` would otherwise be read as 1.
    Booleans are refused by dtype as well as by type, so ``numpy.bool_`` and a
    boolean array such as ``np.array(True)`` are refused too (#6510 after-merge
    read). An array with one or more dimensions is refused whatever its dtype:
    ``float()`` would silently take its single element. A 0-d numeric array is
    a scalar and is accepted. Python and NumPy integers and floats are
    accepted. Range and finiteness checks stay with the caller, except that
    the result is a plain float.
    """
    # An object-dtype array can hold True: a slice of a nullable-boolean or a
    # mixed column has object dtype, and float() reads True as 1 (#6673 second
    # read). Test the single element of a one-element object array, and take
    # the item out of a 0-d one so the checks below see the Python object.
    if isinstance(value, np.ndarray) and value.dtype.kind == "O" and value.size == 1:
        if isinstance(value.reshape(()).item(), (bool, np.bool_)):
            raise ValueError(f"{name} must be a number, not a boolean")
        if value.ndim == 0:
            value = value.item()
    # numpy.bool_ is not a bool subclass; its type name is "bool" under
    # NumPy 2, so test the class, not the name (#6289). The dtype test also
    # catches a boolean array such as np.array(True).
    if isinstance(value, (bool, np.bool_)) or getattr(getattr(value, "dtype", None), "kind", None) == "b":
        raise ValueError(f"{name} must be a number, not a boolean")
    if isinstance(value, (str, bytes, bytearray)) or value is None:
        raise ValueError(f"{name} must be a number, got {value!r}")
    if getattr(value, "ndim", 0) > 0:
        raise ValueError(f"{name} must be a scalar number, got an array {value!r}")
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
