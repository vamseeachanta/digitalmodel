"""Shared scalar input check for the tug calculations."""

import math

import numpy as np


def _is_bool(value) -> bool:
    """True for a Python or NumPy bool, or anything with a boolean dtype."""
    return isinstance(value, (bool, np.bool_)) or getattr(getattr(value, "dtype", None), "kind", None) == "b"


def _number(name: str, value) -> float:
    """Return ``value`` as a float; refuse booleans, text, None and non-numbers.

    A bool is an int subclass, so ``True`` would otherwise be read as 1.
    Booleans are refused by class and by dtype, so ``numpy.bool_``, a boolean
    array such as ``np.array(True)`` and an object array whose single element
    is a bool are refused too (#6289, #6510, #6673). Python and NumPy integers
    and floats are accepted, also inside a 0-d array. Arrays and array-like
    objects (Series, memoryview) with ndim > 0, masked arrays, nested arrays,
    complex numbers, text (str, bytes, bytearray) and integers too large for a
    float are refused (#6868). Range and finiteness checks stay with the
    caller, except that the result is a plain float.
    """
    # A masked array loses its mask through .item(), so refuse it outright.
    if isinstance(value, np.ma.MaskedArray):
        raise ValueError(f"{name} must be a number, got a masked array")
    if isinstance(value, np.ndarray):
        # A one-element object array can hold True: a slice of a nullable-boolean
        # or a mixed column has object dtype (#6673 second read). Name the bool
        # before the shape so the message says what is wrong.
        if _is_bool(value) or (
            value.dtype.kind == "O" and value.size == 1 and _is_bool(value.reshape(()).item())
        ):
            raise ValueError(f"{name} must be a number, not a boolean")
        # Unwrap a 0-d array; refuse any array with ndim > 0, and a 0-d object
        # array that holds an array.
        if value.ndim != 0:
            raise ValueError(f"{name} must be a number, got an array of shape {value.shape}")
        value = value.item()
        if isinstance(value, np.ndarray):
            raise ValueError(f"{name} must be a number, got a nested array")
    # numpy.bool_ is not a bool subclass; its type name is "bool" under
    # NumPy 2, so test the class, not the name (#6289). The dtype test also
    # catches a boolean Series or pandas array.
    if _is_bool(value):
        raise ValueError(f"{name} must be a number, not a boolean")
    # float() drops the imaginary part of a NumPy complex with only a warning.
    if isinstance(value, (complex, np.complexfloating)):
        raise ValueError(f"{name} must be a real number, not complex: {value!r}")
    if isinstance(value, (str, bytes, bytearray)) or value is None:
        raise ValueError(f"{name} must be a number, got {value!r}")
    # float() silently takes the single element of a one-row Series or a
    # one-element memoryview; refuse any array-like with ndim > 0.
    if getattr(value, "ndim", 0) > 0:
        raise ValueError(
            f"{name} must be a number, got an array of shape {getattr(value, 'shape', None)}"
        )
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


def _checked(check, name: str, value) -> float:
    """Apply a ``digitalmodel.common.validate`` scalar check after :func:`_number`.

    ``check`` is ``finite``, ``positive`` or ``non_negative``. ``_number``
    refuses booleans, text, None, complex, masked and multi-element arrays;
    the check then refuses NumPy datetime and timedelta values and applies the
    domain. Every refusal is a ValueError, as elsewhere in the package.
    """
    _number(name, value)
    try:
        return check(name, value)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc
