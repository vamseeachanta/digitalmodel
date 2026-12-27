"""Finite scalar measurements, including numeric YAML strings.

Accepted domain of ``Measurement``: a Python or NumPy real scalar (int, float,
np.int32, np.float32 and so on) or numeric text such as ``"1.2"``. The value
must be finite. Booleans, NumPy booleans, masked entries, None, NaN,
infinity, timedelta, datetime, complex values and malformed text are refused.
Non-text values are checked with ``digitalmodel.common.validate.finite``.
"""

from typing import Annotated

import numpy as np
from pydantic import BeforeValidator, FiniteFloat

from digitalmodel.common import validate


def reject_boolean(value):
    if isinstance(value, (bool, np.bool_)):
        raise ValueError("a measurement cannot be Boolean")
    return value


def finite_measurement(value):
    """Return a finite float, or leave text for pydantic's float parser."""
    if isinstance(value, str):
        return value
    try:
        return validate.finite("measurement", value)
    except TypeError as exc:  # pydantic reports ValueError, not TypeError
        raise ValueError(str(exc)) from exc


Measurement = Annotated[FiniteFloat, BeforeValidator(finite_measurement)]
