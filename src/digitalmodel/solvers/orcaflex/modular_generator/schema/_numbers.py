"""Finite scalar measurements, including numeric YAML strings."""

from typing import Annotated

import numpy as np
from pydantic import BeforeValidator, FiniteFloat


def reject_boolean(value):
    if isinstance(value, (bool, np.bool_)):
        raise ValueError("a measurement cannot be Boolean")
    return value


Measurement = Annotated[FiniteFloat, BeforeValidator(reject_boolean)]
