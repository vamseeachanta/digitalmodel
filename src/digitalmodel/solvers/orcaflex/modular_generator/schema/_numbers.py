"""Numeric inputs shared by environment and simulation models."""

from typing import Annotated

from pydantic import BeforeValidator, FiniteFloat


def reject_boolean(value):
    if isinstance(value, bool):
        raise ValueError("Expected a measurement, got a boolean")
    return value


Measurement = Annotated[FiniteFloat, BeforeValidator(reject_boolean)]
