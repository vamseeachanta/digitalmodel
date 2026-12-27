"""Numeric inputs shared by environment and simulation models."""

from typing import Annotated

from pydantic import BeforeValidator, FiniteFloat, ValidationInfo

from digitalmodel.common import validate


def finite_measurement(value, info: ValidationInfo | None = None) -> float:
    """A finite real scalar, as ``validate.finite`` accepts it.

    Python and NumPy integers and floats pass. Booleans (NumPy ones too),
    NaN, infinities, None, text, complex, timedelta and datetime values are
    refused. The TypeError for a non-real is raised as ValueError so that
    pydantic reports it as a validation error.
    """
    name = getattr(info, "field_name", None) or "measurement"
    try:
        return validate.finite(name, value)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc


Measurement = Annotated[FiniteFloat, BeforeValidator(finite_measurement)]
