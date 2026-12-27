"""Scalar validation; quantities use the shared digitalmodel Pint registry."""

import math

from digitalmodel.common.validate import real


def scalar(value, unit: str, name: str, *, minimum=0.0, positive=False) -> float:
    """Convert a quantity to a finite scalar; bare values use the stated unit."""
    # Unit conversion can coerce a Boolean or text magnitude into a number.
    number = real(name, getattr(value, "magnitude", value))
    if hasattr(value, "to"):
        number = real(name, value.to(unit).magnitude)
    if (
        not math.isfinite(number)
        or number < minimum
        or (positive and number == minimum)
    ):
        relation = ">" if positive else ">="
        raise ValueError(f"{name} must be finite and {relation} {minimum} {unit}")
    return number


def finite(value: float, name: str, *, minimum=0.0, maximum=None) -> float:
    """Validate a dimensionless scalar, optionally with an upper bound."""
    number = scalar(value, "dimensionless", name, minimum=minimum)
    if maximum is not None and number > maximum:
        raise ValueError(f"{name} must be <= {maximum}")
    return number
