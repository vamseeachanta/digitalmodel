"""Scalar validation; quantities use the shared digitalmodel Pint registry."""

import math

from digitalmodel.common.validate import real
from digitalmodel.units import Q_


def scalar(value, unit: str, name: str, *, minimum=0.0, positive=False) -> float:
    """Convert a quantity to a finite scalar; bare values use the stated unit."""
    if hasattr(value, "to"):
        real(name, value.magnitude)
        if unit == "bbl/day" and not isinstance(value, Q_):
            # Transfer through US gallons. Pint's default barrel holds 31.5
            # gallons, while the petroleum registry uses 42 (NIST SP 1038).
            value = Q_(value.to("gallon/day").magnitude, "gallon/day")
        value = value.to(unit).magnitude
    number = real(name, value)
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
