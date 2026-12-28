"""Scalar validation; quantities use the shared digitalmodel Pint registry."""

import math

from pint import Quantity

from digitalmodel.common import validate
from digitalmodel.units import Q_


def scalar(value, unit: str, name: str, *, minimum=0.0, positive=False) -> float:
    """Accept a finite real scalar in the named unit or a compatible Pint quantity.

    The lower bound is finite or -inf (unbounded), inclusive unless the
    boolean positive flag is true. The diagnostic name must be nonempty.
    """
    if not isinstance(name, str) or not name.strip():
        raise ValueError("name must be a nonempty string")
    if not isinstance(positive, bool):
        raise TypeError("positive must be a boolean")
    minimum = validate.real("minimum", minimum)
    if minimum != -math.inf:
        validate.finite("minimum", minimum)

    if isinstance(value, Quantity):
        validate.finite(name, value.magnitude)
        if unit == "bbl/day" and not isinstance(value, Q_):
            # Both gallon and barrel can differ between registries. Transfer
            # volume in litres before applying the shared petroleum barrel.
            value = Q_(value.to("liter/day").magnitude, "liter/day")
        value = value.to(unit).magnitude
    number = validate.quantity(name, value, unit)
    if number < minimum or (positive and number == minimum):
        relation = ">" if positive else ">="
        raise ValueError(f"{name} must be finite and {relation} {minimum} {unit}")
    return number


def finite(value: float, name: str, *, minimum=0.0, maximum=None) -> float:
    """Validate a dimensionless scalar, optionally with an upper bound."""
    number = scalar(value, "dimensionless", name, minimum=minimum)
    if maximum is not None and number > maximum:
        raise ValueError(f"{name} must be <= {maximum}")
    return number
