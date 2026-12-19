"""Wind pressure and force from public equations.

Implemented here:

* velocity (dynamic) pressure ``q = 0.5 * rho * U**2``, the definition from
  Bernoulli's equation, with air density ``rho`` as an input or a sourced value;
* force on a member ``F = C * q * A`` with the shape (force) coefficient ``C``
  and the projected area ``A`` normal to the wind as inputs.

DNV-RP-C205 presents its wind load in this form in its section "Wind loads".
The clause number and any additional factors (direction, solidity, shielding)
are not implemented: the document was not available when this module was
written, and no clause is cited from memory. Code factor chains from purchased
codes (exposure, gust-effect, importance, directionality) are not implemented;
they enter as ``factors``, each with its own source.
"""

from __future__ import annotations

from dataclasses import dataclass, field
from typing import Mapping

from digitalmodel.wind.sources import SourcedValue, as_number


def dynamic_pressure(rho: float | SourcedValue, speed: float) -> float:
    """q = 0.5 * rho * U**2, in Pa for kg/m3 and m/s."""
    rho_v = as_number(rho, "rho")
    u = as_number(speed, "speed")
    if rho_v <= 0.0:
        raise ValueError("air density must be positive")
    return 0.5 * rho_v * u * u


@dataclass(frozen=True)
class WindForce:
    pressure: float
    force: float
    coefficient: float
    area: float
    factors: Mapping[str, float] = field(default_factory=dict)


def wind_force(
    rho: float | SourcedValue,
    speed: float,
    coefficient: float | SourcedValue,
    area: float,
    factors: Mapping[str, float | SourcedValue] | None = None,
) -> WindForce:
    """F = (product of factors) * C * q * A, in N.

    ``factors`` are multiplicative code factors, each a caller input or a
    sourced value; none is applied by default.
    """
    c = as_number(coefficient, "coefficient")
    a = as_number(area, "area")
    if a < 0.0:
        raise ValueError("area must be non-negative")
    resolved = {name: as_number(v, name) for name, v in (factors or {}).items()}
    q = dynamic_pressure(rho, speed)
    product = 1.0
    for value in resolved.values():
        product *= value
    return WindForce(pressure=q, force=product * c * q * a, coefficient=c, area=a, factors=resolved)
