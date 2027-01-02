# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Quantity-times-rate roll-up, with no embedded engineering or price factors.

Only SLWR configurations with a positive whole buoyancy-module count are costed.
Method: OpenStax, Prealgebra 2e (2020), section 5.6, Unit Rate / Unit Price.
Whole-joint procurement uses the least integer that covers the supplied length;
this is a declared procurement convention, not a structural design equation.
"""

from __future__ import annotations

from dataclasses import asdict, dataclass
from decimal import Context, Decimal, InvalidOperation, localcontext
from fractions import Fraction
from math import ceil
from pathlib import Path
import re
import sys

from digitalmodel.common import validate

from digitalmodel.citations import Citation, validate_citation


UNITS = {
    "riser_joints": "joint",
    "coating": "m",
    "buoyancy_modules": "module",
    "ancillaries": "item",
    "installation_spread": "day",
}


# Exact decimal values of the float endpoints: 2**-1074 and (2 - 2**-52) * 2**1023.
# Decimal(float) is exact, so no conversion rounds a value inward past them.
_SMALLEST_FLOAT = Decimal(5e-324)
_LARGEST_FLOAT = Decimal(sys.float_info.max)


def number(value: object, name: str, *, positive: bool = False) -> Decimal:
    """Return ``value`` as an exact Decimal inside the finite float range.

    Accepted domain: decimal text, or a real scalar that
    ``digitalmodel.common.validate.real`` accepts (int, float, Decimal, a
    NumPy integer or float, or a 0-d numeric array), whose value is zero
    (unless ``positive``) or lies in [2**-1074, (2 - 2**-52) * 2**1023]
    exactly. Booleans, None, NaN, infinity, negatives, masked entries,
    complex, datetime and timedelta values (including ``np.timedelta64``)
    and malformed text raise ValueError.

    A finite decimal outside the float range is refused: exact arithmetic on
    such exponents builds integers of that many digits (1E+1000000 took 13 s).
    The magnitude is compared with the exact float endpoints, because
    converting to float first rounds 3E-324 to 5e-324 and
    1.7976931348623158e308 to the largest float.
    """
    if isinstance(value, str):
        if re.search(r"(?<![0-9])_|_(?![0-9])", value):
            raise ValueError(f"{name} must be a decimal number")
        text = value
    else:
        try:
            validate.real(name, value)
        except TypeError as exc:
            raise ValueError(str(exc)) from None
        text = str(value)
    try:
        result = Decimal(text)
    except (InvalidOperation, ValueError):
        raise ValueError(f"{name} must be a decimal number") from None
    magnitude = result.copy_abs()
    if result.is_finite() and (
        magnitude > _LARGEST_FLOAT or (magnitude != 0 and magnitude < _SMALLEST_FLOAT)
    ):
        raise ValueError(f"{name} must be representable as a finite float")
    (validate.positive if positive else validate.non_negative)(name, result)
    return result


def arithmetic_precision(values: list[Decimal]) -> int:
    """Retain all supplied decimal digits through products and their sum."""
    return sum(
        len(value.as_tuple().digits) + abs(value.as_tuple().exponent)
        for value in values
    ) + len(values)


@dataclass(frozen=True)
class Configuration:
    """Installed SLWR quantities in metres, counts and days; no inferred defaults.

    The citation identifies the supplied quantity schedule, including joint length.
    A distributed buoyant length alone does not establish a module count.
    SLWR buoyancy requires a positive whole module count.
    """

    riser_length_m: object
    joint_length_m: object
    coated_length_m: object
    buoyancy_module_count: object
    ancillary_count: object
    installation_days: object
    citation: Citation


@dataclass(frozen=True)
class Rate:
    """Currency per named unit, with a citation to the external price basis."""

    component: str
    unit: str
    value: object
    citation: Citation


@dataclass(frozen=True)
class CostBasis:
    """One currency and revision; rate values are never bundled by the engine."""

    currency: str
    revision: str
    data_kind: str
    rates: tuple[Rate, ...]


def _quantities(configuration: Configuration) -> dict[str, Decimal]:
    length = number(configuration.riser_length_m, "riser_length_m", positive=True)
    joint = number(configuration.joint_length_m, "joint_length_m", positive=True)
    coating = number(configuration.coated_length_m, "coated_length_m")
    if coating > length:
        raise ValueError("coated_length_m exceeds installed riser length")
    values = {
        "riser_joints": Decimal(ceil(Fraction(length) / Fraction(joint))),
        "coating": coating,
        "buoyancy_modules": number(
            configuration.buoyancy_module_count, "buoyancy_module_count", positive=True
        ),
        "ancillaries": number(configuration.ancillary_count, "ancillary_count"),
        "installation_spread": number(
            configuration.installation_days, "installation_days"
        ),
    }
    for component in ("buoyancy_modules", "ancillaries"):
        if values[component] != values[component].to_integral_value():
            raise ValueError(f"{component} must be a whole count")
    return values


def _validate_basis(basis: CostBasis) -> dict[str, Rate]:
    for field in ("currency", "revision"):
        if (
            not isinstance(getattr(basis, field), str)
            or not getattr(basis, field).strip()
        ):
            raise ValueError(f"{field} is required")
    if basis.data_kind not in ("synthetic", "private"):
        raise ValueError("data_kind must be synthetic or private")
    rates = {rate.component: rate for rate in basis.rates}
    if len(rates) != len(basis.rates) or set(rates) != set(UNITS):
        raise ValueError("Exactly one rate for each BOM component is required")
    for component, rate in rates.items():
        if rate.unit != UNITS[component]:
            raise ValueError(f"Unit mismatch for {component}")
        number(rate.value, f"{component} rate")
    return rates


def _citation(citation: Citation, root: Path | None) -> dict:
    if not isinstance(citation, Citation):
        raise ValueError("A Citation sidecar is required for every input basis")
    validate_citation(citation, repo_root=root)
    return asdict(citation)


def cost_bom(
    configuration: Configuration,
    basis: CostBasis,
    *,
    citation_root: Path | None = None,
) -> dict:
    """Return a JSON-ready breakdown and separate citation sidecar.

    All citations resolve at every calculation, including zero-quantity lines.
    The output contains rates and quantities and inherits the basis's privacy;
    private results shall not be published in the public repository.
    """
    rates = _validate_basis(basis)
    sidecar = [
        {
            "applies_to": "configuration",
            **_citation(configuration.citation, citation_root),
        }
    ]
    sidecar.extend(
        {"applies_to": component, **_citation(rates[component].citation, citation_root)}
        for component in UNITS
    )
    quantities = _quantities(configuration)
    decimals = list(quantities.values()) + [
        number(rate.value, rate.component) for rate in rates.values()
    ]
    with localcontext(Context(prec=arithmetic_precision(decimals))):
        rows = []
        total = Decimal(0)
        for component, quantity in quantities.items():
            rate = number(rates[component].value, component)
            subtotal = quantity * rate
            total += subtotal
            rows.append(
                {
                    "component": component,
                    "quantity": str(quantity),
                    "unit": UNITS[component],
                    "unit_rate": str(rate),
                    "subtotal": str(subtotal),
                }
            )
    return {
        "currency": basis.currency,
        "basis_revision": basis.revision,
        "data_kind": basis.data_kind,
        "breakdown": rows,
        "total": str(total),
        "citations": sidecar,
        "limitations": "Trade-study costing only. Fatigue, structural adequacy, escalation, "
        "tax, contingency and currency conversion are NOT_EVALUATED.",
    }
