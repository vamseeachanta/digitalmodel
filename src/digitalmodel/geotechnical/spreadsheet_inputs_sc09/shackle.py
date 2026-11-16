"""Fractional-inch dimensions from the bolt-type anchor shackle table.

Source: src/digitalmodel/data/crosby/26_shackles_bolt_type_anchor_g2130.xlsx.
Only size formulas are converted; the table's other columns are constants.
"""

from dataclasses import dataclass
from math import isfinite


@dataclass(frozen=True)
class FractionalInchDimension:
    """Numerator in inches and dimensionless positive fractional denominator."""

    numerator_in: float
    denominator_dimensionless: int


def decimal_inches(dimension: FractionalInchDimension) -> float:
    """Convert fractional-inch size to decimal inches at the input boundary.

    Sheet1!A2, A4, A5, A6 divide literal inch numerators by literal denominators.
    The size_in header at Sheet1!A1 supplies the unit; no standard or clause
    is cited. This does not convert load ratings or infer missing table data.
    """
    if not isfinite(dimension.numerator_in) or dimension.numerator_in < 0:
        raise ValueError("numerator_in must be finite and nonnegative")
    if (
        isinstance(dimension.denominator_dimensionless, bool)
        or not isinstance(dimension.denominator_dimensionless, int)
        or dimension.denominator_dimensionless <= 0
    ):
        raise ValueError("denominator_dimensionless must be a positive integer")
    return dimension.numerator_in / dimension.denominator_dimensionless
