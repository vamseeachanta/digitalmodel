"""Concentrically loaded column base plate, allowable stress design.

Method of AISC Manual of Steel Construction, ASD 9th ed. (1989), column base
plates (pp. 3-106 to 3-110), with the allowables of AISC ASD 9th ed. chapters
D, F and J. Any consistent units (e.g. kN and m, or N and mm).

Load and contingency are nonnegative magnitudes. The projection may be zero.

* load with contingency ``R = (1 + c/100) P``;
* bearing pressure ``fp = R / (N B)``;
* plate area needed at an allowable stress ``A = R / F`` (``F = 0.6 Fy``
  tension or ``0.4 Fy`` shear);
* thickness for punching shear around a tubular column of diameter ``d``,
  ``t = R / (Fv * pi * d)``;
* cantilever projection ``m = (N - k d) / 2`` with ``k`` the column-size
  factor of the chosen method (0.95 for a W shape in the ASD manual,
  0.80 for round HSS in AISC Design Guide 1 (2nd ed.), 1.0 to take the
  projection from the column face);
* plate thickness for bending of the projection with ``Fb = 0.75 Fy``,
  ``tp = 2 m sqrt(fp / Fy)`` (equal to ``m sqrt(fp / (0.25 Fy))``).
"""

from __future__ import annotations

import math

from digitalmodel.common.validate import in_range, non_negative, positive

__all__ = [
    "load_with_contingency",
    "bearing_pressure",
    "required_area",
    "punching_shear_thickness",
    "cantilever_projection",
    "base_plate_thickness_asd",
]


def load_with_contingency(load: float, contingency_pct: float) -> float:
    """``(1 + c/100) * P``."""
    c = non_negative("contingency_pct", contingency_pct)
    return (1.0 + c / 100.0) * non_negative("load", load)


def bearing_pressure(load: float, length: float, width: float) -> float:
    """Uniform bearing pressure ``fp = P / (N B)``."""
    return non_negative("load", load) / (positive("length", length) * positive("width", width))


def required_area(load: float, allowable_stress: float) -> float:
    """Area needed so that ``P / A`` equals the allowable stress."""
    return non_negative("load", load) / positive("allowable_stress", allowable_stress)


def punching_shear_thickness(load: float, allowable_shear: float, diameter: float) -> float:
    """Plate thickness for shear around a circular perimeter, ``P / (Fv pi d)``."""
    perimeter = math.pi * positive("diameter", diameter)
    return non_negative("load", load) / (positive("allowable_shear", allowable_shear) * perimeter)


def cantilever_projection(plate_length: float, column_depth: float, factor: float) -> float:
    """Cantilever projection ``m = (N - k d) / 2``; ``factor`` is ``k``."""
    length = positive("plate_length", plate_length)
    depth = positive("column_depth", column_depth)
    if length < depth:
        raise ValueError("plate_length must cover the column_depth")
    k = in_range("factor", factor, 0, 1, low_inclusive=False)
    return (length - k * depth) / 2.0


def base_plate_thickness_asd(projection: float, bearing: float, fy: float) -> float:
    """``tp = 2 m sqrt(fp / Fy)`` (AISC ASD 9th ed., ``Fb = 0.75 Fy``)."""
    m = non_negative("projection", projection)
    return 2.0 * m * math.sqrt(non_negative("bearing", bearing) / positive("fy", fy))
