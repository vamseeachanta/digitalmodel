"""Concentrically loaded column base plate, allowable stress design.

Method of AISC Manual of Steel Construction, ASD 9th ed. (1989), column base
plates (pp. 3-106 to 3-110), with the allowables of AISC ASD 9th ed. chapters
D, F and J. Any consistent units (e.g. kN and m, or N and mm).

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

__all__ = [
    "load_with_contingency",
    "bearing_pressure",
    "required_area",
    "punching_shear_thickness",
    "cantilever_projection",
    "base_plate_thickness_asd",
]


def _pos(value: float, name: str) -> float:
    if not math.isfinite(value) or value <= 0.0:
        raise ValueError(f"{name} must be finite and positive")
    return float(value)


def load_with_contingency(load: float, contingency_pct: float) -> float:
    """``(1 + c/100) * P``."""
    return (1.0 + contingency_pct / 100.0) * load


def bearing_pressure(load: float, length: float, width: float) -> float:
    """Uniform bearing pressure ``fp = P / (N B)``."""
    return load / (_pos(length, "length") * _pos(width, "width"))


def required_area(load: float, allowable_stress: float) -> float:
    """Area needed so that ``P / A`` equals the allowable stress."""
    return load / _pos(allowable_stress, "allowable_stress")


def punching_shear_thickness(load: float, allowable_shear: float, diameter: float) -> float:
    """Plate thickness for shear around a circular perimeter, ``P / (Fv pi d)``."""
    return load / (_pos(allowable_shear, "allowable_shear") * math.pi * _pos(diameter, "diameter"))


def cantilever_projection(plate_length: float, column_depth: float, factor: float) -> float:
    """Cantilever projection ``m = (N - k d) / 2``; ``factor`` is ``k``."""
    return (plate_length - factor * column_depth) / 2.0


def base_plate_thickness_asd(projection: float, bearing: float, fy: float) -> float:
    """``tp = 2 m sqrt(fp / Fy)`` (AISC ASD 9th ed., ``Fb = 0.75 Fy``)."""
    return 2.0 * projection * math.sqrt(bearing / _pos(fy, "fy"))
