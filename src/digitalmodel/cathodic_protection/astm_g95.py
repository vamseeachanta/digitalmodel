"""ASTM G95 — Cathodic Disbondment Test of Pipeline Coatings (Attached Cell Method).

Evaluation arithmetic for the disbonded zone around an artificial holiday.
The test itself (electrolyte, applied potential, duration, temperature) is a
laboratory procedure; this module reduces the measured disbonded dimensions
to the reported quantities. Pass/fail limits belong to the coating
specification, not to G95, so they are supplied by the caller.

Reduction used (G95 evaluation of the disbonded area):

- The disbonded radius is measured from the holiday edge, not its centre.
- Radial measurements around the holiday are averaged (arithmetic mean).
- Alternatively an equivalent circular radius is derived from the disbonded
  area: r_eq = sqrt(A / pi), reported as a distance beyond the holiday edge.

Clause numbers are not asserted here; verify the reporting form against the
purchased edition of the standard before design use.
"""

from __future__ import annotations

import math
from collections.abc import Sequence

from digitalmodel.common.limits import within_limit


def _positive(name: str, value: float) -> float:
    if not math.isfinite(value) or value <= 0.0:
        raise ValueError(f"{name} must be a finite positive number, got {value!r}")
    return float(value)


def holiday_area_mm2(holiday_diameter_mm: float) -> float:
    """Area of the circular holiday, mm^2."""
    d = _positive("holiday_diameter_mm", holiday_diameter_mm)
    return math.pi * d * d / 4.0


def mean_radial_disbondment_mm(
    radial_distances_mm: Sequence[float], holiday_diameter_mm: float
) -> float:
    """Mean disbonded distance beyond the holiday edge, mm.

    ``radial_distances_mm`` are measured from the holiday centre to the
    boundary of the disbonded zone along each radial cut. Each must exceed
    the holiday radius, otherwise the measurement is inconsistent.
    """
    r_h = _positive("holiday_diameter_mm", holiday_diameter_mm) / 2.0
    if len(radial_distances_mm) == 0:
        raise ValueError("radial_distances_mm must not be empty")
    total = 0.0
    for i, r in enumerate(radial_distances_mm):
        if not math.isfinite(r) or r < r_h:
            raise ValueError(
                f"radial_distances_mm[{i}]={r!r} is below the holiday radius {r_h} mm"
            )
        total += r - r_h
    return total / len(radial_distances_mm)


def equivalent_radial_disbondment_mm(
    disbonded_area_mm2: float, holiday_diameter_mm: float
) -> float:
    """Equivalent radial disbondment beyond the holiday edge, mm.

    ``disbonded_area_mm2`` is the total area of the disbonded zone including
    the holiday. r_eq = sqrt(A/pi) - d/2.
    """
    a_h = holiday_area_mm2(holiday_diameter_mm)
    a = _positive("disbonded_area_mm2", disbonded_area_mm2)
    if a < a_h:
        raise ValueError(
            "disbonded_area_mm2 must include the holiday "
            f"(>= {a_h:.3f} mm^2), got {a!r}"
        )
    return math.sqrt(a / math.pi) - holiday_diameter_mm / 2.0


def check_disbondment_limit(disbondment_mm: float, limit_mm: float) -> bool:
    """True when the disbondment does not exceed the specified limit (caller's spec)."""
    if not math.isfinite(disbondment_mm) or disbondment_mm < 0.0:
        raise ValueError("disbondment_mm must be a finite non-negative number")
    return within_limit(disbondment_mm, _positive("limit_mm", limit_mm))
