# ABOUTME: Class-rule scantling minimums — minimum plate thickness, plate
# ABOUTME: thickness for lateral pressure, and minimum stiffener section modulus.
"""Prescriptive class-rule scantling checks (DNV Rules for Ships, Jan 2011).

These are the *prescriptive* minimums — distinct from, and complementary to, the
buckling utilisation (`structural_analysis.panel_buckling`). They answer "is the
plate thick enough / the stiffener strong enough" per the rule formulas, not "does
it buckle".

Checks (each returns the same dict shape as
:mod:`digitalmodel.naval_architecture.compliance` — ``name / code / pass /
value / required / unit`` — so they aggregate with the other compliance checks):

* **Minimum plate thickness** by location (keel / bottom / inner bottom /
  deck / …): ``t_min = a + b*L1/sqrt(f1) + t_k`` (mm), ``L1 = min(L, 300 m)``.
* **Plate thickness for lateral pressure** (DNV):
  ``t = 15.8 * k_a * s * sqrt(p) / sqrt(sigma) + t_k`` (mm), with the aspect
  factor ``k_a = (1.1 - 0.25 s/l)^2 <= 1.0``.
* **Minimum stiffener section modulus** by span & lateral pressure:
  ``Z = 1000 * p * s * l^2 / (m * sigma)`` (cm^3), bending factor ``m`` (12
  clamped / 8 simply supported).

``s`` = stiffener spacing (m), ``l`` = stiffener span (m), ``p`` = design lateral
pressure (kN/m^2), ``sigma`` = permissible bending stress (N/mm^2).

Source of the formulas: DNV Rules for Classification of Ships, January 2011,
Pt.3 Ch.1 (Sec.2 B203 material factor; Sec.3 B401 plate for lateral pressure;
Sec.6 C202 / C304 / C402 minimum thickness; Sec.6 stiffener section modulus).
They are not checked against DNV-RU-SHIP 2021 (issue #6181).

Accepted inputs: real numbers (Python or NumPy int/float, a one-element array
is read as its value) that are finite; lengths, yields, spacings, spans and
pressures > 0, thicknesses and corrosion additions >= 0. bool, complex,
timedelta, datetime, None and strings are refused with TypeError. The rule
covers ships of length 100 m and above; shorter lengths are evaluated by the
same formulas without a warning.
"""
from __future__ import annotations

import math

import numpy as np

from digitalmodel.codes import CodeReference
from digitalmodel.common.limits import within_limit

# Source of the formulas (#6181). Kept here, not in digitalmodel.codes, whose
# file hash is pinned by published FFS report manifests; codes-register.md
# lists it.
DNV_SHIPS_2011 = CodeReference(
    "DNV Rules for Ships Pt.3 Ch.1", "January 2011",
    "Hull Structural Design, Ships with Length 100 metres and above")
CODE_REFERENCE = DNV_SHIPS_2011.label

# Minimum-thickness coefficients (a, b) for t_min = a + b*L1/sqrt(f1) + t_k (mm),
# DNV Rules for Ships, Jan 2011, Pt.3 Ch.1 Sec.6:
#   keel            C202 keel plate (7.0, 0.05); C202 also says it is never less
#                   than the adjacent bottom plate, which (7.0, 0.05) always
#                   exceeds against the C304 minimum below
#   bottom          C304 bottom and bilge plating (5.0, 0.04)
#   inner_bottom    C402 inner bottom (t0, 0.03); t0 is 7.0 in holds below a dry
#                   cargo hatchway with no ceiling, 6.0 elsewhere in holds with
#                   no ceiling, 5.0 with ceiling and in void spaces, machinery
#                   spaces and tanks. The default is 7.0, the largest; pass
#                   ``t0_mm`` for the other cases.
#   deck            Sec.8 C104 single continuous deck (5.5, 0.02)
#   side            Sec.7 C102 (5.0, 0.04)
#   tank_top, bulkhead   not checked against the rule text
_MIN_THICKNESS_COEFF: dict[str, tuple[float, float]] = {
    "keel": (7.0, 0.05),
    "bottom": (5.0, 0.04),
    "inner_bottom": (7.0, 0.03),
    "side": (5.0, 0.04),
    "deck": (5.5, 0.02),
    "tank_top": (5.5, 0.04),
    "bulkhead": (5.0, 0.04),
}

# Sec.6 C402 inner-bottom t0 values (mm).
_INNER_BOTTOM_T0_MM = (5.0, 6.0, 7.0)

# Length L1 = L, but not more than 300 m (Sec.6 A200 symbols).
_L1_MAX_M = 300.0

# Sec.2 B203 material factor f1 by minimum upper yield stress ReH (N/mm^2):
# NV-NS 235, NV-27 265, NV-32 315, A34 335, NV-36 355, NV-40 390 (A34: "may be
# taken as f1 = 1.35", the line after NV-40).
_F1_TABLE: tuple[tuple[float, float], ...] = (
    (235.0, 1.00), (265.0, 1.08), (315.0, 1.28), (335.0, 1.35), (355.0, 1.39),
    (390.0, 1.47),
)

# Default bending-moment factor m for the stiffener section modulus.
_M_CLAMPED = 12.0
_M_SIMPLY_SUPPORTED = 8.0


def _require_real(**values: float) -> None:
    """Raise TypeError naming each input that is bool, complex or a time type.

    ``float()`` would read True as 1, a NumPy complex as its real part and a
    ``timedelta64`` as its count, so a wrong-typed input would give a number.
    """
    bad = [
        name for name, value in values.items()
        if isinstance(value, (bool, np.bool_, complex, np.complexfloating,
                              np.timedelta64, np.datetime64))
    ]
    if bad:
        raise TypeError(f"{', '.join(bad)} must be a real number")


def _require_positive(**values: float) -> None:
    """NB-07: raise ValueError naming each input that is not finite and > 0.

    A zero or negative rule input yields a zero or negative requirement, and an
    infinite stress or yield drives the requirement to zero; the rule check is
    not evaluated on such inputs.
    """
    _require_real(**values)
    bad = [
        name for name, value in values.items()
        if not (math.isfinite(value) and value > 0)
    ]
    if bad:
        raise ValueError(f"{', '.join(bad)} must be finite and > 0")


def _require_finite_nonnegative(**values: float) -> None:
    """Raise ValueError naming each input that is not finite and >= 0."""
    _require_real(**values)
    bad = [
        name for name, value in values.items()
        if not (math.isfinite(value) and value >= 0)
    ]
    if bad:
        raise ValueError(f"{', '.join(bad)} must be finite and >= 0")


def material_factor_f1(yield_mpa: float) -> float:
    """DNV 2011 Pt.3 Ch.1 Sec.2 B203 material factor ``f1``.

    Tabulated values at 235 / 265 / 315 / 355 / 390 N/mm^2, and 1.35 at 335
    N/mm^2 (A34 steel). Between them the
    value is interpolated linearly (an assumption of this module, not a rule
    statement). Below 235 it is ``ReH/235``; above 390 it is held at 1.47, so
    no credit is taken beyond the NV-40 grade.
    """
    _require_positive(yield_mpa=yield_mpa)
    reh = float(yield_mpa)
    if reh <= _F1_TABLE[0][0]:
        return reh / 235.0
    for (r0, f0), (r1, f1) in zip(_F1_TABLE, _F1_TABLE[1:]):
        if reh <= r1:
            return f0 + (f1 - f0) * (reh - r0) / (r1 - r0)
    return _F1_TABLE[-1][1]


# ---------------------------------------------------------------------------
# Required-value formulas
# ---------------------------------------------------------------------------
def minimum_plate_thickness(length_m: float, location: str,
                            yield_mpa: float = 235.0, *,
                            corrosion_mm: float = 0.0,
                            t0_mm: float | None = None) -> float:
    """DNV 2011 minimum plate thickness for a location (mm).

    ``t_min = a + b*L1/sqrt(f1) + t_k`` with ``L1 = min(L, 300 m)``; the
    material factor divides the length term only (Sec.6 C202, C304, C402).

    ``t0_mm`` applies to ``inner_bottom`` only and is one of the C402 values
    5.0, 6.0 or 7.0 (default 7.0: holds below a dry cargo hatchway with no
    ceiling fitted).

    Raises:
        KeyError: if ``location`` is not one of the tabulated locations.
        ValueError: if ``t0_mm`` is not a C402 value, or is given for a
            location other than ``inner_bottom``.
    """
    _require_positive(length_m=length_m, yield_mpa=yield_mpa)
    _require_finite_nonnegative(corrosion_mm=corrosion_mm)
    key = location.strip().lower()
    if key not in _MIN_THICKNESS_COEFF:
        raise KeyError(
            f"Unknown location {location!r}; choose from "
            f"{sorted(_MIN_THICKNESS_COEFF)}")
    a, b = _MIN_THICKNESS_COEFF[key]
    if t0_mm is not None:
        if key != "inner_bottom":
            raise ValueError("t0_mm applies to location 'inner_bottom' only")
        _require_real(t0_mm=t0_mm)
        if float(t0_mm) not in _INNER_BOTTOM_T0_MM:
            raise ValueError(
                f"t0_mm must be one of {_INNER_BOTTOM_T0_MM} (Sec.6 C402)")
        a = float(t0_mm)
    l1 = min(float(length_m), _L1_MAX_M)
    return (a + b * l1 / math.sqrt(material_factor_f1(yield_mpa))
            + float(corrosion_mm))


def plate_aspect_factor(spacing_m: float, span_m: float) -> float:
    """DNV plate aspect factor ``k_a = (1.1 - 0.25 s/l)^2``, capped at 1.0."""
    _require_positive(spacing_m=spacing_m, span_m=span_m)
    return min(1.0, (1.1 - 0.25 * spacing_m / span_m) ** 2)


def plate_thickness_for_pressure(
    spacing_m: float, span_m: float, pressure_kn_m2: float,
    permissible_mpa: float, *, corrosion_mm: float = 0.0,
) -> float:
    """DNV plate thickness for lateral pressure (mm).

    ``t = 15.8 * k_a * s * sqrt(p) / sqrt(sigma) + t_k``.
    """
    _require_positive(spacing_m=spacing_m, span_m=span_m,
                      pressure_kn_m2=pressure_kn_m2,
                      permissible_mpa=permissible_mpa)
    _require_finite_nonnegative(corrosion_mm=corrosion_mm)
    ka = plate_aspect_factor(spacing_m, span_m)
    return (15.8 * ka * spacing_m * math.sqrt(pressure_kn_m2)
            / math.sqrt(permissible_mpa) + corrosion_mm)


def required_section_modulus(
    spacing_m: float, span_m: float, pressure_kn_m2: float,
    permissible_mpa: float, *, m_factor: float = _M_CLAMPED,
) -> float:
    """Minimum stiffener section modulus for lateral pressure (cm^3).

    ``Z = 1000 * p * s * l^2 / (m * sigma)`` (m = 12 clamped / 8 simply
    supported).
    """
    _require_positive(spacing_m=spacing_m, span_m=span_m,
                      pressure_kn_m2=pressure_kn_m2,
                      permissible_mpa=permissible_mpa, m_factor=m_factor)
    return (1000.0 * pressure_kn_m2 * spacing_m * span_m ** 2
            / (m_factor * permissible_mpa))


# ---------------------------------------------------------------------------
# Pass/fail checks (compliance-style dicts)
# ---------------------------------------------------------------------------
def check_minimum_plate_thickness(
    actual_t_mm: float, length_m: float, location: str,
    yield_mpa: float = 235.0, *, t0_mm: float | None = None,
) -> dict:
    """Check actual plate thickness against the location minimum."""
    _require_finite_nonnegative(actual_t_mm=actual_t_mm)
    req = minimum_plate_thickness(length_m, location, yield_mpa, t0_mm=t0_mm)
    return {"name": f"Minimum plate thickness ({location})",
            "code": CODE_REFERENCE, "pass": bool(within_limit(req, actual_t_mm)),
            "value": round(actual_t_mm, 2), "required": round(req, 2),
            "unit": "mm"}


def check_plate_thickness_pressure(
    actual_t_mm: float, spacing_m: float, span_m: float, pressure_kn_m2: float,
    permissible_mpa: float, *, corrosion_mm: float = 0.0,
) -> dict:
    """Check actual plate thickness against the lateral-pressure requirement."""
    _require_finite_nonnegative(actual_t_mm=actual_t_mm)
    req = plate_thickness_for_pressure(
        spacing_m, span_m, pressure_kn_m2, permissible_mpa,
        corrosion_mm=corrosion_mm)
    return {"name": "Plate thickness (lateral pressure)",
            "code": CODE_REFERENCE, "pass": bool(within_limit(req, actual_t_mm)),
            "value": round(actual_t_mm, 2), "required": round(req, 2),
            "unit": "mm"}


def check_stiffener_section_modulus(
    actual_z_cm3: float, spacing_m: float, span_m: float, pressure_kn_m2: float,
    permissible_mpa: float, *, m_factor: float = _M_CLAMPED,
) -> dict:
    """Check actual stiffener section modulus against the rule minimum."""
    _require_finite_nonnegative(actual_z_cm3=actual_z_cm3)
    req = required_section_modulus(
        spacing_m, span_m, pressure_kn_m2, permissible_mpa, m_factor=m_factor)
    return {"name": "Stiffener section modulus", "code": CODE_REFERENCE,
            "pass": bool(within_limit(req, actual_z_cm3)),
            "value": round(actual_z_cm3, 1), "required": round(req, 1),
            "unit": "cm³"}
