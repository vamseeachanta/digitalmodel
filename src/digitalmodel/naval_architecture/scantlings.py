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

Accepted inputs: real numbers (Python int/float, Decimal, NumPy int/float
scalars, and a NumPy array of one int/float element, read as its value) that
are finite; lengths, yields, spacings, spans and pressures > 0, thicknesses and
corrosion additions >= 0. bool, complex, timedelta, datetime, None, strings,
bytes, empty or multi-element arrays and arrays of any other dtype are refused
with TypeError; NaN, +-inf and masked values with ValueError. The rule
covers ships of length 100 m and above; shorter lengths are evaluated by the
same formulas without a warning.
"""
from __future__ import annotations

import math
import numbers
from decimal import Decimal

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
# taken as f1 = 1.35", the line after NV-40). B201 defines each strength group
# by "yield point not less than" its tabulated value, so a steel takes the f1
# of the highest tabulated yield not above its ReH; there is no interpolation.
_F1_TABLE: tuple[tuple[float, float], ...] = (
    (235.0, 1.00), (265.0, 1.08), (315.0, 1.28), (335.0, 1.35), (355.0, 1.39),
    (390.0, 1.47),
)

# Default bending-moment factor m for the stiffener section modulus.
_M_CLAMPED = 12.0
_M_SIMPLY_SUPPORTED = 8.0


def _as_real(name: str, value: object) -> float:
    """Return ``value`` as a float, or raise TypeError naming the input.

    A NumPy array of one int/float element is read as its value. bool,
    complex, time types, strings, bytes, None and other arrays are refused,
    because ``float()`` would read True as 1, a ``timedelta64`` as its count
    and "5" as 5.0, so a wrong-typed input would give a number. A masked
    value raises ValueError.
    """
    if isinstance(value, np.ma.MaskedArray) and np.ma.is_masked(value):
        raise ValueError(f"{name} must be finite (masked value)")
    if isinstance(value, np.ndarray):
        if value.size != 1 or value.dtype.kind not in "iuf":
            raise TypeError(f"{name} must be a real number")
        value = value.item()
    if (isinstance(value, (bool, np.bool_, np.timedelta64, np.datetime64))
            or not isinstance(value, (numbers.Real, Decimal))):
        raise TypeError(f"{name} must be a real number")
    return float(value)


def _require_real(**values: object) -> list[float]:
    """Return the inputs as floats; raise TypeError naming each wrong type."""
    out, bad = [], []
    for name, value in values.items():
        try:
            out.append(_as_real(name, value))
        except TypeError:
            bad.append(name)
    if bad:
        raise TypeError(f"{', '.join(bad)} must be a real number")
    return out


def _require_positive(**values: object) -> list[float]:
    """NB-07: return the inputs as floats; ValueError unless finite and > 0.

    A zero or negative rule input yields a zero or negative requirement, and an
    infinite stress or yield drives the requirement to zero; the rule check is
    not evaluated on such inputs.
    """
    out = _require_real(**values)
    bad = [name for name, value in zip(values, out)
           if not (math.isfinite(value) and value > 0)]
    if bad:
        raise ValueError(f"{', '.join(bad)} must be finite and > 0")
    return out


def _require_finite_nonnegative(**values: object) -> list[float]:
    """Return the inputs as floats; ValueError unless finite and >= 0."""
    out = _require_real(**values)
    bad = [name for name, value in zip(values, out)
           if not (math.isfinite(value) and value >= 0)]
    if bad:
        raise ValueError(f"{', '.join(bad)} must be finite and >= 0")
    return out


def material_factor_f1(yield_mpa: float) -> float:
    """DNV 2011 Pt.3 Ch.1 Sec.2 B203 material factor ``f1``.

    Tabulated values at 235 / 265 / 315 / 355 / 390 N/mm^2, and 1.35 at 335
    N/mm^2 (A34 steel). A steel takes the f1 of the highest tabulated yield
    not above its ReH (B201: a strength group is "yield point not less than"
    its value), so 314 N/mm^2 gives 1.08 (NV-27) and 325 gives 1.28 (NV-32).
    Above 390 it is held at 1.47, so no credit is taken beyond NV-40. Below
    235 it is ``ReH/235`` (< 1.0, as on main; such steel is outside B203).
    """
    (reh,) = _require_positive(yield_mpa=yield_mpa)
    if reh < _F1_TABLE[0][0]:
        return reh / 235.0
    f1 = _F1_TABLE[0][1]
    for r, f in _F1_TABLE:
        if reh >= r:
            f1 = f
    return f1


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
    length, reh = _require_positive(length_m=length_m, yield_mpa=yield_mpa)
    (tk,) = _require_finite_nonnegative(corrosion_mm=corrosion_mm)
    key = location.strip().lower()
    if key not in _MIN_THICKNESS_COEFF:
        raise KeyError(
            f"Unknown location {location!r}; choose from "
            f"{sorted(_MIN_THICKNESS_COEFF)}")
    a, b = _MIN_THICKNESS_COEFF[key]
    if t0_mm is not None:
        if key != "inner_bottom":
            raise ValueError("t0_mm applies to location 'inner_bottom' only")
        (t0,) = _require_real(t0_mm=t0_mm)
        if t0 not in _INNER_BOTTOM_T0_MM:
            raise ValueError(
                f"t0_mm must be one of {_INNER_BOTTOM_T0_MM} (Sec.6 C402)")
        a = t0
    l1 = min(length, _L1_MAX_M)
    return a + b * l1 / math.sqrt(material_factor_f1(reh)) + tk


def plate_aspect_factor(spacing_m: float, span_m: float) -> float:
    """DNV plate aspect factor ``k_a = (1.1 - 0.25 s/l)^2``, capped at 1.0."""
    s, l = _require_positive(spacing_m=spacing_m, span_m=span_m)
    if s > l:
        raise ValueError("plate spacing must not exceed span")
    return min(1.0, (1.1 - 0.25 * s / l) ** 2)


def plate_thickness_for_pressure(
    spacing_m: float, span_m: float, pressure_kn_m2: float,
    permissible_mpa: float, *, corrosion_mm: float = 0.0,
) -> float:
    """DNV plate thickness for lateral pressure (mm).

    ``t = 15.8 * k_a * s * sqrt(p) / sqrt(sigma) + t_k``.
    """
    s, l, p, sigma = _require_positive(
        spacing_m=spacing_m, span_m=span_m, pressure_kn_m2=pressure_kn_m2,
        permissible_mpa=permissible_mpa)
    (tk,) = _require_finite_nonnegative(corrosion_mm=corrosion_mm)
    ka = plate_aspect_factor(s, l)
    return 15.8 * ka * s * math.sqrt(p) / math.sqrt(sigma) + tk


def required_section_modulus(
    spacing_m: float, span_m: float, pressure_kn_m2: float,
    permissible_mpa: float, *, m_factor: float = _M_CLAMPED,
) -> float:
    """Minimum stiffener section modulus for lateral pressure (cm^3).

    ``Z = 1000 * p * s * l^2 / (m * sigma)`` (m = 12 clamped / 8 simply
    supported).
    """
    s, l, p, sigma, m = _require_positive(
        spacing_m=spacing_m, span_m=span_m, pressure_kn_m2=pressure_kn_m2,
        permissible_mpa=permissible_mpa, m_factor=m_factor)
    return 1000.0 * p * s * l ** 2 / (m * sigma)


# ---------------------------------------------------------------------------
# Pass/fail checks (compliance-style dicts)
# ---------------------------------------------------------------------------
def check_minimum_plate_thickness(
    actual_t_mm: float, length_m: float, location: str,
    yield_mpa: float = 235.0, *, t0_mm: float | None = None,
) -> dict:
    """Check actual plate thickness against the location minimum."""
    (actual,) = _require_finite_nonnegative(actual_t_mm=actual_t_mm)
    req = minimum_plate_thickness(length_m, location, yield_mpa, t0_mm=t0_mm)
    return {"name": f"Minimum plate thickness ({location})",
            "code": CODE_REFERENCE, "pass": bool(within_limit(req, actual)),
            "value": round(actual, 2), "required": round(req, 2),
            "unit": "mm"}


def check_plate_thickness_pressure(
    actual_t_mm: float, spacing_m: float, span_m: float, pressure_kn_m2: float,
    permissible_mpa: float, *, corrosion_mm: float = 0.0,
) -> dict:
    """Check actual plate thickness against the lateral-pressure requirement."""
    (actual,) = _require_finite_nonnegative(actual_t_mm=actual_t_mm)
    req = plate_thickness_for_pressure(
        spacing_m, span_m, pressure_kn_m2, permissible_mpa,
        corrosion_mm=corrosion_mm)
    return {"name": "Plate thickness (lateral pressure)",
            "code": CODE_REFERENCE, "pass": bool(within_limit(req, actual)),
            "value": round(actual, 2), "required": round(req, 2),
            "unit": "mm"}


def check_stiffener_section_modulus(
    actual_z_cm3: float, spacing_m: float, span_m: float, pressure_kn_m2: float,
    permissible_mpa: float, *, m_factor: float = _M_CLAMPED,
) -> dict:
    """Check actual stiffener section modulus against the rule minimum."""
    (actual,) = _require_finite_nonnegative(actual_z_cm3=actual_z_cm3)
    req = required_section_modulus(
        spacing_m, span_m, pressure_kn_m2, permissible_mpa, m_factor=m_factor)
    return {"name": "Stiffener section modulus", "code": CODE_REFERENCE,
            "pass": bool(within_limit(req, actual)),
            "value": round(actual, 1), "required": round(req, 1),
            "unit": "cm³"}
