"""Axial compression of one tubular column by the two column checks held in digitalmodel.

API RP 2A-WSD (21st edition) Sec. 3.2.2 is
``structural.jacket_topside.member_checks.axial_compression_uc`` (kips, inches,
ksi). EN 1993-1-1 (2005) 6.3.1 is
``structural.structural_analysis.buckling.ColumnBucklingAnalyzer.check_column_buckling``
(N, mm, MPa). The same tube, effective length, yield strength, Young's modulus
and unfactored axial force go to both. API checks the unfactored stress against
its allowable; EN 1993-1-1 checks the force times the load factor against
chi A fy / gamma_M1. The runners convert units and split each code's own
equation into its strength and factor terms; they apply no factor of their own.
"""
from __future__ import annotations

import math
from typing import Any, Mapping

from digitalmodel.common.validate import positive

from .core import (DEFAULT_VALUE, LOAD_FACTOR, MATERIAL_FACTOR, REQUIRED, RESISTANCE, RESULT, CodeEntry, CodeRun,
                   ModuleEntry, NotAvailable, OtherCode, Step, resolve_inputs)

MPA_PER_KSI = 6.894757293168361
API = "API RP 2A-WSD (21st edition)"
EC3 = "EN 1993-1-1 (2005)"
_API_FN = "digitalmodel.structural.jacket_topside.member_checks.axial_compression_uc"
_EC3_FN = "digitalmodel.structural.structural_analysis.buckling.ColumnBucklingAnalyzer.check_column_buckling"


def _curve(inputs: Mapping[str, Any]) -> str:
    """Select the EC3 curve for positive finite real wall thickness and yield strength.

    Accept hot_finished or cold_formed and either auto or the product grade
    S460NH or S460NLH. A named product requires its tabulated minimum yield.
    """
    route = inputs["manufacturing_route"]
    if not isinstance(route, str) or route not in ("hot_finished", "cold_formed"):
        raise ValueError("manufacturing_route must be hot_finished or cold_formed")
    grade = inputs.get("steel_grade", "auto")
    if not isinstance(grade, str) or grade not in ("auto", "S460NH", "S460NLH"):
        raise ValueError("steel_grade must be auto, S460NH or S460NLH")
    fy = positive("yield_strength_mpa", inputs["yield_strength_mpa"])
    t = positive("wall_thickness_mm", inputs["wall_thickness_mm"])

    # SCI P432 Tables 3.4 and 3.5 give product minima for S460NH/NLH.
    product_fy = 460 if t <= 16 else 440 if t <= 40 else 430
    if grade == "auto":
        # Preserve the nominal 460 MPa and 430 MPa through 80 mm assumptions.
        # P432 only establishes hot-finished product strengths through 65 mm.
        s460 = fy == 460 or (t <= 80 and fy == product_fy)
    else:
        max_wall = 40 if route == "cold_formed" else 65
        if t > max_wall:
            raise ValueError(f"steel_grade {grade} has no {route} product data above {max_wall} mm")
        if fy != product_fy:
            raise ValueError(f"steel_grade {grade} requires yield_strength_mpa {product_fy} at this thickness")
        s460 = True
    if route == "cold_formed":
        return "c"
    return "a0" if s460 else "a"


INPUTS: dict[str, Any] = {
    "outside_diameter_mm": REQUIRED, "wall_thickness_mm": REQUIRED, "effective_length_m": REQUIRED,
    "yield_strength_mpa": REQUIRED, "youngs_modulus_mpa": 210_000.0, "axial_force_kn": REQUIRED,
    "ec3_load_factor": 1.35, "manufacturing_route": "hot_finished", "steel_grade": "auto",
    "ec3_buckling_curve": "auto", "ec3_gamma_m1": 1.0,
}
UNITS = {"outside_diameter_mm": "mm", "wall_thickness_mm": "mm", "effective_length_m": "m",
         "yield_strength_mpa": "MPa", "youngs_modulus_mpa": "MPa", "axial_force_kn": "kN (unfactored)",
         "manufacturing_route": "-", "steel_grade": "-", "ec3_load_factor": "-",
         "ec3_buckling_curve": "EN 1993-1-1 Table 6.2", "ec3_gamma_m1": "-"}


def check_inputs(inputs: Mapping[str, Any]) -> None:
    """Validate the resolved copy. All numbers are positive finite real scalars, with 2t < D.

    Route is hot_finished or cold_formed. Grade is auto, S460NH or S460NLH.
    An explicit curve must match the route and grade, otherwise use auto.
    """
    try:
        numbers = {name: positive(name, inputs[name]) for name, default in INPUTS.items()
                   if not isinstance(default, str)}
    except TypeError as exc:
        raise ValueError(str(exc)) from exc
    if numbers["wall_thickness_mm"] >= numbers["outside_diameter_mm"] / 2:
        raise ValueError("wall_thickness_mm must be less than half outside_diameter_mm")
    curve = _curve(inputs)
    requested = inputs["ec3_buckling_curve"]
    if not isinstance(requested, str) or requested not in ("auto", curve):
        raise ValueError(f"ec3_buckling_curve must be {curve} for this route, grade and yield strength")
    # resolve_inputs supplies a fresh dict. Both codes need floats before taking
    # section powers or converting loads, which can overflow narrow NumPy integers.
    if isinstance(inputs, dict):
        inputs.update(numbers)


def _section(inputs: Mapping[str, Any]) -> tuple[float, float, float]:
    d, t = inputs["outside_diameter_mm"], inputs["wall_thickness_mm"]
    di = d - 2 * t
    area = math.pi / 4 * (d**2 - di**2)
    inertia = math.pi / 64 * (d**4 - di**4)
    return area, inertia, math.sqrt(inertia / area)


def _steps(strength: float, factor: float, load: float, fy: float, slenderness: float, stress: float,
           allowable: float) -> dict[str, Step]:
    return {
        "column strength over yield": Step(strength, RESISTANCE),
        "safety or partial resistance factor": Step(factor, MATERIAL_FACTOR),
        "load factor": Step(load, LOAD_FACTOR),
        "yield strength used": Step(fy, DEFAULT_VALUE, "MPa"),
        "slenderness KL/r": Step(slenderness, RESULT),
        "axial stress checked": Step(stress, RESULT, "MPa"),
        "allowable or design axial stress": Step(allowable, RESULT, "MPa"),
    }


def api_2a_wsd(inputs: Mapping[str, Any]) -> CodeRun:
    from digitalmodel.structural.jacket_topside.member_checks import MAX_DT_RATIO, TubularSection, axial_compression_uc

    area, _, _ = _section(inputs)
    d, t = inputs["outside_diameter_mm"], inputs["wall_thickness_mm"]
    diameter, wall = d / 25.4, t / 25.4
    # Preserve the inclusive API boundary when rounding the two lengths to inches.
    if d / t <= MAX_DT_RATIO < diameter / wall:
        wall = math.nextafter(wall, math.inf)
    section = TubularSection(outer_diameter=diameter, wall_thickness=wall,
                             yield_strength=inputs["yield_strength_mpa"] / MPA_PER_KSI,
                             elastic_modulus=inputs["youngs_modulus_mpa"] / MPA_PER_KSI,
                             effective_length=inputs["effective_length_m"] * 1000 / 25.4)
    stress_mpa = inputs["axial_force_kn"] * 1000 / area
    try:
        res = axial_compression_uc(section, stress_mpa / MPA_PER_KSI)
    except ValueError as exc:
        raise NotAvailable(str(exc)) from exc
    det = res.details
    sl, cc, fy_eff = det["slenderness"], det["Cc"], det["Fy_eff"]
    if sl < cc:  # Eq. 3.2.2-1: numerator is the column strength, denominator the safety factor
        ratio = sl / cc
        strength, factor = 1 - ratio**2 / 2, 5 / 3 + 3 * ratio / 8 - ratio**3 / 8
    else:  # Eq. 3.2.2-2: Euler stress over 23/12
        strength, factor = math.pi**2 * section.elastic_modulus / sl**2 / fy_eff, 23 / 12
    if not math.isclose(strength * fy_eff / factor, det["Fa"], rel_tol=1e-9):
        raise RuntimeError("the split of API RP 2A-WSD Fa into strength and safety factor does not match Fa")
    notes = (f"Eq. {det['equation']} ({det['range']}); Cc = {cc:.4g}; D/t = {section.dt_ratio:.4g}"
             + ("; D/t above 60: the local buckling stress replaces Fy (3.2.2.b)" if section.dt_ratio > 60 else ""),
             "basic allowable stress, no one-third increase; unfactored axial force")
    return CodeRun(res.unity_check, res.passes,
                   _steps(strength, factor, 1.0, fy_eff * MPA_PER_KSI, sl, stress_mpa, det["Fa"] * MPA_PER_KSI),
                   f"{API}, Sec. 3.2.2, Eq. 3.2.2-1 to 3.2.2-4 ({_API_FN})", notes)


def en_1993_1_1(inputs: Mapping[str, Any]) -> CodeRun:
    """Check one tube in the check_inputs domain, limited to EC3 section classes 1 to 3."""
    from digitalmodel.structural.structural_analysis.buckling import ColumnBucklingAnalyzer
    from digitalmodel.structural.structural_analysis.models import MaterialProperties

    inputs = resolve_inputs(TUBULAR_COLUMN, inputs)
    fy, d, t = inputs["yield_strength_mpa"], inputs["outside_diameter_mm"], inputs["wall_thickness_mm"]
    limit = 90 * 235 / fy  # EN 1993-1-1 Table 5.2, class 3 limit for a tube in compression: d/t <= 90 eps^2
    if d / t > limit:
        raise NotAvailable(f"d/t = {d / t:.4g} is above 90 eps^2 = {limit:.4g}. A class 4 tube (EN 1993-1-1 "
                           "Table 5.2) requires shell verification under EN 1993-1-6")
    area, inertia, radius = _section(inputs)
    # ultimate_strength and density are not used by the column check; MaterialProperties requires them.
    material = MaterialProperties(yield_strength=fy, ultimate_strength=fy, youngs_modulus=inputs["youngs_modulus_mpa"],
                                  poissons_ratio=0.3, density=7850.0)
    gamma_f, gamma_m = inputs["ec3_load_factor"], inputs["ec3_gamma_m1"]
    design_force = gamma_f * inputs["axial_force_kn"] * 1000
    curve = _curve(inputs)
    res = ColumnBucklingAnalyzer(material).check_column_buckling(
        design_force, area, inertia, inputs["effective_length_m"] * 1000, curve, gamma_m)
    chi = res.critical_stress * gamma_m / fy
    grade = inputs["steel_grade"]
    if grade == "auto":
        grade = "S460 assumed from yield and wall thickness" if curve == "a0" else "grade unspecified"
    else:
        table = "3.4" if curve == "c" else "3.5"
        grade = f"{grade}, SCI P432 Table {table}"
    route = inputs["manufacturing_route"].replace("_", "-")
    notes = (f"buckling curve {curve} (Table 6.2, {route}, {grade}); "
             f"chi = {chi:.4g}; d/t = {d / t:.4g} against the class 3 limit {limit:.4g}",
             f"load factor {gamma_f:g} on the unfactored force (an input: EN 1990 Table A1.2(B) recommends 1.35 "
             "for permanent and 1.5 for variable actions; the national annex sets it)",
             f"gamma_M1 = {gamma_m:g} (EN 1993-1-1 6.1 recommends 1.00; the national annex sets it)")
    return CodeRun(res.utilization, bool(res.passes),
                   _steps(chi, gamma_m, gamma_f, fy, inputs["effective_length_m"] * 1000 / radius,
                          design_force / area, res.critical_stress),
                   f"{EC3}, resistance 6.3.1.1(3), eq. 6.47, reduction factor 6.3.1.2(1), eq. 6.49, "
                   f"slenderness 6.3.1.3(1), eq. 6.50 ({_EC3_FN})", notes)


TUBULAR_COLUMN = ModuleEntry(
    module="tubular_column_compression",
    title="Tubular column in axial compression: column buckling utilisation",
    quantity="utilisation of the column buckling check", unit="-", higher_is_more_onerous=True,
    source_modules=("digitalmodel.structural.jacket_topside.member_checks",
                    "digitalmodel.structural.structural_analysis.buckling"),
    shared_inputs=INPUTS, input_units=UNITS,
    codes=(
        CodeEntry(API, _API_FN, api_2a_wsd, "one safety factor on the column strength (WSD)"),
        CodeEntry(EC3, _EC3_FN, en_1993_1_1, "load factor and partial resistance factor (LRFD)"),
    ),
    other_codes=(
        OtherCode("ISO 19902 (2007) 13.2.3", "no function in digitalmodel"),
        OtherCode("NORSOK N-004 (2004) 6.3.3", "no function in digitalmodel"),
        OtherCode("API RP 2A-LRFD (1993)", "no function in digitalmodel"),
        OtherCode("AISC 360", "no tubular column function in digitalmodel"),
    ),
    note="One tube, effective length, yield, Young's modulus and unfactored axial force through both. API RP "
         "2A-WSD divides the column strength by a safety factor of 1.67 to 1.92 and checks the unfactored stress. "
         "EN 1993-1-1 reduces yield by chi on the chosen buckling curve and divides by gamma_M1, and multiplies "
         "the force by the load factor, which is an input. Young's modulus is shared (210 000 MPa by default; "
         "API's own default 29 000 ksi is 199 948 MPa). Local buckling: API replaces Fy above D/t = 60; "
         "EN 1993-1-1 is run for class 1 to 3 tubes only.",
    check_inputs=check_inputs,
)
