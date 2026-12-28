"""Unstiffened plate in longitudinal compression: DNV Classification Note 30.1 and DNV-RP-C201.

Both methods are functions of ``digitalmodel.infrastructure.calculations.plate_buckling``:

* DNV Classification Note 30.1, Sec. 3.3.6 elastic stress k pi^2 E / (12 (1 - nu^2)) (t/b)^2
  with k = 4 (simply supported), reduced slenderness sqrt(f_y / sigma_E) (Sec. 3.3.1) and
  characteristic resistance f_y / sqrt(1 + lambda^4) below lambda = 1, else
  f_y / (sqrt(2) lambda) (Sec. 3.3.4). The clauses are those recorded in
  ``plate_buckling_combined`` from a legacy engineering workbook; the edition is not
  stated there and the method has not been checked against the Classification Note.
* DNV-RP-C201 Sec. 6.2: lambda_p = 0.525 (b/t) sqrt(f_y/E); C_x = 1 up to 0.673,
  else (lambda_p - 0.22) / lambda_p^2; resistance C_x f_y / gamma_M.

The material factor is one shared input; it is passed to the C201 function and divides
the Classification Note resistance, so it causes no spread. Simply supported edges only.
"""
from __future__ import annotations

from typing import Any, Mapping

from .core import MATERIAL_FACTOR, REQUIRED, RESISTANCE, RESULT, CodeEntry, CodeRun, ModuleEntry, OtherCode, Step

_MODULE = "digitalmodel.infrastructure.calculations.plate_buckling"
CN301 = "DNV Classification Note 30.1"
C201 = "DNV-RP-C201"
_MPA = 1e6

INPUTS: dict[str, Any] = {"breadth_mm": REQUIRED, "thickness_mm": REQUIRED, "yield_strength_mpa": REQUIRED,
                          "youngs_modulus_mpa": 210_000.0, "poissons_ratio": 0.3, "applied_stress_mpa": REQUIRED,
                          "material_factor": 1.15}
UNITS = {"breadth_mm": "mm", "thickness_mm": "mm", "yield_strength_mpa": "MPa", "youngs_modulus_mpa": "MPa",
         "poissons_ratio": "-", "applied_stress_mpa": "MPa (compression positive)", "material_factor": "-"}


def check_inputs(inputs: Mapping[str, Any]) -> None:
    from .core import _number

    for name in ("breadth_mm", "thickness_mm", "yield_strength_mpa", "youngs_modulus_mpa", "applied_stress_mpa"):
        if not _number(name, inputs[name]) > 0:
            raise ValueError(f"{name} must be positive")
    if not 0 < _number("poissons_ratio", inputs["poissons_ratio"]) < 0.5:
        raise ValueError("poissons_ratio must be between 0 and 0.5")
    if not _number("material_factor", inputs["material_factor"]) >= 1.0:
        raise ValueError("material_factor must be at least 1.0")
    if not inputs["thickness_mm"] < inputs["breadth_mm"]:
        raise ValueError("thickness_mm must be less than breadth_mm")


def _characteristic(code: str, inputs: Mapping[str, Any]) -> tuple[float, float, dict[str, Step], str]:
    from digitalmodel.infrastructure.calculations import plate_buckling as pb

    fy, e = inputs["yield_strength_mpa"] * _MPA, inputs["youngs_modulus_mpa"] * _MPA
    t, b = inputs["thickness_mm"] / 1000, inputs["breadth_mm"] / 1000
    if code == CN301:
        # The length does not enter: k = 4 for simply supported edges at every aspect ratio.
        sigma_e = pb.ElasticBucklingCalculator().calculate_longitudinal_buckling_stress(
            e, inputs["poissons_ratio"], t, b, b, pb.PlateEdgeCondition.SIMPLY_SUPPORTED)
        lam = pb.SlendernessCalculator.calculate_slenderness_ratio(fy, sigma_e)
        f_k = pb.UltimateStrengthCalculator.calculate_characteristic_resistance_ultimate(fy, lam)
        branch = "f_y / sqrt(1 + lambda^4)" if lam < 1.0 else "f_y / (sqrt(2) lambda)"
        steps = {"elastic buckling stress": Step(sigma_e / _MPA, RESULT, "MPa"),
                 "reduced slenderness": Step(lam, RESULT)}
        basis = (f"{CN301}, Sec. 3.3.6, 3.3.1 and 3.3.4 ({branch}), as recorded from a legacy engineering "
                 "workbook; edition not stated and not verified against the Classification Note")
        return f_k, lam, steps, basis
    lam_p = 0.525 * (b / t) * (fy / e) ** 0.5
    f_k = pb.UltimateStrengthCalculator.calculate_dnv_longitudinal_resistance(fy, e, t, b, 1.0)
    branch = "C_x = 1" if lam_p <= 0.673 else "C_x = (lambda_p - 0.22) / lambda_p^2"
    steps = {"reduced slenderness": Step(lam_p, RESULT)}
    return f_k, lam_p, steps, f"{C201}, Sec. 6.2 ({branch}); edition not stated in the module"


def run(code: str):
    def calculate(inputs: Mapping[str, Any]) -> CodeRun:
        from digitalmodel.common.limits import within_limit
        from digitalmodel.infrastructure.calculations import plate_buckling as pb

        f_k, _, steps, basis = _characteristic(code, inputs)
        gamma = inputs["material_factor"]
        if code == C201:
            f_d = pb.UltimateStrengthCalculator.calculate_dnv_longitudinal_resistance(
                inputs["yield_strength_mpa"] * _MPA, inputs["youngs_modulus_mpa"] * _MPA,
                inputs["thickness_mm"] / 1000, inputs["breadth_mm"] / 1000, gamma)
        else:
            f_d = f_k / gamma
        utilisation = inputs["applied_stress_mpa"] * _MPA / f_d
        steps = {**steps,
                 "characteristic resistance over yield": Step(f_k / (inputs["yield_strength_mpa"] * _MPA), RESISTANCE),
                 "characteristic resistance": Step(f_k / _MPA, RESULT, "MPa"),
                 "material factor": Step(gamma, MATERIAL_FACTOR),
                 "design resistance": Step(f_d / _MPA, RESULT, "MPa")}
        return CodeRun(utilisation, bool(within_limit(utilisation, 1.0)), steps, basis)
    return calculate


PLATE_LONGITUDINAL_BUCKLING = ModuleEntry(
    module="plate_longitudinal_buckling",
    title="Unstiffened plate in longitudinal compression: utilisation of the buckling resistance",
    quantity="utilisation of the plate buckling check", unit="-", higher_is_more_onerous=True,
    source_modules=(_MODULE,),
    shared_inputs=INPUTS, input_units=UNITS,
    codes=(
        CodeEntry(CN301, f"{_MODULE}.UltimateStrengthCalculator.calculate_characteristic_resistance_ultimate",
                  run(CN301), "characteristic resistance over a shared material factor"),
        CodeEntry(C201, f"{_MODULE}.UltimateStrengthCalculator.calculate_dnv_longitudinal_resistance",
                  run(C201), "partial factors (LRFD)"),
    ),
    other_codes=(OtherCode("DNV-RP-C201 stiffened panel (Sec. 7)", "a stiffened-panel check; it is the "
                                                                   "structural.structural_analysis.panel_buckling "
                                                                   "module, not an unstiffened plate"),
                 OtherCode("EN 1993-1-5", "no plate buckling function in digitalmodel"),
                 OtherCode("Clamped edges", "the C201 function has no clamped case")),
    note="The same plate, yield and applied stress go through both methods, with the material factor shared. "
         "C201 reduces the yield by C_x = (lambda_p - 0.22) / lambda_p^2 (the Winter curve) above lambda_p = 0.673; "
         "the Classification Note, as recorded, by 1 / sqrt(1 + lambda^4) below lambda = 1 and 1 / (sqrt(2) lambda) "
         "above. Both the reduction and the slenderness formulas contribute to the spread. C201 uses 0.525, "
         "while the Classification Note coefficient sqrt(3 (1 - nu^2)) / pi varies with Poisson’s ratio. "
         "The Classification Note rows rest on clauses recorded from "
         "a legacy workbook and not checked against the standard; treat its value as the workbook's method. "
         "Simply supported edges and uniform longitudinal compression only.",
    check_inputs=check_inputs,
)
