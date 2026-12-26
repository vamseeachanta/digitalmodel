"""Allowable operating pressure of a pipe with one blunt corrosion defect, by three methods held in asset_integrity.

ASME B31G (2012) original and modified (0.85 dL) and DNV-RP-F101 Part B take the
same pipe, defect and design factor. The functions work in inches and psi; the
runners convert and apply no factor, limit or default of their own. The design
factor F is one shared input: B31G divides the failure pressure by 1/F and
DNV-RP-F101 Part B takes it as F2 beside its own modelling factor F1 = 0.9.
"""
from __future__ import annotations

from typing import Any, Mapping

from .core import (DEFAULT_VALUE, LOAD_FACTOR, REQUIRED, RESISTANCE, RESULT, CodeEntry, CodeRun, ModuleEntry,
                   OtherCode, Step, _number)

MM_PER_IN = 25.4
PSI_PER_MPA = 1e6 / 6894.757293168361  # 1 psi = 6894.757 Pa (exact inch and pound)
B31G_ORIGINAL = "ASME B31G (2012), original"
B31G_MODIFIED = "ASME B31G (2012), modified (0.85 dL)"
F101_PART_B = "DNV-RP-F101 (2010), Part B"
_ASME = "digitalmodel.asset_integrity.corroded_pipe"
_DNV = "digitalmodel.asset_integrity.dnv_rp_f101"

INPUTS: dict[str, Any] = {
    "outside_diameter_mm": REQUIRED, "wall_thickness_mm": REQUIRED, "defect_depth_mm": REQUIRED,
    "defect_length_mm": REQUIRED, "smys_mpa": REQUIRED, "smts_mpa": REQUIRED, "design_factor": 0.72,
    "maop_mpa": None,
}
UNITS = {"outside_diameter_mm": "mm", "wall_thickness_mm": "mm", "defect_depth_mm": "mm",
         "defect_length_mm": "mm", "smys_mpa": "MPa", "smts_mpa": "MPa", "design_factor": "-", "maop_mpa": "MPa"}


def check_inputs(inputs: Mapping[str, Any]) -> None:
    for name in INPUTS:
        if name == "maop_mpa" and inputs[name] is None:
            continue
        if not _number(name, inputs[name]) > 0:
            raise ValueError(f"{name} must be positive")
    if not inputs["defect_depth_mm"] < inputs["wall_thickness_mm"]:
        raise ValueError("defect_depth_mm must be less than wall_thickness_mm")
    if not inputs["design_factor"] <= 1.0:
        raise ValueError("design_factor must be above 0 and at most 1")
    if not inputs["smts_mpa"] >= inputs["smys_mpa"]:
        raise ValueError("smts_mpa must be at least smys_mpa")


def _inch(inputs: Mapping[str, Any]) -> tuple[float, float, float, float]:
    # Divide directly. A rounded reciprocal can push z = 20 into the long-flaw regime.
    return tuple(inputs[k] / MM_PER_IN for k in
                 ("outside_diameter_mm", "wall_thickness_mm", "defect_depth_mm", "defect_length_mm"))


def _maop_psi(inputs: Mapping[str, Any]) -> float | None:
    return None if inputs["maop_mpa"] is None else inputs["maop_mpa"] * PSI_PER_MPA


def _mpa(psi: float) -> float:
    return psi / PSI_PER_MPA


def _notes(result, extra: tuple[str, ...] = ()) -> tuple[str, ...]:
    return tuple(result.applicability.notes) + extra


def b31g(method: str):
    def run(inputs: Mapping[str, Any]) -> CodeRun:
        from digitalmodel.asset_integrity import corroded_pipe as cp

        fn = cp.b31g_original if method == "original" else cp.modified_b31g
        D, t, d, L = _inch(inputs)
        res = fn(D, t, d, L, inputs["smys_mpa"] * PSI_PER_MPA, maop_psi=_maop_psi(inputs),
                 smts_psi=inputs["smts_mpa"] * PSI_PER_MPA, safety_factor=1.0 / inputs["design_factor"])
        steps = {
            "flow stress": Step(_mpa(res.flow_stress_psi), RESISTANCE, "MPa"),
            "metal-loss area ratio": Step(res.area_ratio, RESISTANCE),
            "modelling factor": Step(1.0, LOAD_FACTOR),
            "design factor": Step(inputs["design_factor"], LOAD_FACTOR),
            "defect-free pressure": Step(_mpa(res.intact_pressure_psi), RESULT, "MPa"),
            "failure pressure": Step(_mpa(res.failure_pressure_psi), RESULT, "MPa"),
        }
        z = res.details["z"]
        extra = (f"z = L^2/(D t) = {z:.4g}; B31G applies no modelling factor; safe pressure = failure pressure x F",)
        if res.details.get("regime") == "infinite_length":
            extra += ("z above 20: original B31G treats the defect as infinitely long",)
        else:
            steps["bulging factor"] = Step(res.folias_factor, RESISTANCE)
        return CodeRun(_mpa(res.safe_pressure_psi), res.acceptable, steps,
                       f"{res.code_reference}, {'original' if method == 'original' else 'modified (0.85 dL)'} "
                       "method (asset_integrity.corroded_pipe)", _notes(res, extra))
    return run


def f101_part_b(inputs: Mapping[str, Any]) -> CodeRun:
    from digitalmodel.asset_integrity.dnv_rp_f101 import dnv_f101_single_defect

    D, t, d, L = _inch(inputs)
    res = dnv_f101_single_defect(D, t, d, L, inputs["smts_mpa"] * PSI_PER_MPA, maop_psi=_maop_psi(inputs),
                                 operational_usage_factor=inputs["design_factor"])
    steps = {
        "flow stress": Step(_mpa(res.details["f_u_psi"]), RESISTANCE, "MPa"),
        "bulging factor": Step(res.Q, RESISTANCE),
        "metal-loss area ratio": Step(res.d_over_t, RESISTANCE),
        "modelling factor": Step(res.details["modelling_factor"], LOAD_FACTOR),
        "design factor": Step(res.details["operational_usage_factor"], LOAD_FACTOR),
        "defect-free pressure": Step(_mpa(res.intact_pressure_psi), RESULT, "MPa"),
        "failure pressure": Step(_mpa(res.capacity_pressure_psi), RESULT, "MPa"),
    }
    extra = ("flow stress is SMTS; the defect-free pressure is 2 t SMTS / (D - t); safe working pressure = "
             "F1 x F2 x capacity",)
    return CodeRun(_mpa(res.allowable_pressure_psi), res.acceptable, steps, res.details["part_b_basis"],
                   _notes(res, extra))


CORRODED_PIPE_PRESSURE = ModuleEntry(
    module="corroded_pipe_pressure",
    title="Corroded pipe: allowable operating pressure with one blunt metal-loss defect",
    quantity="allowable operating pressure", unit="MPa", higher_is_more_onerous=False,
    source_modules=(_ASME, _DNV),
    shared_inputs=INPUTS, input_units=UNITS,
    codes=(
        CodeEntry(B31G_ORIGINAL, f"{_ASME}.b31g_original", b31g("original"),
                  "one design factor on a failure pressure"),
        CodeEntry(B31G_MODIFIED, f"{_ASME}.modified_b31g", b31g("modified"),
                  "one design factor on a failure pressure"),
        CodeEntry(F101_PART_B, f"{_DNV}.dnv_f101_single_defect", f101_part_b,
                  "modelling factor and design factor on a capacity (allowable stress, Part B)"),
    ),
    other_codes=(
        OtherCode("RSTRENG effective area (ASME B31G (2012) Level 2)",
                  "needs a measured river-bottom depth profile; with one depth and length the profile is not "
                  "established (asset_integrity.corroded_pipe.rstreng_effective_area)"),
        OtherCode("DNV-RP-F101 Part A (partial safety factors)",
                  "needs the sizing accuracy StD[d/t], the sizing method and a safety class; it answers the "
                  "question with inspection uncertainty, which this case does not state (dnv_f101_psf)"),
        OtherCode("API 579-1/ASME FFS-1 Part 5", "takes a thickness grid and a remaining strength factor, not "
                                                 "one depth and length; not run in this entry"),
    ),
    note="The same pipe, defect and design factor F go through each method. Both B31G flow stresses are capped at SMTS. "
         "Original B31G: flow stress 1.1 SMYS, "
         "parabolic area 2/3 d/t, M = sqrt(1 + 0.8 z). Modified B31G: SMYS + 68.95 MPa (10 ksi), 0.85 d/t and a "
         "two-term M. DNV-RP-F101 Part B: SMTS on (D - t), d/t and Q = sqrt(1 + 0.31 z), then F1 = 0.9 times "
         "F2 = F. The spread is the strength basis and bulging factor, then F1. Validity: d/t at most 0.80 for "
         "B31G and 0.85 for DNV-RP-F101; outside it a pass is not established.",
    check_inputs=check_inputs,
)
