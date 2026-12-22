"""Coated submarine pipeline with bracelet anodes: net anode mass through the two DNV-RP-F103 editions held.

``digitalmodel.cathodic_protection.dnv_rp_f103.design_bracelet_cp`` runs one
pipeline with the tables of each edition:

* DNV-RP-F103 (October 2010): Table 5-1 mean current density, Table A.1 and A.2
  coating breakdown constants, DNV-RP-B401 Table 10-6 capacity and 10-8 utilisation.
* DNVGL-RP-F103 (September 2019, amended May 2021): Table 6-2, Table A-1 and A-2,
  Table 6-3 capacity and [6.4.2] utilisation.

The field-joint systems are numbered differently in the two editions, so each
edition takes its own field-joint id as an input. The runners call the function
and apply nothing of their own.
"""
from __future__ import annotations

from typing import Any, Mapping

from .core import DEFAULT_VALUE, MATERIAL_FACTOR, REQUIRED, RESULT, CodeEntry, CodeRun, ModuleEntry, OtherCode, Step

_FUNCTION = "digitalmodel.cathodic_protection.dnv_rp_f103.design_bracelet_cp"
F103_2010 = "DNV-RP-F103 (2010)"
F103_2019 = "DNVGL-RP-F103 (2019, amended 2021)"
_EDITION = {F103_2010: "2010", F103_2019: "2019"}

INPUTS: dict[str, Any] = {
    "outer_diameter_m": REQUIRED, "wall_thickness_m": REQUIRED, "length_m": REQUIRED,
    "linepipe_coating": "three_layer_fbe_pp", "concrete_weight_coating": False,
    "field_joint_area_fraction": 0.0, "field_joint_coating_2010": "3C", "field_joint_coating_2019": "2C(2)",
    "exposure": "Non-Buried", "fluid_temperature_c": REQUIRED, "design_life_years": REQUIRED,
    "bracelet_net_mass_kg": REQUIRED, "bracelet_length_m": REQUIRED, "bracelet_thickness_m": REQUIRED,
    "provided_net_mass_kg": None,
}
UNITS = {"outer_diameter_m": "m", "wall_thickness_m": "m", "length_m": "m", "linepipe_coating": "Table A.1 / A-1",
         "concrete_weight_coating": "-", "field_joint_area_fraction": "-",
         "field_joint_coating_2010": "2010 Table A.2 id", "field_joint_coating_2019": "2019 Table A-2 id",
         "exposure": "Table 5-1 / 6-2", "fluid_temperature_c": "degC", "design_life_years": "years",
         "bracelet_net_mass_kg": "kg", "bracelet_length_m": "m", "bracelet_thickness_m": "m",
         "provided_net_mass_kg": "kg"}


def check_inputs(inputs: Mapping[str, Any]) -> None:
    from digitalmodel.cathodic_protection.f103_tables import (
        Exposure, FieldJointCoating, FieldJointCoating2019, LinepipeCoating,
    )
    from .core import _number

    for name, enum in (("linepipe_coating", LinepipeCoating), ("field_joint_coating_2010", FieldJointCoating),
                       ("field_joint_coating_2019", FieldJointCoating2019), ("exposure", Exposure)):
        allowed = [m.value for m in enum]
        if inputs[name] not in allowed:
            raise ValueError(f"{name} must be one of {allowed}")
    if not isinstance(inputs["concrete_weight_coating"], bool):
        raise ValueError("concrete_weight_coating must be True or False")
    if not 0 <= _number("field_joint_area_fraction", inputs["field_joint_area_fraction"]) < 1:
        raise ValueError("field_joint_area_fraction must be from 0 to below 1")
    _number("fluid_temperature_c", inputs["fluid_temperature_c"])
    for name in ("outer_diameter_m", "wall_thickness_m", "length_m", "design_life_years", "bracelet_net_mass_kg",
                 "bracelet_length_m", "bracelet_thickness_m"):
        if not _number(name, inputs[name]) > 0:
            raise ValueError(f"{name} must be positive")
    provided = inputs["provided_net_mass_kg"]
    if provided is not None and not _number("provided_net_mass_kg", provided) > 0:
        raise ValueError("provided_net_mass_kg must be positive or None")


def run(code: str):
    def calculate(inputs: Mapping[str, Any]) -> CodeRun:
        from digitalmodel.cathodic_protection.dnv_rp_f103 import BraceletDesignInput, design_bracelet_cp
        from digitalmodel.cathodic_protection.f103_tables import FieldJointCoating, FieldJointCoating2019
        from digitalmodel.common.limits import within_limit

        edition = _EDITION[code]
        fjc = (FieldJointCoating(inputs["field_joint_coating_2010"]) if edition == "2010"
               else FieldJointCoating2019(inputs["field_joint_coating_2019"]))
        design = {k: inputs[k] for k in ("outer_diameter_m", "wall_thickness_m", "length_m", "linepipe_coating",
                                         "concrete_weight_coating", "field_joint_area_fraction", "exposure",
                                         "fluid_temperature_c", "design_life_years", "bracelet_net_mass_kg",
                                         "bracelet_length_m", "bracelet_thickness_m")}
        out = design_bracelet_cp(BraceletDesignInput(**design, field_joint_coating=fjc), edition)
        steps = {
            "mean current density": Step(out.mean_current_density_A_m2, DEFAULT_VALUE, "A/m2"),
            "mean breakdown factor, linepipe": Step(out.f_cm_linepipe, DEFAULT_VALUE),
            "mean breakdown factor, field joint": Step(out.f_cm_field_joint, DEFAULT_VALUE),
            "anode capacity": Step(out.anode_capacity_Ah_kg, MATERIAL_FACTOR, "Ah/kg"),
            "utilisation factor": Step(out.utilisation_factor, MATERIAL_FACTOR),
            "mean current demand": Step(out.mean_current_demand_A, RESULT, "A"),
            "final current demand": Step(out.final_current_demand_A, RESULT, "A"),
        }
        provided = inputs["provided_net_mass_kg"]
        verdict = None if provided is None else bool(within_limit(out.total_net_mass_kg, provided))
        notes = (f"tables: {'; '.join(out.citations)}", f"provenance: {out.provenance}",
                 f"{out.number_of_anodes} bracelets of {inputs['bracelet_net_mass_kg']:g} kg "
                 f"({out.governing_case} case governs)")
        if provided is None:
            notes += ("no provided_net_mass_kg given, so no verdict",)
        return CodeRun(out.total_net_mass_kg, verdict, steps, out.standard, notes)
    return calculate


BRACELET_ANODE_MASS = ModuleEntry(
    module="bracelet_anode_mass",
    title="Coated submarine pipeline with bracelet anodes: net anode mass for the design life",
    quantity="required net anode mass", unit="kg", higher_is_more_onerous=True,
    source_modules=("digitalmodel.cathodic_protection.dnv_rp_f103", "digitalmodel.cathodic_protection.f103_tables"),
    shared_inputs=INPUTS, input_units=UNITS,
    codes=tuple(CodeEntry(code, _FUNCTION, run(code), "tabulated design values") for code in (F103_2010, F103_2019)),
    other_codes=(OtherCode("ISO 15589-2 (2004)", "cathodic_protection.iso_15589_2 holds no coating breakdown table, "
                                                 "so it cannot run the same coated pipeline; its anode mass for a "
                                                 "given breakdown factor is in the cathodic_protection entry"),
                 OtherCode("DNVGL-RP-F103 (July 2016)", "not on file; normalize_f103_edition maps it to the 2019 "
                                                        "print, which carries the same tables")),
    note="The same pipeline, coating, field joints and bracelets go through the tables of each edition. For "
         "three-layer FBE/PP linepipe the coating breakdown constants and, at ambient anode temperature, the anode "
         "capacity and utilisation are the same in both editions, so the spread is the mean current density of "
         "Table 5-1 (2010) against Table 6-2 (2019). The 2019 table splits the 2010 band of 50 degC and below at "
         "25 degC and raises the density above 25 degC. The field-joint system is an input per edition, because the "
         "two editions number the systems differently; the defaults (2010 3C, 2019 2C(2)) are both FBE with a PP "
         "heat-shrink sleeve. A provided mass passes when it is at least the required net mass.",
    check_inputs=check_inputs,
)
