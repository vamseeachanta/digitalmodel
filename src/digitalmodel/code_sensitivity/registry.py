"""Registry: for each module, its codes, the inputs they share, and what is not comparable.

A code that answers another question for the case (another scope, safety
philosophy or limit state) carries a reason. It is shown with its value and left
out of the spread. A code of the code-variation study that the module cannot run
is listed under ``other_codes`` with the missing function named.

``PENDING`` lists modules that hold two or more codes and have no entry yet,
with the reason. tests/code_sensitivity/test_registry_coverage.py fails on a
multi-code module that is in neither, and names it.
"""
from __future__ import annotations

from typing import Any, Mapping

from digitalmodel.common.validate import non_negative, positive

from . import runners as r
from .viv import VIV_SCREENING
from .morison import MORISON_MEMBER
from .tank_acceleration import TANK_VERTICAL_ACCELERATION
from .mooring_line_fatigue import MOORING_LINE_FATIGUE
from .corroded_pipe import CORRODED_PIPE_PRESSURE
from .tubular_column import TUBULAR_COLUMN
from .berthing import BERTHING_ENERGY
from .lift_point import LIFT_POINT_TENSION
from .towline import TOWLINE_MBL
from .splash_allowance import SPLASH_CORROSION_ALLOWANCE
from .bracelet_anode import BRACELET_ANODE_MASS
from .plate_buckling import PLATE_LONGITUDINAL_BUCKLING
from .core import REQUIRED, CodeEntry, ModuleEntry, OtherCode, _number

LRFD = "partial factors (LRFD)"
WSD = "one design or usage factor (WSD)"
TABLE = "tabulated design values"

# ---------------------------------------------------------------- pipe wall

RISER_ONLY = {"DNV_ST_F201", "API_RP_2RD", "API_STD_2RD"}
PIPELINE_ONLY = {"ASME_B31_8", "ASME_B31_4", "ISO_13623", "PD_8010_2"}
WALL_CODES = (
    ("DNV_ST_F101", "DNV-ST-F101 (factors of DNV-OS-F101, 2013)", LRFD),
    ("DNV_ST_F101@2005", "DNV-OS-F101 (January 2000, amended October 2005)", LRFD),
    ("API_RP_1111", "API RP 1111", WSD),
    ("ASME_B31_8", "ASME B31.8", WSD),
    ("ASME_B31_4", "ASME B31.4", WSD),
    ("ISO_13623", "ISO 13623", WSD),
    ("PD_8010_2", "PD 8010-2", WSD),
    ("DNV_ST_F201", "DNV-ST-F201", LRFD),
    ("API_RP_2RD", "API RP 2RD", WSD),
    ("API_STD_2RD", "API STD 2RD", WSD),
)


def _scope(code_name: str):
    def reason(inputs: Mapping[str, Any]) -> str | None:
        if inputs["zone"] == "pipeline" and code_name in RISER_ONLY:
            return "riser code; the case is a pipeline (zone = pipeline)"
        if inputs["zone"] == "riser" and code_name in PIPELINE_ONLY:
            return "pipeline code; the case is a riser (zone = riser)"
        return None
    return reason


def _check_wall_numbers(inputs: Mapping[str, Any]) -> None:
    for name in WALL_UNITS:
        if name in inputs:
            _number(name, inputs[name])


def _check_wall(inputs: Mapping[str, Any]) -> None:
    _check_wall_numbers(inputs)
    if inputs["zone"] not in ("pipeline", "riser"):
        raise ValueError("zone must be 'pipeline' or 'riser'")


def _check_required_wall(inputs: Mapping[str, Any]) -> None:
    _check_wall(inputs)
    if not 0 <= inputs.get("fabrication_tolerance", WALL_INPUTS["fabrication_tolerance"]) < 1:
        raise ValueError("fabrication_tolerance must be in [0, 1)")
    if not inputs["internal_pressure_mpa"] > inputs["external_pressure_mpa"]:
        raise ValueError("the internal pressure must exceed the external pressure; there is no wall to require otherwise")


WALL_INPUTS: dict[str, Any] = {
    "outside_diameter_m": REQUIRED, "wall_thickness_m": REQUIRED, "corrosion_allowance_m": 0.0,
    "fabrication_tolerance": 0.125, "smys_mpa": REQUIRED, "smts_mpa": REQUIRED, "youngs_modulus_mpa": 207000.0,
    "poissons_ratio": 0.3, "fabrication_type": "seamless", "safety_class": "medium",
    "internal_pressure_mpa": 0.0, "external_pressure_mpa": 0.0, "zone": "pipeline",
}
WALL_UNITS = {"outside_diameter_m": "m", "wall_thickness_m": "m", "corrosion_allowance_m": "m",
              "fabrication_tolerance": "fraction of wall", "smys_mpa": "MPa", "smts_mpa": "MPa",
              "youngs_modulus_mpa": "MPa", "poissons_ratio": "-", "internal_pressure_mpa": "MPa",
              "external_pressure_mpa": "MPa"}
WALL_SOURCE = ("digitalmodel.structural.analysis.wall_thickness",)
FUNCTION = "digitalmodel.structural.analysis.wall_thickness.WallThicknessAnalyzer.perform_analysis"

PRESSURE_CONTAINMENT = ModuleEntry(
    module="pressure_containment",
    title="Pipe pressure containment (burst or hoop) under internal pressure",
    quantity="utilisation of the containment check", unit="-", higher_is_more_onerous=True,
    source_modules=WALL_SOURCE, shared_inputs={**WALL_INPUTS, "internal_pressure_mpa": REQUIRED},
    input_units=WALL_UNITS,
    codes=tuple(CodeEntry(label, FUNCTION, r.wall_containment(name), fmt, _scope(name)) for name, label, fmt in WALL_CODES),
    other_codes=(OtherCode("BS 8010-3 (1993)", "no function: the module holds the PD 8010-2 strategy only"),
                 OtherCode("49 CFR 192 and 195, 30 CFR 250", "no function in structural.analysis.wall_thickness")),
    note="Mixed formats: LRFD rows apply partial factors to a characteristic burst resistance; WSD rows apply one "
         "design factor to a hoop stress or burst pressure. Each row is the code's own utilisation at the same pressure.",
    check_inputs=_check_wall,
)

COLLAPSE = ModuleEntry(
    module="collapse",
    title="Pipe collapse under external pressure",
    quantity="utilisation of the collapse check", unit="-", higher_is_more_onerous=True,
    source_modules=WALL_SOURCE, shared_inputs={**WALL_INPUTS, "external_pressure_mpa": REQUIRED},
    input_units=WALL_UNITS,
    codes=tuple(CodeEntry(label, FUNCTION, r.wall_collapse(name), fmt, _scope(name))
                for name, label, fmt in WALL_CODES if name != "DNV_ST_F201"),
    other_codes=(OtherCode("DNV-ST-F201", "the module's F201 strategy has no collapse check"),
                 OtherCode("BS 8010-3 (1993) Annex C", "no function: the module holds the PD 8010-2 strategy only")),
    note="Ovality enters only where the code's collapse formula uses it (the 'ovality' step). "
         "DNV-OS-F101 (2000, amended 2005) Sec. 5 D504 takes the collapse resistance on t2 and divides it by a "
         "further 1.1; the 2013 row takes it on t1 without that divisor.",
    check_inputs=_check_wall,
)

PROPAGATION_CODES = ("DNV_ST_F101", "DNV_ST_F101@2005", "API_RP_1111", "ASME_B31_4", "ASME_B31_8", "ISO_13623", "PD_8010_2")
_NO_PROPAGATION = "the module's strategy for this riser code has no propagating buckle check"

PROPAGATING_BUCKLE = ModuleEntry(
    module="propagating_buckle",
    title="Pipeline propagating buckle under external pressure",
    quantity="utilisation of the propagating buckle check", unit="-", higher_is_more_onerous=True,
    source_modules=WALL_SOURCE,
    shared_inputs={k: v for k, v in WALL_INPUTS.items()
                   if k not in ("internal_pressure_mpa", "zone")} | {"external_pressure_mpa": REQUIRED},
    input_units=WALL_UNITS,
    codes=tuple(CodeEntry(label, FUNCTION, r.wall_propagation(name), fmt)
                for name, label, fmt in WALL_CODES if name in PROPAGATION_CODES),
    other_codes=(OtherCode("DNV-ST-F201", _NO_PROPAGATION), OtherCode("API RP 2RD", _NO_PROPAGATION),
                 OtherCode("API STD 2RD", _NO_PROPAGATION)),
    note="The pressure is the external pressure at the pipe; the check says whether a buckle that has started would "
         "propagate. Mixed formats: DNV applies partial factors to 35 f_y alpha_fab (t2/D)^2.5; the others apply "
         "0.80 to 24 SMYS (t/D)^2.4. DNV-ST-F101 and ISO 13623 and PD 8010-2 use the corroded wall; "
         "API RP 1111 and ASME B31.4 and B31.8 use the nominal wall.",
    check_inputs=_check_wall_numbers,
)

REQUIRED_WALL = ModuleEntry(
    module="required_wall_thickness",
    title="Required nominal wall for pressure containment (burst or hoop) under internal pressure",
    quantity="nominal wall at which the containment check reaches a utilisation of 1", unit="mm",
    higher_is_more_onerous=True,
    source_modules=WALL_SOURCE,
    shared_inputs={k: v for k, v in WALL_INPUTS.items() if k != "wall_thickness_m"}
    | {"internal_pressure_mpa": REQUIRED},
    input_units={k: v for k, v in WALL_UNITS.items() if k != "wall_thickness_m"},
    codes=tuple(CodeEntry(label, FUNCTION, r.wall_required(name), fmt, _scope(name)) for name, label, fmt in WALL_CODES),
    other_codes=(OtherCode("BS 8010-3 (1993)", "no function: the module holds the PD 8010-2 strategy only"),
                 OtherCode("49 CFR 192 and 195, 30 CFR 250", "no function in structural.analysis.wall_thickness")),
    note="Each code's containment check is run at trial walls (bisection on the nominal wall) until its utilisation "
         "is 1, so the value is the wall that code needs at this pressure, including the corrosion allowance and, "
         "where the code takes it, the mill tolerance. It is not a rounded commercial wall. No verdict is given.",
    check_inputs=_check_required_wall,
)

# ---------------------------------------------------------------- S-N fatigue


def _check_sn(inputs: dict[str, Any]) -> None:
    """Normalize the resolved copy to finite real scalars before running each code.

    Stress in MPa may be zero for damage only. Thickness in mm and cycle
    counts must be positive. Life estimates can omit the design count.
    """
    _check_sn_knee(inputs)
    check_stress = non_negative if "block_cycles" in inputs else positive
    try:
        inputs["stress_range_mpa"] = check_stress("stress_range_mpa", inputs["stress_range_mpa"])
        inputs["thickness_mm"] = positive("thickness_mm", inputs["thickness_mm"])
        if "block_cycles" in inputs:
            inputs["block_cycles"] = positive("block_cycles", inputs["block_cycles"])
        elif inputs["design_cycles"] is not None:
            inputs["design_cycles"] = positive("design_cycles", inputs["design_cycles"])
    except TypeError as exc:
        raise ValueError(str(exc)) from exc


SN_FATIGUE = ModuleEntry(
    module="sn_fatigue",
    title="Cycles to failure of a welded detail at one stress range",
    quantity="cycles to failure, without fatigue factor", unit="cycles", higher_is_more_onerous=False,
    source_modules=("digitalmodel.fatigue.sn_library", "digitalmodel.fatigue.damage"),
    shared_inputs={"stress_range_mpa": REQUIRED, "thickness_mm": REQUIRED, "environment": "air",
                   "dnv_class": "D", "api_class": "WJ", "bs_class": "D", "design_cycles": None},
    input_units={"stress_range_mpa": "MPa", "thickness_mm": "mm", "design_cycles": "cycles"},
    codes=(
        CodeEntry("DNV-RP-C203", "digitalmodel.fatigue.sn_library.get_library_curve",
                  r.sn_curve("DNV-RP-C203", "dnv_class"), TABLE),
        CodeEntry("API RP 2A-WSD", "digitalmodel.fatigue.sn_library.get_library_curve",
                  r.sn_curve("API-RP-2A", "api_class"), TABLE),
        CodeEntry("BS 7608", "digitalmodel.fatigue.sn_library.get_library_curve",
                  r.sn_curve("BS7608", "bs_class"), TABLE),
    ),
    other_codes=(OtherCode("DNV-RP-C203 class T", "no library curve; class D holds the same constants"),
                 OtherCode("BS 7608 class TJ", "no library curve in fatigue/sn_library.py")),
    note="The class of each code is an input, because the codes classify the same detail differently. The thickness "
         "correction is fatigue.damage.thickness_correction with each curve's own reference thickness and exponent.",
    check_inputs=_check_sn,
)

def _check_sn_knee(inputs: Mapping[str, Any]) -> None:
    """Require a library environment and nonempty class names within each code."""
    env = inputs["environment"]
    if not isinstance(env, str) or env not in ("air", "seawater_cp", "free_corrosion"):
        raise ValueError("environment must be 'air', 'seawater_cp' or 'free_corrosion'")
    for name in _SN_CLASSES:
        value = inputs[name]
        if not isinstance(value, str) or not value.strip() or ":" in value:
            raise ValueError(f"{name} must be a curve class name")


_SN_CLASSES = {"dnv_class": "D", "api_class": "WJ", "bs_class": "D"}
_SN_OTHER = (OtherCode("DNV-RP-C203 class T", "no library curve; class D holds the same constants"),
             OtherCode("BS 7608 class TJ", "no library curve in fatigue/sn_library.py"))


def _sn_codes(runner) -> tuple[CodeEntry, ...]:
    return (CodeEntry("DNV-RP-C203", "digitalmodel.fatigue.sn_library.get_library_curve",
                      runner("DNV-RP-C203", "dnv_class"), TABLE),
            CodeEntry("API RP 2A-WSD", "digitalmodel.fatigue.sn_library.get_library_curve",
                      runner("API-RP-2A", "api_class"), TABLE),
            CodeEntry("BS 7608", "digitalmodel.fatigue.sn_library.get_library_curve",
                      runner("BS7608", "bs_class"), TABLE))


SN_FATIGUE_DAMAGE = ModuleEntry(
    module="sn_fatigue_damage",
    title="Miner damage of one stress range block on a welded detail",
    quantity="damage of the block (cycles over allowable cycles), without fatigue factor", unit="-",
    higher_is_more_onerous=True,
    source_modules=("digitalmodel.fatigue.sn_library", "digitalmodel.fatigue.damage"),
    shared_inputs={"stress_range_mpa": REQUIRED, "thickness_mm": REQUIRED, "block_cycles": REQUIRED,
                   "environment": "air", **_SN_CLASSES},
    input_units={"stress_range_mpa": "MPa", "thickness_mm": "mm", "block_cycles": "cycles"},
    codes=_sn_codes(r.sn_damage), other_codes=_SN_OTHER,
    note="One block of constant-range cycles; a history is the sum of its blocks, each run here. The class of each "
         "code is an input. The applied slope, the nominal knee, the thickness correction "
         "and the environment are each code's own; the verdict is damage at most 1.0 with no fatigue factor.",
    check_inputs=_check_sn,
)

SN_FATIGUE_KNEE = ModuleEntry(
    module="sn_fatigue_knee",
    title="Nominal S-N knee of a welded detail and the actual slope change",
    quantity="stress range at the nominal knee of the curve", unit="MPa", higher_is_more_onerous=False,
    source_modules=("digitalmodel.fatigue.sn_library",),
    shared_inputs={"environment": "air", **_SN_CLASSES}, input_units={"environment": "-"},
    codes=_sn_codes(r.sn_knee), other_codes=_SN_OTHER,
    note="The nominal knee uses the first segment at the transition count before thickness correction. "
         "For DNV-RP-C203 the rounded segments can intersect at a slightly different stress. "
         "The steps give that stress and the calculated endurance at the nominal knee.",
    check_inputs=_check_sn_knee,
)

# ---------------------------------------------------------------- mooring line strength


def _check_mooring(inputs: Mapping[str, Any]) -> None:
    if inputs["pretension_kn"] is not None:
        for name in ("mean_tension_kn", "pretension_kn"):
            if _number(name, inputs[name]) < 0:
                raise ValueError(f"{name} must be nonnegative")
    if inputs["condition"] not in ("intact", "damaged", "transient"):
        raise ValueError("condition must be 'intact', 'damaged' or 'transient'")
    if inputs["analysis"] not in ("quasi-static", "dynamic"):
        raise ValueError("analysis must be 'quasi-static' or 'dynamic'")
    if inputs["consequence_class"] not in (1, 2):
        raise ValueError("consequence_class must be 1 or 2")


MOORING_SOURCE = "digitalmodel.subsea.mooring_analysis.screening"
MOORING_STRENGTH = ModuleEntry(
    module="mooring_strength",
    title="Mooring line strength: required breaking strength for one line tension",
    quantity="utilisation (required breaking strength over minimum breaking strength)", unit="-",
    higher_is_more_onerous=True,
    source_modules=(MOORING_SOURCE,),
    shared_inputs={"mean_tension_kn": REQUIRED, "dynamic_tension_kn": REQUIRED, "mbs_kn": REQUIRED,
                   "characteristic_capacity_kn": None, "pretension_kn": None, "consequence_class": 1, "condition": "intact",
                   "analysis": "dynamic"},
    input_units={"pretension_kn": "kN", "mean_tension_kn": "kN", "dynamic_tension_kn": "kN", "mbs_kn": "kN", "characteristic_capacity_kn": "kN"},
    codes=(
        CodeEntry("API RP 2SK (2005)", f"{MOORING_SOURCE}.api_2sk_strength", r.mooring_api_2sk, WSD),
        CodeEntry("DNV-OS-E301 (2010)", f"{MOORING_SOURCE}.dnv_e301_2010_strength", r.mooring_e301_2010, LRFD),
        CodeEntry("DNV-OS-E301 (2021)", f"{MOORING_SOURCE}.dnv_e301_strength", r.mooring_e301_2021, LRFD),
    ),
    other_codes=(OtherCode("ISO/DIS 19901-7 (2004 draft)", "no function"),),
    note="API RP 2SK factors the maximum tension. E301 (2010) factors mean and dynamic tensions and defaults "
         "to 0.95 MBS. E301 (2021) requires characteristic capacity and pretension. The environmental load "
         "is the mean less pretension plus the dynamic increment.",
    check_inputs=_check_mooring,
)

# ---------------------------------------------------------------- cathodic protection


def _cp_scope(inputs: Mapping[str, Any]) -> str | None:
    if inputs["structure_type"] != "pipeline":
        return "ISO 15589-2 is a pipeline code; the case is a structure (structure_type = structure)"
    return None


def _check_cp(inputs: Mapping[str, Any]) -> None:
    for name in ("surface_area_m2", "design_life_years"):
        if _number(name, inputs[name]) <= 0:
            raise ValueError(f"{name} must be positive")
    if not 0 <= _number("coating_breakdown_factor", inputs["coating_breakdown_factor"]) <= 1:
        raise ValueError("coating_breakdown_factor must be in [0, 1]")
    if inputs["structure_type"] not in ("structure", "pipeline"):
        raise ValueError("structure_type must be 'structure' or 'pipeline'")


CATHODIC_PROTECTION = ModuleEntry(
    module="cathodic_protection",
    title="Net anode mass for a protected surface",
    quantity="net anode mass", unit="kg", higher_is_more_onerous=True,
    source_modules=("digitalmodel.cathodic_protection.b401_tables", "digitalmodel.cathodic_protection.iso_15589_2",
                    "digitalmodel.cathodic_protection._kernels"),
    shared_inputs={"surface_area_m2": REQUIRED, "design_life_years": REQUIRED, "coating_breakdown_factor": 1.0,
                   "climate": "temperate", "depth_band": "0-30", "anode_shape": "long_slender_standoff",
                   "structure_type": "structure"},
    input_units={"surface_area_m2": "m2", "design_life_years": "years", "coating_breakdown_factor": "-"},
    codes=tuple(CodeEntry(f"DNV-RP-B401 ({ed})", "digitalmodel.cathodic_protection._kernels.anode_mass", r.cp_b401(ed), TABLE)
                for ed in ("2005", "2010", "2017", "2021"))
    + (CodeEntry("ISO 15589-2", "digitalmodel.cathodic_protection.iso_15589_2.anode_mass_requirement",
                 r.cp_iso_15589_2, TABLE, _cp_scope),),
    other_codes=(OtherCode("DNV-RP-F103 (2019, amended 2021)", "no function separate from the B401 tables"),),
    note="Aluminium anodes in seawater. The coating breakdown factor is an input and is the same for every code.",
    check_inputs=_check_cp,
)

# ---------------------------------------------------------------- lifting: padeye and dynamic factor

_LIFT_INPUTS: dict[str, Any] = {"gross_mass_t": REQUIRED, "location": "offshore", "operational_class": "R60",
                                "num_slings": 1, "skew_load_factor": 1.0, "most_loaded_share": None,
                                "sling_angle_deg": None}
_LIFT_UNITS = {"gross_mass_t": "t", "skew_load_factor": "-", "most_loaded_share": "-", "sling_angle_deg": "deg"}
_LIFT_SOURCE = ("digitalmodel.lifting_lug.code_checks",)
_N001 = "DNVGL-ST-N001 (2016-06)"
_D273 = "DNV 2.7-3 (2011-05)"


def _check_lift(inputs: Mapping[str, Any]) -> None:
    if inputs["location"] not in ("onshore", "inshore", "offshore"):
        raise ValueError("location must be 'onshore', 'inshore' or 'offshore'")
    if inputs["operational_class"] not in ("R60", "R45", "R30"):
        raise ValueError("operational_class must be 'R60', 'R45' or 'R30'")
    if inputs["num_slings"] not in (1, 2, 3, 4):
        raise ValueError("num_slings must be 1, 2, 3 or 4")


def _check_padeye(inputs: Mapping[str, Any]) -> None:
    _check_lift(inputs)
    if inputs["num_slings"] > 1:
        if not 1 / inputs["num_slings"] - 1e-9 <= _number("most_loaded_share", inputs["most_loaded_share"]) <= 1:
            raise ValueError("most_loaded_share must be between 1/num_slings and 1")
        if not 0 <= _number("sling_angle_deg", inputs["sling_angle_deg"]) <= 60:
            raise ValueError("sling_angle_deg must be between 0 and 60 degrees from vertical")
    if inputs["padeye_use"] not in ("single_lift", "multiple_lifts", "pin_rotates"):
        raise ValueError("padeye_use must be 'single_lift', 'multiple_lifts' or 'pin_rotates'")


LIFTING_PADEYE = ModuleEntry(
    module="lifting_padeye",
    title="Lifting padeye: governing utilisation of bearing and tear-out for one lift",
    quantity="governing utilisation of the padeye checks", unit="-", higher_is_more_onerous=True,
    source_modules=_LIFT_SOURCE,
    shared_inputs={**_LIFT_INPUTS, "plate_thickness_mm": REQUIRED, "pin_diameter_mm": REQUIRED,
                   "hole_diameter_mm": REQUIRED, "outer_radius_mm": REQUIRED, "yield_strength_mpa": REQUIRED,
                   "padeye_use": "single_lift"},
    input_units={**_LIFT_UNITS, "plate_thickness_mm": "mm", "pin_diameter_mm": "mm", "hole_diameter_mm": "mm",
                 "outer_radius_mm": "mm", "yield_strength_mpa": "MPa"},
    codes=(
        CodeEntry(_N001, "digitalmodel.lifting_lug.code_checks.n001_checks", r.lifting_padeye_n001, LRFD),
        CodeEntry(_D273, "digitalmodel.lifting_lug.code_checks.dnv_273_checks", r.lifting_padeye_273, WSD),
    ),
    other_codes=(OtherCode("AISC ASD", "lifting_lug.workflow takes the load factors as inputs and holds none, "
                                       "so it does not answer the same question from the same mass"),),
    note="Each code runs its own load factors, stress limit and bearing and tear-out formulas, from the lift mass. "
         "N001 divides yield by 1.15 and multiplies the load by the Table 16-1 dynamic factor, 1.30 consequence "
         "and 1.30 load factor; 2.7-3 uses 0.85 of yield with the Table 3-4 design factor and 1.4 for a lift point. "
         "No cheek plates. Skew factor, share and sling angle are shared inputs.",
    check_inputs=_check_padeye,
)

LIFT_DYNAMIC_FACTOR = ModuleEntry(
    module="lift_dynamic_factor",
    title="Dynamic factor of a lift in air on the static load",
    quantity="dynamic factor on the static load", unit="-", higher_is_more_onerous=True,
    source_modules=_LIFT_SOURCE,
    shared_inputs=_LIFT_INPUTS, input_units=_LIFT_UNITS,
    codes=(
        CodeEntry(_N001, "digitalmodel.lifting_lug.code_checks.n001_dynamic_factor", r.lift_factor_n001, LRFD),
        CodeEntry(_D273, "digitalmodel.lifting_lug.code_checks.dnv_273_load_factors", r.lift_factor_273, WSD),
        CodeEntry("API RP 2A-WSD (21st edition)", "digitalmodel.lifting_lug.code_checks.api_rp_2a_wsd_lift_load_factor",
                  r.lift_factor_api_2a, WSD),
    ),
    note="Only the dynamic part is compared. The other factors each code multiplies on (N001 consequence and load, "
         "2.7-3 lift point 1.4) show as 'other load factors', and the allowable stress differs too (yield/1.15, "
         "0.85 yield, 0.6 yield), so a larger dynamic factor does not mean a larger design load. N001 and 2.7-3 "
         "take the mass; API RP 2A-WSD takes the site only (onshore is land, inshore is sheltered). 2.7-3 takes "
         "its class (R60, R45, R30) as input.",
    check_inputs=_check_lift,
)

# ---------------------------------------------------------------- berth mooring: working limit of one line


def _check_berth_line(inputs: Mapping[str, Any]) -> None:
    if inputs["material"] not in ("synthetic", "wire"):
        raise ValueError("material must be 'synthetic' or 'wire'")
    if not isinstance(inputs["wet_nylon"], bool):
        raise ValueError("wet_nylon must be True or False")
    if inputs["wet_nylon"] and inputs["material"] != "synthetic":
        raise ValueError("wet_nylon applies to a synthetic line only")
    for name in ("tension_kn", "line_mbl_kn", "ship_design_mbl_kn"):
        v = inputs[name]
        if isinstance(v, bool) or not isinstance(v, (int, float)) or not v >= 0 or v == float("inf"):
            raise ValueError(f"{name} must be a finite number, not negative")
    if not inputs["line_mbl_kn"] > 0 or not inputs["ship_design_mbl_kn"] > 0:
        raise ValueError("line_mbl_kn and ship_design_mbl_kn must be positive")
    p = inputs["pretension_percent_mbl"]
    if p is not None and (isinstance(p, bool) or not isinstance(p, (int, float)) or not 0 <= p < 100):
        raise ValueError("pretension_percent_mbl must be from 0 to below 100, or None")


_BERTH_LIMITS = "digitalmodel.subsea.mooring_analysis.berth_limits"
_PIANC_153B = "PIANC MarCom WG 153B (2022)"
BERTH_LINE_LIMIT = ModuleEntry(
    module="berth_line_limit",
    title="Berth mooring line: highest steady tension allowed in one line",
    quantity="allowed steady line tension", unit="kN", higher_is_more_onerous=False,
    source_modules=(_BERTH_LIMITS,),
    shared_inputs={"tension_kn": REQUIRED, "line_mbl_kn": REQUIRED, "ship_design_mbl_kn": REQUIRED,
                   "material": "synthetic", "wet_nylon": False, "pretension_percent_mbl": None},
    input_units={"tension_kn": "kN", "line_mbl_kn": "kN", "ship_design_mbl_kn": "kN", "material": "-",
                 "wet_nylon": "-", "pretension_percent_mbl": "% MBL"},
    codes=(
        CodeEntry("OCIMF MEG4 (2018)", f"{_BERTH_LIMITS}.line_working_limit_kn", r.berth_line_meg4,
                  "working limit as a share of line MBL"),
        CodeEntry("UFC 4-159-03 (2026)", f"{_BERTH_LIMITS}.line_working_limit_kn", r.berth_line_ufc,
                  "minimum quasi-static factor of safety on new break strength"),
        CodeEntry(_PIANC_153B, f"{_BERTH_LIMITS}.PIANC_WG153B_LIMITS", r.berth_line_pianc,
                  "winch brake setting as a share of ship design MBL",
                  not_comparable=lambda inputs: "gives the winch brake setting (7.5, p. 7-171) and a typical "
                  "pretension (p. 7-166); a working limit of the line itself is not established from the clauses "
                  "held"),
    ),
    other_codes=(OtherCode("BS 6349-4:2014", "not established: its clauses on mooring line loads and pretension "
                                             "are not held in a public source the repository can cite"),),
    note="The same line and tension go through each code. MEG4 allows 50 % of MBL for a synthetic line and 55 % for "
         "wire; UFC 4-159-03 asks for a factor of safety of 3.0 on new break strength for both, so 33.3 %, and takes "
         "15 % off wet nylon. The spread is one safety factor on the same breaking load, not a different physics. "
         "MEG4 and PIANC also set the winch brake at 60 % of the ship design MBL; it renders below the MEG4 line "
         "limit when the ship design MBL is under 0.83 of the line MBL. On pretension only PIANC gives a number (5 to 10 % of MBL); MEG4 and UFC give none.",
    check_inputs=_check_berth_line,
)

# ---------------------------------------------------------------- modules with fewer than two runnable codes

ON_BOTTOM_STABILITY = ModuleEntry(
    module="on_bottom_stability", title="Pipeline on-bottom stability: required submerged weight",
    quantity="required submerged weight", unit="N/m", higher_is_more_onerous=True,
    source_modules=("digitalmodel.subsea.on_bottom_stability.dnv_rp_f109",), shared_inputs={}, input_units={},
    other_codes=(OtherCode("DNV-RP-F109 (2010)", "the only code the module holds"),
                 OtherCode("BS 8010-3 (1993)", "no function: the study applied the static rule by hand")),
)


TUBULAR_JOINTS = ModuleEntry(
    module="tubular_joints", title="Tubular joint strength",
    quantity="joint utilisation", unit="-", higher_is_more_onerous=True,
    source_modules=("digitalmodel.structural.jacket_topside.joint_checks",), shared_inputs={}, input_units={},
    other_codes=(OtherCode("API RP 2A-WSD", "the only code the module holds (joint_strength_uc)"),
                 OtherCode("API RP 2A-LRFD (1993)", "no function"),
                 OtherCode("NORSOK N-004 (2004)", "no function")),
)

def _check_wind(inputs: Mapping[str, Any]) -> None:
    """Validate all five inputs before dispatching to the wind runners."""
    from .core import _number

    for name in ("speed_m_s", "period_s", "rho", "area_m2", "cf"):
        if _number(name, inputs[name]) <= 0:
            raise ValueError(f"{name} must be positive")


WIND_BASIS = ModuleEntry(
    module="wind_basis", title="Wind averaging basis at 10 m",
    quantity="nominal wind force", unit="N", higher_is_more_onerous=True,
    source_modules=("digitalmodel.wind.mooring",),
    shared_inputs={"speed_m_s": REQUIRED, "period_s": REQUIRED, "rho": 1.225, "area_m2": 1.0, "cf": 1.0},
    input_units={"speed_m_s": "m/s", "period_s": "s", "rho": "kg/m3", "area_m2": "m2", "cf": "-"},
    codes=tuple(CodeEntry(label, "digitalmodel.wind.mooring.comparison", r.wind_basis(label),
                         "nominal force; no resistance check") for label in (
        "BS 6349-1 (2000)", "API RP 2SK (2005) Method 1", "PIANC WG 153B (2022), 60 s",
        "PIANC WG 153B (2022), 30 s", "OCIMF MEG4 (2018)", "UFC (2016), non hurricane",
        "UFC (2016), hurricane", "DNV-RP-C205 (2010), global")),
    other_codes=(OtherCode("API RP 2SK Method 2", "stochastic excitation, not a steady design force"),
                 OtherCode("UFC (2016) Figure 3-5, 3 s speed step", "onshore speed step only, not a mooring design force"),
                 OtherCode("ISO/API component", "local component action, not steady global mooring load")),
    note="Common density and coefficient isolate wind basis choice. No capacity, margin or jurisdiction is established.",
    check_inputs=_check_wind,
)

REGISTRY: dict[str, ModuleEntry] = {e.module: e for e in (
    PRESSURE_CONTAINMENT, COLLAPSE, PROPAGATING_BUCKLE, REQUIRED_WALL, SN_FATIGUE, SN_FATIGUE_DAMAGE, SN_FATIGUE_KNEE,
    MOORING_STRENGTH, CATHODIC_PROTECTION,
    ON_BOTTOM_STABILITY, VIV_SCREENING, TUBULAR_JOINTS, WIND_BASIS,
    LIFTING_PADEYE, LIFT_DYNAMIC_FACTOR, MORISON_MEMBER, BERTH_LINE_LIMIT, TANK_VERTICAL_ACCELERATION,
    MOORING_LINE_FATIGUE,
    CORRODED_PIPE_PRESSURE, TUBULAR_COLUMN,
    BERTHING_ENERGY,
    LIFT_POINT_TENSION,
    TOWLINE_MBL,
    SPLASH_CORROSION_ALLOWANCE,
    BRACELET_ANODE_MASS,
    PLATE_LONGITUDINAL_BUCKLING,
)}

# Multi-code source modules without an entry yet, and why. The list may only shrink.
PENDING: dict[str, str] = {
    "digitalmodel.orcaflex.code_check_engine": "riser code checks (API RP 2RD, DNV-OS-F201, API RP 2SK) read OrcaFlex "
                                               "results; no offline case to run",
    "digitalmodel.structural.fatigue_apps.fatigue_validation.models": "a validation application; its standards reach "
                                                                     "the S-N curves compared in sn_fatigue",
    "digitalmodel.subsea.viv_analysis.models": "the DesignCode enum is recorded only; screening.py states it selects no band",
    "digitalmodel.weld": "weld strength and fatigue across AWS D1.1 and EN 1993 waits for digitalmodel #5025",
}
