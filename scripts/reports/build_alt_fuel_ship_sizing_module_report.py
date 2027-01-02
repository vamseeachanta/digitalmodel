# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the alt_fuel_ship_sizing module report (#7115)."""

import argparse
import ast
from dataclasses import asdict
import hashlib
import html
import json
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/alt_fuel_ship_sizing"
OUT = "docs/reports/modules/alt_fuel_ship_sizing"
SCOPE = ("tonnage", "sail_forces", "lh2_fuel_chain", "trade_study", "wind_assist")
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report for the tonnage and sail_forces modules: code review, "
        "hand-calculated worked example (ITC 1969 gross and net tonnage without and with "
        "passengers and with the Reg 4 floors; apparent wind and sail forces) and a true "
        "wind angle sweep. tonnage took NaN, infinite, fractional and bool passenger "
        "counts (NaN gave NT NaN); they must now be nonnegative integers. apparent_wind "
        "and sail_forces_apparent returned NaN or infinite forces for non-finite inputs "
        "and now refuse them."
    ),
}, {
    "revision": "B", "date": "2026-12-26",
    "change": (
        "Adds the lh2_fuel_chain module: inventory, hand-calculated energy chain, tank "
        "geometry, boil-off and a three-leg voyage with port dwell, converged tank volume "
        "checked as a fixed point, consumed and lost BOG handling. cylindrical_tank_geometry "
        "took NaN and infinite volume and L/D (NaN or infinite tanks, or D 0 m); "
        "size_fuel_chain_voyage and size_fuel_chain took a NaN or infinite fuel margin and "
        "failed with 'did not converge'. Both now raise ValueError naming the input."
    ),
}, {
    "revision": "C", "date": "2026-12-26",
    "change": (
        "Adds trade_study: inventory and shaft power at speed by the cube law and by a "
        "speed-power curve, worked by hand. The fuel chain took zero, negative, "
        "fractional or bool max_iterations and a zero, negative or NaN tolerance_kg, "
        "and failed with 'did not converge' or TypeError (F8). shaft_power_at_speed "
        "took a zero, NaN or negative reference speed, reference power or exponent "
        "(ZeroDivisionError, NaN or negative power) (F9). run_trade_study reported a "
        "0 % fuel saving for a wind-assist case with no no-wind case at that speed, as "
        "if wind assist saved nothing (F10); it now reports None. All three now raise "
        "ValueError naming the input or report the saving as not evaluated."
    ),
}, {
    "revision": "D", "date": "2026-12-26",
    "change": (
        "Adds wind_assist. The worked example folds the wind angle, interpolates "
        "thrust and caps each bin before weighting. F11 rejects invalid wind inputs "
        "and undefined saving fractions. F12 prevents excess probability from "
        "giving a saving above shaft demand."
    ),
}, {
    "revision": "E", "date": "2026-12-28",
    "change": (
        "Fixes F4 in the shared tonnage equations: gross_tonnage and tonnage took a bool "
        "volume or dimension (True as 1 m3 or 1 m) and returned inf or NaN for inputs "
        "whose products overflow (1e308 m3; a draught and depth whose 4d and 3D "
        "overflow). Both now raise ValueError, as the naval_architecture facade does. "
        "The worked tonnage cases are unchanged."
    ),
}, {
    "revision": "F", "date": "2026-12-28",
    "change": (
        "Fixes F3 in the shared tonnage equations: tonnage accepted a moulded draught "
        "above the moulded depth and capped (4d/3D)^2 at 1, where the naval_architecture "
        "facade refuses it. tonnage now raises ValueError for d > D; d = D and the Reg 4 "
        "unity cap for 0.75 D < d <= D are unchanged. The worked tonnage cases are unchanged."
    ),
}, {
    "revision": "G", "date": "2026-12-28",
    "change": (
        "Reviews constants: each of the twelve fuel constants is re-read from the NIST "
        "Chemistry WebBook (fluid tables at 0.101325 MPa; CODATA formation enthalpies) and "
        "agrees within 0.1 % (largest: methanol vaporization enthalpy, -0.097 %). Fixes F13 in the constants docstrings: the stated ammonia "
        "density span 681.9-682.8 kg/m3 excluded the NIST value 681.635 kg/m3, the methanol "
        "combustion enthalpy -726.1 kJ/mol is not a value NIST lists, and the methanol "
        "vaporization enthalpy was said to round from 1099 kJ/kg where NIST gives 1101.07 "
        "kJ/kg. No constant value changes; the worked cases are unchanged."
    ),
}, {
    "revision": "H", "date": "2026-12-29",
    "change": (
        "Reviews workflow: the router on a 200 nm single passage at 10 kn returns the "
        "size_fuel_chain values and a fuel cost of price x required mass, worked by hand. "
        "Fixes F14: economics.fuel_price_per_kg bypassed the numeric parser, so the text "
        "'nan' gave a NaN fuel cost, true a price of 1, a negative price a negative cost "
        "and the text '4750' was accepted; the price must now be a finite non-negative "
        "number. Fixes F15: a non-mapping fuel, economics, trade_study or tonnage section "
        "raised AttributeError; it now raises ValueError naming the section. The worked "
        "cases are unchanged."
    ),
}, {
    "revision": "I", "date": "2026-12-30",
    "change": (
        "Fixes F5 in sail_forces: sail_forces_apparent and sail_forces_true returned the side "
        "force and heeling moment as magnitudes, so a side force towards the wind (a negative "
        "lift coefficient, or a broad apparent wind angle where L cos(AWA) outweighs D sin(AWA)) "
        "read as one to leeward. Both are now signed about the wind: positive to leeward, "
        "negative to windward; angles are still folded to [0, 180] deg. With CL -1.0, CD 0.1, "
        "100 m2, 1.225 kg/m3, 10 m/s at 60 deg the side force is -2532.059 N, worked by hand. "
        "Every side force in the worked cases and the sweep is to leeward, so they are unchanged."
    ),
}, {
    "revision": "J", "date": "2026-12-30",
    "change": (
        "Table 2 LH2 sources corrected. The preset density 70.85 kg/m3 and NBP 20.28 K differ "
        "from NBS Monograph 168 and Leachman et al. (2009), which give 70.78 and "
        "70.828 kg/m3 and 20.268 and 20.271 K for parahydrogen; Table 2 marks both assumed "
        "with the published values beside them (F16). The LHV 119.96 MJ/kg is now derived "
        "from the CODATA enthalpy of formation of water; the latent heat 446 kJ/kg is cited "
        "to Leachman Table 13. No computed result changes."
    ),
}]
NIST_FLUID = ("NIST Chemistry WebBook, SRD 69, Thermophysical Properties of Fluid Systems, "
              "isobaric data at 0.101325 MPa, default reference state, ID {id}; read 2026-12-28")
NIST_THERMO = ("NIST Chemistry WebBook, SRD 69, {what}; read 2026-12-28")
H2O_VAP = 285.830 - 241.826  # CODATA (Cox et al. 1984) liquid and gas formation enthalpies of water
# (constant name, NIST value, how it is obtained, locator)
CONSTANTS_REVIEW = [
    ("LH2_DENSITY_KG_PER_M3", 70.8281, "saturated liquid at 20.2713 K",
     NIST_FLUID.format(id="B5000001 (parahydrogen)")),
    ("LH2_HEAT_OF_VAPORIZATION_KJ_PER_KG", 446.065, "vapour minus liquid enthalpy at saturation",
     NIST_FLUID.format(id="B5000001 (parahydrogen)")),
    ("LH2_NBP_K", 20.2713, "saturation temperature", NIST_FLUID.format(id="B5000001 (parahydrogen)")),
    ("H2_LOWER_HEATING_VALUE_MJ_PER_KG", 241.826 / 2.01588, "-dfH H2O(g) 241.826 kJ/mol / M 2.01588 g/mol",
     NIST_THERMO.format(what="water C7732185 gas thermochemistry (CODATA) and hydrogen C1333740 molar mass")),
    ("NH3_LIQUID_DENSITY_KG_PER_M3", 681.635, "saturated liquid at 239.834 K",
     NIST_FLUID.format(id="C7664417 (ammonia)")),
    ("NH3_HEAT_OF_VAPORIZATION_KJ_PER_KG", 1564.07 - 194.405, "vapour minus liquid enthalpy at saturation",
     NIST_FLUID.format(id="C7664417 (ammonia)")),
    ("NH3_NBP_K", 239.834, "saturation temperature", NIST_FLUID.format(id="C7664417 (ammonia)")),
    ("NH3_LOWER_HEATING_VALUE_MJ_PER_KG", (1.5 * 241.826 - 45.94) / 17.0305,
     "(1.5 x 241.826 - 45.94) kJ/mol / M 17.0305 g/mol",
     NIST_THERMO.format(what="ammonia C7664417 and water C7732185 gas thermochemistry (CODATA)")),
    ("METHANOL_DENSITY_KG_PER_M3", 791.012, "liquid at 293.15 K", NIST_FLUID.format(id="C67561 (methanol)")),
    ("METHANOL_HEAT_OF_VAPORIZATION_KJ_PER_KG", 1101.07, "vapour minus liquid enthalpy at saturation",
     NIST_FLUID.format(id="C67561 (methanol)")),
    ("METHANOL_NBP_K", 337.632, "saturation temperature (phase-change page: 337.8 +/- 0.3 K)",
     NIST_FLUID.format(id="C67561 (methanol)")),
    ("METHANOL_LOWER_HEATING_VALUE_MJ_PER_KG", (725.7 - 2 * H2O_VAP) / 32.0419,
     "(725.7 - 2 x 44.004) kJ/mol / M 32.0419 g/mol",
     NIST_THERMO.format(what="methanol C67561 liquid combustion enthalpy (Chao and Rossini 1965) "
                        "and water C7732185 formation enthalpies (CODATA)")),
]
SOURCES = [f"{PACKAGE}/{name}" for name in (
    "__init__.py", "tonnage.py", "sail_forces.py", "wind_assist.py", "lh2_fuel_chain.py",
    "trade_study.py", "workflow.py", "constants.py", "docs/agent-pack.md")] + [
    "src/digitalmodel/naval_architecture/tonnage.py",
    "scripts/reports/build_alt_fuel_ship_sizing_module_report.py",
    "tests/reporting/test_alt_fuel_ship_sizing_module_report.py",
    "tests/naval_architecture/test_alt_fuel_review_7115.py",
    "tests/naval_architecture/test_alt_fuel_fuel_chain_review_7115.py",
    "tests/naval_architecture/test_alt_fuel_trade_study_review_7115.py",
    "tests/naval_architecture/test_alt_fuel_wind_assist_review_7115.py",
    "tests/naval_architecture/test_alt_fuel_workflow_review_7115.py",
    "tests/naval_architecture/test_alt_fuel_ship_sizing_workflow.py",
    "tests/naval_architecture/test_tonnage.py",
    "tests/naval_architecture/test_alt_fuel_tonnage_inputs_7115.py",
    "tests/naval_architecture/test_alt_fuel_tonnage_draught_7115.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "TonnageResult": ("-", "GT, NT, K1, K2, K3, (4d/3D)^2, cargo and passenger terms, floor flags."),
    "gross_tonnage": ("Total enclosed volume V [m3].", "GT = (0.2 + 0.02 log10 V) V, ITC 1969 Annex I Reg 3."),
    "tonnage": ("V, Vc [m3]; d, D [m]; N1, N2 (nonnegative integers).", "TonnageResult with the Reg 4 provisos."),
    "SailCoefficients": ("Rig, AWA [deg], CL, CD, source.", "Polar, interpolated linearly; an angle outside the polar is refused."),
    "ApparentWind": ("-", "AWS [m/s] and AWA [deg off the bow]."),
    "SailForces": ("-", "Lift, drag, thrust, side force [N] and heeling moment [N m]."),
    "apparent_wind": ("V, TWS [m/s]; TWA [deg].", "Apparent wind from the velocity triangle."),
    "sail_forces_apparent": ("Polar; area [m2]; AWS [m/s]; AWA [deg]; rho [kg/m3]; z_ce [m].", "SailForces on ship axes."),
    "sail_forces_true": ("Polar; area; V; TWS; TWA; rho; z_ce.", "SailForces via the apparent wind."),
    "thrust_per_area_table": ("Polar; AWS list; AWA list; rho.", "Thrust per m2 of sail [N/m2]."),
    "thrust_matrix_from_sail": ("Polar; area; V; TWS list; TWA list; rho.", "ThrustMatrix [kN] for one ship speed."),
    "FUEL_PRESETS": ("-", "Cited FuelProperties by key: lh2, nh3_refrigerated, methanol."),
    "FuelProperties": ("rho [kg/m3], LHV [MJ/kg], h_vap [kJ/kg], storage T [K].", "Fuel record; each value finite and positive."),
    "fuel_preset": ("Key.", "FuelProperties; an unknown key is refused."),
    "lh2_fuel_properties": ("-", "Parahydrogen at the NBP (constants)."),
    "nh3_refrigerated_fuel_properties": ("-", "Refrigerated ammonia at the NBP (constants)."),
    "methanol_fuel_properties": ("-", "Methanol at ambient temperature; no boil-off."),
    "TankParameters": ("Ullage [-], L/D [-], heat flux [W/m2] or U [W/m2 K], ambient T [K], BOG handling.", "Concept tank description."),
    "TankGeometry": ("-", "Gross volume [m3], D, L [m], surface [m2]."),
    "cylindrical_tank_geometry": ("Gross volume [m3]; L/D [-].", "TankGeometry of a flat-ended cylinder."),
    "BoilOffResult": ("-", "Heat leak [W], BOG [kg/day], BOR [%/day], full-load liquid mass [kg]."),
    "boil_off": ("TankGeometry; TankParameters; FuelProperties.", "BoilOffResult: Q = q A, mdot = Q / h_vap."),
    "endurance_hours": ("Distance [nm]; speed [kn].", "Hours."),
    "electrical_power_kw": ("Shaft, hotel [kW]; drivetrain efficiency (0, 1].", "Electrical demand [kW]."),
    "fuel_mass_flow_kg_per_h": ("Electrical demand [kW]; fuel-cell efficiency (0, 1]; LHV [MJ/kg].", "Fuel flow [kg/h]."),
    "SeaLeg": ("Distance [nm]; speed [kn]; optional shaft power [kW].", "Voyage leg at sea."),
    "PortLeg": ("Dwell [h].", "Voyage leg in port, no burn."),
    "VoyageLeg": ("-", "SeaLeg or PortLeg."),
    "VoyageLegResult": ("-", "Per-leg burn and BOG generated, consumed and lost [kg]."),
    "VoyageFuelChainResult": ("-", "Voyage totals, converged tank, boil-off and legs."),
    "size_fuel_chain_voyage": ("Legs; shaft, hotel [kW]; efficiencies; tank; fuel; margin [-].", "VoyageFuelChainResult."),
    "FuelChainResult": ("-", "Single-passage totals, converged tank and boil-off."),
    "size_fuel_chain": ("Distance [nm]; speed [kn]; shaft, hotel [kW]; efficiencies; tank; fuel; margin.", "FuelChainResult (one sea leg)."),
    "ThrustMatrix": ("Increasing TWS [m/s] and TWA [deg, 0 to 180] axes, at least two nodes each.",
                     "Signed thrust [kN] by speed row and angle column. from_lists checks the same grid."),
    "WindRoseBin": ("TWS [m/s], TWA [deg], probability [0, 1].", "One route condition."),
    "WindAssistResult": ("-", "Expected saving [kW], fraction, effective and required power [kW], bins."),
    "interpolate_thrust": ("ThrustMatrix, TWS [m/s], TWA [deg].", "Signed along-track thrust [kN]."),
    "wind_assist_saving": ("Matrix, rose, speed [kn], positive demand [kW], efficiency (0, 1], tolerance [0, 1e-6].",
                           "WindAssistResult with per-bin propulsion credit."),
    "WindAssistInputs": ("ThrustMatrix; wind rose; propulsive efficiency.", "Wind-assist inputs of a trade study."),
    "TradeStudyInputs": ("Distance [nm]; reference speed [kn] and shaft power [kW]; hotel [kW]; efficiencies; tank; fuel; margin; exponent; optional curve, wind and fuel price.", "Trade-study record."),
    "shaft_power_at_speed": ("TradeStudyInputs; speed [kn].", "Shaft power [kW]: curve interpolation, else P_ref (V/V_ref)^n."),
    "run_trade_study": ("TradeStudyInputs; speeds [kn]; wind-assist options.", "One row per case: power, fuel, tank, BOG, saving against the no-wind case (None without one)."),
}
# [H] synthetic inputs, chosen for clean hand arithmetic; not a product or design.
TONNAGE_CASES = {
    "cargo_ship": [50000.0, 30000.0, 10.0, 15.0, 0, 0],
    "with_passengers": [50000.0, 30000.0, 10.0, 15.0, 100, 200],
    "floors": [50000.0, 5000.0, 4.0, 15.0, 0, 0],
}
POLAR = {"rig": "synthetic rig", "awa_deg": [0.0, 30.0, 60.0, 90.0, 120.0, 150.0, 180.0],
         "cl": [0.0, 1.2, 1.6, 1.5, 1.0, 0.5, 0.0], "cd": [0.1, 0.2, 0.3, 0.5, 0.8, 1.0, 1.1],
         "source": "synthetic polar for this report; not a rig"}
SAIL = {"area_m2": 1000.0, "ship_speed_mps": 6.0, "tws_mps": 10.0, "twa_deg": 90.0,
        "air_density_kg_m3": 1.225, "centre_of_effort_m": 30.0}
SWEEP_TWA = [0.0, 30.0, 60.0, 90.0, 120.0, 150.0, 180.0]
# [H] synthetic fuel-chain inputs; LH2 properties are the cited package presets.
CHAIN = {"shaft_power_kw": 950.0, "hotel_load_kw": 100.0, "eta_electric_drivetrain": 0.95,
         "eta_fuel_cell_lhv": 0.5, "fuel_margin_fraction": 0.10}
TANK = {"ullage_fraction": 0.08, "length_to_diameter": 5.0, "insulation_heat_flux_w_per_m2": 5.0}
LEGS = [["sea", 200.0, 10.0], ["port", 24.0], ["sea", 100.0, 10.0]]
# [H] synthetic workflow case: the CHAIN ship on one 200 nm passage at 10 kn, fuel at 6 per kg.
FLOW = {"distance_nm": 200.0, "service_speed_kn": 10.0, "fuel_price_per_kg": 6.0}
# [H] synthetic trade-study power inputs: 950 kW at 10 kn, cube law; a two-point curve.
TRADE = {"reference_speed_kn": 10.0, "reference_shaft_power_kw": 950.0,
         "speeds_kn": [6.0, 8.0, 10.0, 12.0], "curve": [[8.0, 500.0], [12.0, 1600.0]],
         "curve_speed_kn": 10.0}


# [H] Separate assumed device at 12 kn. The rose leaves 20% calm.
WIND = {
    "matrix": {"tws_mps": [5, 10], "twa_deg": [0, 90], "thrust_kn": [[-10, 50], [-20, 100]]},
    "rose": [[7.5, 300, 0.4], [15, 150, 0.2], [2.5, 90, 0.1], [5, 0, 0.1]],
    "ship_speed_kn": 12, "required_shaft_power_kw": 500, "propulsive_efficiency": 0.70,
}
GRID_SOURCE = "SciPy 1.15.3, RegularGridInterpolator, Examples, first 3-D grid"
KNOT_SOURCE = "NIST SP 811 (2008), Appendix B.8, knot to metre per second"


def sig(value, digits=10):
    """Round floats to 10 significant digits; the hand checks use 1e-9."""
    if isinstance(value, float):
        return float(f"{value:.{digits}g}")
    if isinstance(value, dict):
        return {k: sig(v, digits) for k, v in value.items()}
    if isinstance(value, (list, tuple)):
        return [sig(v, digits) for v in value]
    return value


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")


def calculate():
    """Call the public API on the synthetic inputs."""
    import digitalmodel.alt_fuel_ship_sizing as af

    polar = af.SailCoefficients.from_lists(**POLAR)
    s = SAIL
    legs = [af.SeaLeg(leg[1], leg[2]) if leg[0] == "sea" else af.PortLeg(leg[1]) for leg in LEGS]

    def voyage(handling):
        tank = af.TankParameters(bog_handling=handling, **TANK)
        return asdict(af.size_fuel_chain_voyage(legs, tank=tank, fuel=af.lh2_fuel_properties(), **CHAIN))

    def forces(twa):
        return asdict(af.sail_forces_true(polar, s["area_m2"], s["ship_speed_mps"], s["tws_mps"], twa,
                                          s["air_density_kg_m3"], s["centre_of_effort_m"]))
    return sig({
        "inputs": {"tonnage_cases": TONNAGE_CASES, "polar": POLAR, "sail": SAIL, "sweep_twa_deg": SWEEP_TWA},
        "tonnage": {k: asdict(af.tonnage(*v)) for k, v in TONNAGE_CASES.items()},
        "apparent_wind": asdict(af.apparent_wind(s["ship_speed_mps"], s["tws_mps"], s["twa_deg"])),
        "sail_forces": forces(s["twa_deg"]),
        "twa_sweep": [{"twa_deg": twa, **forces(twa)} for twa in SWEEP_TWA],
        "fuel_chain": {
            "inputs": {"chain": CHAIN, "tank": TANK, "legs": LEGS, "fuel": asdict(af.lh2_fuel_properties())},
            "electrical_power_kw": af.electrical_power_kw(
                CHAIN["shaft_power_kw"], CHAIN["hotel_load_kw"], CHAIN["eta_electric_drivetrain"]),
            "fuel_mass_flow_kg_per_h": af.fuel_mass_flow_kg_per_h(
                af.electrical_power_kw(CHAIN["shaft_power_kw"], CHAIN["hotel_load_kw"],
                                       CHAIN["eta_electric_drivetrain"]), CHAIN["eta_fuel_cell_lhv"]),
            "consumed": voyage("consumed"),
            "lost": voyage("lost"),
        },
        "trade_study": trade_study(af),
        "wind_assist": wind_assist(af),
        "constants_review": constants_review(),
        "workflow": workflow(af),
        "f5_side_sign": f5_side_sign(af),
    })


# [H] synthetic F5 case: CL -1.0, CD 0.1, 100 m2, 1.225 kg/m3, AWS 10 m/s, AWA 60 deg, 30 m.
F5_CASE = {"cl": -1.0, "cd": 0.1, "area_m2": 100.0, "air_density_kg_m3": 1.225,
           "aws_mps": 10.0, "awa_deg": 60.0, "centre_of_effort_m": 30.0}


def f5_side_sign(af):
    """Revision I: a negative lift coefficient gives a windward (negative) side force."""
    c = F5_CASE
    polar = af.SailCoefficients.from_lists(
        "synthetic rig", [0.0, 180.0], [c["cl"]] * 2, [c["cd"]] * 2, "synthetic F5 polar")
    f = af.sail_forces_apparent(polar, c["area_m2"], c["aws_mps"], c["awa_deg"],
                                c["air_density_kg_m3"], c["centre_of_effort_m"])
    return {"inputs": c, "side_force_n": f.side_force_n, "heeling_moment_nm": f.heeling_moment_nm,
            "thrust_n": f.thrust_n}


def workflow(af):
    """Revision H: the router against size_fuel_chain, and the F14 and F15 outcomes."""
    import tempfile

    from digitalmodel.alt_fuel_ship_sizing.workflow import router

    def config(out, **extra):
        settings = {
            "route": {"distance_nm": FLOW["distance_nm"], "service_speed_kn": FLOW["service_speed_kn"]},
            "powering": {"shaft_power_kw": CHAIN["shaft_power_kw"], "hotel_load_kw": CHAIN["hotel_load_kw"]},
            "efficiency": {"fuel_cell_lhv": CHAIN["eta_fuel_cell_lhv"],
                           "electric_drivetrain": CHAIN["eta_electric_drivetrain"]},
            "fuel": {"margin_fraction": CHAIN["fuel_margin_fraction"]},
            "tank": dict(TANK), "output_dir": out, **extra}
        return {"basename": "alt_fuel_ship_sizing", "alt_fuel_ship_sizing": settings}

    def outcome(extra):
        with tempfile.TemporaryDirectory() as out:
            try:
                router(config(out, **extra))
            except (ValueError, TypeError) as exc:
                return f"{type(exc).__name__}: {exc}"
            except Exception as exc:  # noqa: BLE001 - recorded as the defect it is
                return f"{type(exc).__name__}: {exc}"
        return "accepted"

    with tempfile.TemporaryDirectory() as out:
        summary = router(config(out, economics={"fuel_price_per_kg": FLOW["fuel_price_per_kg"]}))[
            "alt_fuel_ship_sizing"]["summary"]
    direct = af.size_fuel_chain(FLOW["distance_nm"], FLOW["service_speed_kn"], CHAIN["shaft_power_kw"],
                                CHAIN["hotel_load_kw"], CHAIN["eta_electric_drivetrain"],
                                CHAIN["eta_fuel_cell_lhv"], af.TankParameters(**TANK),
                                af.lh2_fuel_properties(), CHAIN["fuel_margin_fraction"])
    keys = ("endurance_hours", "voyage_fuel_kg", "bog_lost_kg", "required_fuel_mass_kg",
            "gross_tank_volume_m3", "fuel_cost")
    return {
        "inputs": FLOW,
        "summary": {k: summary[k] for k in keys},
        "direct_required_fuel_mass_kg": direct.required_fuel_mass_kg,
        "direct_gross_tank_volume_m3": direct.gross_tank_volume_m3,
        "f14_nan_text_price": outcome({"economics": {"fuel_price_per_kg": "nan"}}),
        "f14_negative_price": outcome({"economics": {"fuel_price_per_kg": -6.0}}),
        "f15_list_economics": outcome({"economics": [6.0]}),
    }


def constants_review():
    """Revision G: each module constant against its NIST re-read."""
    from digitalmodel.alt_fuel_ship_sizing import constants

    return [{"name": name, "module_value": getattr(constants, name), "nist_value": nist,
             "relative_difference_percent": 100.0 * (getattr(constants, name) - nist) / nist,
             "basis": basis, "locator": locator}
            for name, nist, basis, locator in CONSTANTS_REVIEW]


def wind_assist(af):
    """Retain signed lookups alongside the credit actually taken for each bin."""
    from digitalmodel.alt_fuel_ship_sizing.constants import KNOT_MPS

    matrix = af.ThrustMatrix.from_lists(**WIND["matrix"])
    rose = [af.WindRoseBin(*row) for row in WIND["rose"]]
    result = af.wind_assist_saving(matrix, rose, WIND["ship_speed_kn"],
                                   WIND["required_shaft_power_kw"], WIND["propulsive_efficiency"])
    return {
        "inputs": WIND,
        "ship_speed_mps": WIND["ship_speed_kn"] * KNOT_MPS,
        "signed_thrust_kn": [af.interpolate_thrust(matrix, b.tws_mps, b.twa_deg) for b in rose],
        "calm_probability": 1 - sum(b.probability for b in rose),
        **asdict(result),
    }


def trade_study(af):
    """Shaft power at speed and the F8 to F10 outcomes through the public API."""
    tank = af.TankParameters(**TANK)
    base = dict(distance_nm=200.0, hotel_load_kw=CHAIN["hotel_load_kw"],
                eta_electric_drivetrain=CHAIN["eta_electric_drivetrain"],
                eta_fuel_cell_lhv=CHAIN["eta_fuel_cell_lhv"], tank=tank, fuel=af.lh2_fuel_properties(),
                reference_speed_kn=TRADE["reference_speed_kn"],
                reference_shaft_power_kw=TRADE["reference_shaft_power_kw"])
    cube = af.TradeStudyInputs(**base)
    curve = af.TradeStudyInputs(**base, speed_power_curve=[tuple(pt) for pt in TRADE["curve"]])

    def refused(make):
        try:
            make()
        except ValueError as exc:
            return f"ValueError: {exc}"
        except Exception as exc:  # noqa: BLE001 - recorded as the defect it is
            return f"{type(exc).__name__}: {exc}"
        return "accepted"

    matrix = af.ThrustMatrix(tws_mps=(5.0, 10.0), twa_deg=(90.0, 180.0),
                             thrust_kn=((10.0, 5.0), (40.0, 20.0)))
    wind = af.WindAssistInputs(matrix=matrix, wind_rose=[af.WindRoseBin(10.0, 90.0, 1.0)],
                               propulsive_efficiency=0.7)
    (wind_only,) = af.run_trade_study(af.TradeStudyInputs(**base, wind=wind), [10.0], [True])
    return {
        "inputs": TRADE,
        "cube_law_kw": [af.shaft_power_at_speed(cube, v) for v in TRADE["speeds_kn"]],
        "curve_kw": af.shaft_power_at_speed(curve, TRADE["curve_speed_kn"]),
        "f8_zero_iterations": refused(lambda: af.size_fuel_chain(
            200.0, 10.0, 950.0, 100.0, 0.95, 0.5, tank, af.lh2_fuel_properties(), max_iterations=0)),
        "f9_zero_reference_speed": refused(lambda: af.shaft_power_at_speed(
            af.TradeStudyInputs(**{**base, "reference_speed_kn": 0.0}), 12.0)),
        "f10_wind_only_saving_percent": wind_only["fuel_saving_vs_no_wind_percent"],
    }


def scope_names():
    """Declared public names imported from the modules in scope, and the rest."""
    tree = ast.parse((ROOT / PACKAGE / "__init__.py").read_text(encoding="utf-8"))
    imported, declared = [], []
    for node in tree.body:
        if isinstance(node, ast.ImportFrom) and node.module.rsplit(".", 1)[-1] in SCOPE:
            imported += [a.name for a in node.names]
        if isinstance(node, ast.Assign) and any(isinstance(t, ast.Name) and t.id == "__all__" for t in node.targets):
            declared = [e.value for e in node.value.elts]
    return [n for n in declared if n in imported], [n for n in declared if n not in imported]


def inventory_rows():
    """Bind the inventory to the package's declared names from the modules in scope."""
    names, _ = scope_names()
    if set(names) != set(INVENTORY):
        raise ValueError(f"Public API inventory has drifted: {sorted(set(names) ^ set(INVENTORY))}")
    return "".join(
        f"<tr><td><code>{html.escape(n)}</code></td><td>{html.escape(INVENTORY[n][0])}</td>"
        f"<td>{html.escape(INVENTORY[n][1])} [S]</td></tr>" for n in names)


def render(data):
    """Render a self-contained report in the existing house typography."""
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    esc = html.escape
    t = data["tonnage"]
    c, p, f = t["cargo_ship"], t["with_passengers"], t["floors"]
    aw, sf = data["apparent_wind"], data["sail_forces"]
    fc = data["fuel_chain"]
    ts = data["trade_study"]
    wind = data["wind_assist"]
    wf = data["workflow"]
    f5 = data["f5_side_sign"]
    wind_rows = "".join(
        f"<tr><td>{b['tws_mps']:g}</td><td>{b['twa_deg']:g}</td><td>{b['probability']:.2f}</td>"
        f"<td>{signed:.2f}</td><td>{b['thrust_kn']:.2f}</td><td>{b['power_saving_kw']:.3f}</td>"
        f"<td>{b['probability'] * b['power_saving_kw']:.3f}</td></tr>"
        for signed, b in zip(wind["signed_thrust_kn"], wind["bins"], strict=True))
    trade_rows = "".join(
        f"<tr><td>{v:.1f}</td><td>{(v / 10.0) ** 3:.3f}</td><td>{kw:.3f}</td></tr>"
        for v, kw in zip(ts["inputs"]["speeds_kn"], ts["cube_law_kw"], strict=True))
    fco, fcl = fc["consumed"], fc["lost"]
    lh2 = fc["inputs"]["fuel"]
    worst = max(data["constants_review"], key=lambda r: abs(r["relative_difference_percent"]))
    const_rows = "".join(
        f"<tr><td><code>{esc(r['name'])}</code></td><td>{r['module_value']:g}</td><td>{r['nist_value']:.6g}</td>"
        f"<td>{r['relative_difference_percent']:+.3f}</td><td>{esc(r['basis'])}</td></tr>"
        for r in data["constants_review"])
    leg_rows = "".join(
        f"<tr><td>{esc(mode)}</td><td>{r['index']}</td><td>{esc(r['leg_type'])}</td><td>{r['duration_h']:.1f}</td>"
        f"<td>{r['fuel_burned_kg']:.2f}</td><td>{r['bog_generated_kg']:.3f}</td><td>{r['bog_consumed_kg']:.3f}</td>"
        f"<td>{r['bog_lost_kg']:.3f}</td></tr>"
        for mode, res in (("consumed", fco), ("lost", fcl)) for r in res["legs"])
    _, rest = scope_names()
    if rest:
        raise ValueError(f"Unreviewed package exports: {rest}")
    history = "".join(
        f"<tr><td>{esc(r['revision'])}</td><td>{esc(r['date'])}</td><td>{esc(r['change'])}</td></tr>"
        for r in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(q)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / q).read_bytes()).hexdigest()}</code></li>"
        for q in SOURCES)
    ton_rows = "".join(
        f"<tr><td>{esc(k.replace('_', ' '))}</td><td>{TONNAGE_CASES[k][0]:.0f}; {TONNAGE_CASES[k][1]:.0f}</td>"
        f"<td>{TONNAGE_CASES[k][2]:.1f}; {TONNAGE_CASES[k][3]:.1f}</td><td>{TONNAGE_CASES[k][4]}; {TONNAGE_CASES[k][5]}</td>"
        f"<td>{v['gross_tonnage']:.2f}</td><td>{v['draught_depth_factor']:.6f}</td><td>{v['cargo_term']:.2f}</td>"
        f"<td>{v['passenger_term']:.2f}</td><td>{v['net_tonnage']:.2f}</td>"
        f"<td>{'yes' if v['cargo_term_floor_applied'] else 'no'}; {'yes' if v['nt_floor_applied'] else 'no'}</td></tr>"
        for k, v in t.items())
    sweep = "".join(
        f"<tr><td>{r['twa_deg']:.0f}</td><td>{r['aws_mps']:.3f}</td><td>{r['awa_deg']:.2f}</td><td>{r['cl']:.4f}</td>"
        f"<td>{r['cd']:.4f}</td><td>{r['thrust_n'] / 1e3:.2f}</td><td>{r['side_force_n'] / 1e3:.2f}</td>"
        f"<td>{r['heeling_moment_nm'] / 1e3:.1f}</td></tr>" for r in data["twa_sweep"])
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Alternative-fuel ship sizing module report</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Alternative-fuel ship sizing module report</h1>
<p>Revision {CHANGES[-1]['revision']} · {CHANGES[-1]['date']} · digitalmodel · Draft for technical review. Screening result. Verify with a qualified engineer before use.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p><b>Wind assist at 12 kn.</b> Retain the full 500 kW calm-water demand for sizing. The assumed wind rose reduces mean shaft demand by {wind['expected_power_saving_kw']:.3f} kW ({100 * wind['saving_fraction']:.3f} %) to {wind['effective_shaft_power_kw']:.3f} kW [H, S]. Calm conditions and stowed operation still need the full power. Actual route savings are not established because measured winds and a validated device matrix are missing.</p>
<p>A synthetic ship with 50 000 m<sup>3</sup> of enclosed volume and 30 000 m<sup>3</sup> of cargo space, 10 m draught and 15 m depth, has GT {c['gross_tonnage']:.2f} and NT {c['net_tonnage']:.2f} by ITC 1969 Annex I Regs 3 and 4; with 100 cabin and 200 other passengers NT is {p['net_tonnage']:.2f}; with 5 000 m<sup>3</sup> of cargo space and 4 m draught both Reg 4 floors govern and NT is 0.30 GT = {f['net_tonnage']:.2f} [H, S]. A synthetic 1 000 m<sup>2</sup> rig on a ship at 6 m/s in a 10 m/s beam true wind sees {aw['aws_mps']:.4f} m/s at {aw['awa_deg']:.4f} deg and gives {sf['thrust_n'] / 1e3:.3f} kN of thrust and {sf['side_force_n'] / 1e3:.3f} kN of side force [H, S]. All values agree with the hand arithmetic in section 5 to a relative tolerance of 1e-9 [T]. A synthetic LH2 fuel-cell ship with 950 kW shaft power and 100 kW hotel load burns {fc['fuel_mass_flow_kg_per_h']:.4f} kg/h at sea; over 200 nm at 10 kn, 24 h in port and 100 nm at 10 kn it needs {fco['required_fuel_mass_kg']:.3f} kg of LH2 and a {fco['gross_tank_volume_m3']:.3f} m<sup>3</sup> gross tank when sea BOG feeds the fuel cell (port BOG of {fco['bog_lost_kg']:.3f} kg is carried), and {fcl['required_fuel_mass_kg']:.3f} kg in {fcl['gross_tank_volume_m3']:.3f} m<sup>3</sup> when all BOG is vented [H, S]. The converged tank satisfies its own fixed point to 1e-9 [T]. These are concept estimates, not an admeasurement, a performance prediction or a tank design.</p>
<p>The code review found two defects, now fixed: <code>tonnage</code> took NaN, infinite, fractional and bool passenger counts (NaN gave NT NaN, infinity gave NT infinity), and <code>apparent_wind</code> and <code>sail_forces_apparent</code> returned NaN or infinite forces for non-finite speeds, angles and heights. Revision B adds two more fixed defects in the fuel chain (F6, F7). Revision C adds <code>trade_study</code>: 950 kW at 10 kn scales by the cube law to {ts['cube_law_kw'][3]:.3f} kW at 12 kn, and a curve through (8 kn, 500 kW) and (12 kn, 1600 kW) gives {ts['curve_kw']:.3f} kW at 10 kn [H, S]. It fixes three more defects (F8 to F10); the one that misled was a 0 % fuel saving reported for a wind-assist case that had no no-wind case to compare with. Three findings stayed open, F3 to F5 (section 8). Revision D adds the wind calculation and addresses F11 and F12. Revision E fixes F4 and revision F fixes F3; revision I fixes F5. Revision G re-reads the twelve fuel constants from NIST: all agree within 0.1 % (Table 9), and F13 corrects three docstring statements. Revision H reviews the engine route <code>workflow</code>: on a 200 nm passage at 10 kn it returns the <code>size_fuel_chain</code> values ({wf['summary']['required_fuel_mass_kg']:.3f} kg) and a fuel cost of {wf['summary']['fuel_cost']:.3f} at 6 per kg [H, S]; it fixes F14 (the fuel price bypassed the numeric checks) and F15 (non-mapping sections). Revision J lists the published values beside the assumed LH2 density and NBP in Table 2 (F16).</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> is a concept-design sizing toolkit for LH2, NH3 and methanol ships, routed through the engine basename <code>alt_fuel_ship_sizing</code> [S]. This report covers <code>tonnage.py</code>, <code>sail_forces.py</code>, <code>lh2_fuel_chain.py</code>, <code>wind_assist.py</code> and the shaft power and saving column of <code>trade_study.py</code>. Revision G reviews <code>constants.py</code> and revision H the engine route in <code>workflow.py</code>. The <code>naval_architecture.tonnage</code> facade delegates to the same tonnage equations and adds its own input checks [S].</p>
<h2 id="s3">3. Input basis</h2>
<p>The ship, rig and wind cases are assumed [H]. The rig polar is invented for this report and represents no rig; the module holds no rig coefficients and takes air density as a caller input [S].</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>Enclosed volume V; cargo volume Vc</td><td>50 000; 30 000 (5 000 in the floors case)</td><td>m3</td><td>[H]</td></tr>
<tr><td>Moulded draught d; depth D</td><td>10.0 (4.0 in the floors case); 15.0</td><td>m</td><td>[H]</td></tr>
<tr><td>Passengers N1; N2</td><td>0; 0 or 100; 200</td><td>-</td><td>[H]</td></tr>
<tr><td>Reg 3 and Reg 4 coefficients: 0.2, 0.02, 1.25, 10 000, (4d/3D)<sup>2</sup> &le; 1, 0.25 GT, 0.30 GT, N1 + N2 &lt; 13</td><td>as stated</td><td>-</td><td>[S] ITC 1969 Annex I Regs 3 and 4 (UNTS vol. 1291, I-21264, pp. 15-16, cited in <code>tests/naval_architecture/test_tonnage.py</code>)</td></tr>
<tr><td>Ship speed; true wind speed; true wind angle</td><td>{SAIL['ship_speed_mps']:.1f}; {SAIL['tws_mps']:.1f}; {SAIL['twa_deg']:.0f}</td><td>m/s; m/s; deg</td><td>[H]</td></tr>
<tr><td>Sail area; air density; centre of effort height</td><td>{SAIL['area_m2']:.0f}; {SAIL['air_density_kg_m3']:.3f}; {SAIL['centre_of_effort_m']:.1f}</td><td>m2; kg/m3; m</td><td>[H] caller inputs</td></tr>
<tr><td>Shaft power; hotel load</td><td>{CHAIN['shaft_power_kw']:.0f}; {CHAIN['hotel_load_kw']:.0f}</td><td>kW</td><td>[H]</td></tr>
<tr><td>Drivetrain efficiency; fuel-cell efficiency (LHV); fuel margin</td><td>{CHAIN['eta_electric_drivetrain']:.2f}; {CHAIN['eta_fuel_cell_lhv']:.2f}; {CHAIN['fuel_margin_fraction']:.2f}</td><td>-</td><td>[H]</td></tr>
<tr><td>Voyage legs</td><td>200 nm at 10 kn; 24 h port; 100 nm at 10 kn</td><td>nm; kn; h</td><td>[H]</td></tr>
<tr><td>Tank ullage; L/D; insulation heat flux</td><td>{TANK['ullage_fraction']:.2f}; {TANK['length_to_diameter']:.1f}; {TANK['insulation_heat_flux_w_per_m2']:.1f}</td><td>-; -; W/m2</td><td>[H]</td></tr>
<tr><td>LH2 density</td><td>{lh2['density_kg_per_m3']}</td><td>kg/m3</td><td>[A] assumed, the <code>constants.py</code> preset. Published saturated-liquid parahydrogen at 101.325 kPa: 70.828 (Leachman et al. 2009, Table 13, p. 745) and 70.78 (NBS Monograph 168, 1981, section 1.2.15, p. 1-26). 70.85 is 0.031 % above 70.828 and is closer to normal hydrogen at its NBP, 70.848 (Leachman Table 14); the gross tanks of section 5 would be 0.03 % larger with 70.828 (F16).</td></tr>
<tr><td>LH2 LHV</td><td>{lh2['lhv_mj_per_kg']}</td><td>MJ/kg</td><td>[S] from the CODATA enthalpy of formation of water vapour, -241.826 &plusmn; 0.040 kJ/mol (Cox, Wagman et al. 1984, NIST Chemistry WebBook), and M(H<sub>2</sub>) = 2.01588 g/mol: 241.826/2.01588 = 119.9605. The DOE Hydrogen Analysis Resource Center attribution in <code>constants.py</code> is not confirmed.</td></tr>
<tr><td>LH2 latent heat</td><td>{lh2['heat_of_vaporization_kj_per_kg']}</td><td>kJ/kg</td><td>[S] Leachman et al. 2009, Table 13, at 101.325 kPa: 446.06 - (-0.00251) = 446.06, rounded.</td></tr>
<tr><td>LH2 NBP (storage temperature)</td><td>{lh2['storage_temperature_k']}</td><td>K</td><td>[A] assumed, the <code>constants.py</code> preset. Published parahydrogen NBP: 20.271 (Leachman et al. 2009, Table 13) and 20.268 on the NBS-55 scale (NBS Monograph 168, section 1.2.15). It enters only through a U-value; the heat flux here is a given input, so it does not change any result (F16).</td></tr>
<tr><td>Wind case speed, shaft demand, propulsive efficiency</td><td>12, 500, 0.70</td><td>kn, kW, dimensionless</td><td>[H] assumed independently of the trade study</td></tr>
<tr><td>Speed conversion</td><td>1852 / 3600</td><td>m/s per kn</td><td>[N, S]</td></tr>
<tr><td>Thrust rows at 5 and 10 m/s, columns at 0 and 90 deg</td><td>{' and '.join(str(tuple(row)) for row in WIND['matrix']['thrust_kn'])}</td><td>kN</td><td>[H] assumed matrix. Table 8 gives the assumed rose.</td></tr>
<tr><td>Polar AWA; CL; CD</td><td>{', '.join(f'{v:.0f}' for v in POLAR['awa_deg'])}; {', '.join(f'{v:.1f}' for v in POLAR['cl'])}; {', '.join(f'{v:.1f}' for v in POLAR['cd'])}</td><td>deg; -; -</td><td>[H] synthetic</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used, with sources.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>Reg 3: GT = K1 V, K1 = 0.2 + 0.02 log10 V. Reg 4: NT = K2 Vc (4d/3D)<sup>2</sup> + K3 (N1 + N2/10), K2 = 0.2 + 0.02 log10 Vc, K3 = 1.25 (GT + 10 000)/10 000; (4d/3D)<sup>2</sup> at most 1; the cargo term at least 0.25 GT; N1 and N2 taken as zero when N1 + N2 &lt; 13; NT at least 0.30 GT. Apparent wind: u = V + TWS cos TWA, v = TWS sin TWA, AWS = (u<sup>2</sup> + v<sup>2</sup>)<sup>1/2</sup>, AWA = atan2(v, u). Lift and drag 0.5 &rho; AWS<sup>2</sup> A C<sub>L</sub>, C<sub>D</sub>; thrust X = L sin AWA - D cos AWA; side force Y = |L cos AWA + D sin AWA|; heeling moment Y z<sub>ce</sub> [S]. Fuel chain: P<sub>elec</sub> = P<sub>shaft</sub>/&eta;<sub>e</sub> + P<sub>hotel</sub>; mdot = (P<sub>elec</sub>/&eta;<sub>fc</sub>) 3.6/LHV [kg/h]; tank D = (4 V/(&pi; L/D))<sup>1/3</sup>, A = &pi; D L + &pi; D<sup>2</sup>/2; Q = q A, BOG = Q/h<sub>vap</sub>; BOR referenced to &rho; V (1 - ullage). Required fuel m = burn (1 + margin) + lost BOG(m), solved by fixed-point iteration; port BOG is always lost, sea BOG is lost only with <code>bog_handling = "lost"</code> [S].</p>
<p>The wind calculation assumes port and starboard symmetry. <code>fold_twa_deg</code> maps angles to 0 through 180 deg. The lookup clamps angles and high speeds to the grid, scales thrust below the first positive speed by the squared speed ratio when the grid starts above zero, and interpolates bilinearly inside. Each <code>WindAssistBinResult</code> credits the lesser of shaft demand and max(thrust, 0) × ship speed / efficiency. Probability weights apply after this cap. A device that would add drag is assumed stowed without penalty [H, S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Public names of the package (<code>__all__</code>) from the five modules in scope.</p>
<h2 id="s5">5. Worked example</h2>
<p><b>Cargo ship.</b> K1 = 0.2 + 0.02 log10 50 000 = {c['k1']:.6f}; GT = K1 x 50 000 = {c['gross_tonnage']:.4f}. K2 = 0.2 + 0.02 log10 30 000 = {c['k2']:.6f}; (4 x 10 / (3 x 15))<sup>2</sup> = (8/9)<sup>2</sup> = {c['draught_depth_factor']:.6f}; cargo term K2 x 30 000 x 64/81 = {c['cargo_term']:.4f}, above 0.25 GT = {0.25 * c['gross_tonnage']:.4f}; NT = {c['net_tonnage']:.4f}, above 0.30 GT [H].</p>
<p><b>With passengers.</b> K3 = 1.25 (GT + 10 000)/10 000 = {p['k3']:.6f}; passenger term K3 (100 + 200/10) = {p['passenger_term']:.4f}; NT = {p['net_tonnage']:.4f} [H].</p>
<p><b>Floors.</b> Vc 5 000 m<sup>3</sup>, d 4 m: K2 = {f['k2']:.6f}, (16/45)<sup>2</sup> = {f['draught_depth_factor']:.6f}, K2 Vc (4d/3D)<sup>2</sup> = {f['k2'] * 5000 * f['draught_depth_factor']:.4f}, below 0.25 GT, so the cargo term is 0.25 GT = {f['cargo_term']:.4f}; that is below 0.30 GT, so NT = 0.30 GT = {f['net_tonnage']:.4f} [H].</p>
<p><b>Sail.</b> u = 6 + 10 cos 90&deg; = 6 m/s, v = 10 m/s; AWS = 136<sup>1/2</sup> = {aw['aws_mps']:.6f} m/s; AWA = atan2(10, 6) = {aw['awa_deg']:.6f} deg. AWA lies between the 30 and 60 deg points of the polar; with f = (AWA - 30)/30, C<sub>L</sub> = 1.2 + 0.4 f = {sf['cl']:.6f}, C<sub>D</sub> = 0.2 + 0.1 f = {sf['cd']:.6f}. 0.5 x 1.225 x 136 x 1 000 = 83 300 N; L = {sf['lift_n']:.4f} N, D = {sf['drag_n']:.4f} N; thrust L sin AWA - D cos AWA = {sf['thrust_n']:.4f} N; side force = {sf['side_force_n']:.4f} N; heeling moment x 30 m = {sf['heeling_moment_nm']:.3f} N m [H].</p>
<p><b>Fuel chain.</b> P<sub>elec</sub> = 950/0.95 + 100 = {fc['electrical_power_kw']:.1f} kW; fuel LHV power 1100/0.5 = 2200 kW; mdot = 2200 x 3.6/{lh2['lhv_mj_per_kg']} = {fc['fuel_mass_flow_kg_per_h']:.6f} kg/h. Sea hours 200/10 + 100/10 = 30 h; burn {fc['fuel_mass_flow_kg_per_h']:.6f} x 30 = {fco['voyage_fuel_kg'] / 1.1:.4f} kg; with the 10 % margin {fco['voyage_fuel_kg']:.4f} kg. Consumed handling: the 24 h port dwell adds one day of BOG. At m = {fco['required_fuel_mass_kg']:.4f} kg, net volume m/{lh2['density_kg_per_m3']} = {fco['net_tank_volume_m3']:.5f} m<sup>3</sup>, gross /0.92 = {fco['gross_tank_volume_m3']:.5f} m<sup>3</sup>, D = {fco['tank']['diameter_m']:.6f} m, A = {fco['tank']['surface_area_m2']:.5f} m<sup>2</sup>, Q = 5 A = {fco['boil_off']['heat_leak_w']:.4f} W, BOG = Q x 86 400/(446 x 1 000) = {fco['boil_off']['bog_kg_per_day']:.5f} kg/day, and {fco['voyage_fuel_kg']:.4f} + {fco['bog_lost_kg']:.4f} = {fco['required_fuel_mass_kg']:.4f} kg returns the same m. Lost handling adds the BOG of all 54 h: m = {fcl['required_fuel_mass_kg']:.4f} kg, BOG {fcl['boil_off']['bog_kg_per_day']:.5f} kg/day x 54/24 = {fcl['bog_lost_kg']:.4f} kg [H].</p>
<table><thead><tr><th>Case</th><th>V; Vc [m3]</th><th>d; D [m]</th><th>N1; N2</th><th>GT</th><th>(4d/3D)<sup>2</sup></th><th>Cargo term</th><th>Passenger term</th><th>NT</th><th>Floors applied (cargo; NT)</th></tr></thead><tbody>{ton_rows}</tbody></table>
<p class="caption">Table 4. ITC 1969 tonnage of the three synthetic cases from the public API.</p>
<p><b>Trade study.</b> Cube law P = P<sub>ref</sub> (V / V<sub>ref</sub>)<sup>3</sup> with 950 kW at 10 kn: 6 kn gives 950 x 0.216 = 205.2 kW, 8 kn 950 x 0.512 = 486.4 kW, 12 kn 950 x 1.728 = 1641.6 kW. Curve: 500 + (1600 - 500) x (10 - 8)/(12 - 8) = 1050 kW at 10 kn [H]. The API gives {', '.join(f'{kw:.3f}' for kw in ts['cube_law_kw'])} kW and {ts['curve_kw']:.3f} kW (Table 5). The cube law is a concept-stage scaling for small speed changes; it is not a resistance prediction [S].</p>
<table><thead><tr><th>Speed [kn]</th><th>(V / 10)<sup>3</sup></th><th>Shaft power [kW]</th></tr></thead><tbody>{trade_rows}</tbody></table>
<p class="caption">Table 5. Shaft power at speed by the cube law from 950 kW at 10 kn [H, S].</p>
<p><b>Workflow.</b> The router takes the fuel-chain ship on one 200 nm passage at 10 kn with fuel at 6 per kg. Sea hours 200/10 = {wf['summary']['endurance_hours']:.1f} h; burn {fc['fuel_mass_flow_kg_per_h']:.6f} x 20 x 1.1 = {wf['summary']['voyage_fuel_kg']:.4f} kg. With one sea leg and consumed BOG the lost BOG is {wf['summary']['bog_lost_kg']:g} kg, so the required mass is {wf['summary']['required_fuel_mass_kg']:.4f} kg, the value <code>size_fuel_chain</code> returns for the same inputs ({wf['direct_required_fuel_mass_kg']:.4f} kg, gross tank {wf['direct_gross_tank_volume_m3']:.5f} m<sup>3</sup>). Fuel cost 6 x {wf['summary']['required_fuel_mass_kg']:.4f} = {wf['summary']['fuel_cost']:.4f} (currency of the caller's price) [H, S].</p>
<p><b>Wind rose.</b> At 7.5 m/s, 300 deg folds to 60 deg. Two thirds across each row gives −10 + 60 × 2/3 = 30 kN and −20 + 120 × 2/3 = 60 kN. Halfway between rows gives 45 kN. At 15 m/s and 150 deg the upper corner gives 100 kN. At 2.5 m/s on the beam the lower row gives 50 × (2.5/5)² = 12.5 kN. The headwind gives −10 kN and earns zero credit [H, S].</p>
<p>At 12 × 1852/3600 = {wind['ship_speed_mps']:.6f} m/s [N], 100 kN could displace {100 * wind['ship_speed_mps'] / WIND['propulsive_efficiency']:.3f} kW, above the 500 kW limit. Only that bin reaches the cap. The mean saving is (0.4 × 45 + 0.1 × 12.5) × (12 × 1852/3600) / 0.70 + 0.2 × 500 = {wind['expected_power_saving_kw']:.3f} kW. The remaining {wind['calm_probability']:.0%} probability outside the rose is calm [H, S].</p>
<h2 id="s6">6. Checks</h2>
<p>The published grid example [G] uses 2x³ + 3y² − z. Interpolation in z is exact, so each fixed-z slice provides a bilinear check. At (2.1, 6.2, 8.3) and (3.3, 5.2, 7.1) the test compares the lookup with 125.80469388 and 146.30069388 respectively, within 5 × 10<sup>−9</sup> [T]. These values have no ship units.</p>
<p><code>test_alt_fuel_wind_assist_review_7115.py</code> checks F11 and F12, and <code>test_alt_fuel_workflow_review_7115.py</code> checks F14, F15 and the fuel cost, and the conversion at 1 kn against 0.5144444 m/s [N] within rounding (0.00000005 m/s). The report test checks signed thrust, credit, saving and residual demand to 1e-9 relative or absolute [T].</p>
<p><code>tests/reporting/test_alt_fuel_ship_sizing_module_report.py</code> repeats the section 5 arithmetic on the committed <a href="results.json">results.json</a> and on an API replay, rebuilds the report byte for byte and checks the manifest digests. <code>tests/naval_architecture/test_alt_fuel_review_7115.py</code> pins F1 and F2, and <code>test_alt_fuel_fuel_chain_review_7115.py</code> pins F6 and F7, and <code>test_alt_fuel_trade_study_review_7115.py</code> pins F8 to F10 and the 12 kn cube-law value; <code>test_alt_fuel_tonnage_inputs_7115.py</code> pins F4 and <code>test_alt_fuel_tonnage_draught_7115.py</code> pins F3; <code>tests/naval_architecture/test_tonnage.py</code> and <code>test_alt_fuel_ship_sizing_sail_forces.py</code> hold the earlier hand checks [T]. The comparator class is hand arithmetic on the regulation formulae and the velocity triangle; no admeasured ship, wind-tunnel polar or sea-trial thrust is compared.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>TWA [deg]</th><th>AWS [m/s]</th><th>AWA [deg]</th><th>C<sub>L</sub></th><th>C<sub>D</sub></th><th>Thrust [kN]</th><th>Side force [kN]</th><th>Heeling moment [kN m]</th></tr></thead><tbody>{sweep}</tbody></table>
<p class="caption">Table 6. Sail forces of the synthetic rig against true wind angle, ship 6 m/s, true wind 10 m/s. A negative thrust is drag added by the rig.</p>
<p>Head wind (TWA 0) gives AWS 16 m/s at AWA 0 and the rig adds drag; of the angles swept, thrust is largest with the true wind on the beam (TWA 90 deg), where the apparent wind is 59 deg off the bow. Displayed values are rounded; <a href="results.json">results.json</a> keeps 10 significant digits.</p>
<table><thead><tr><th>BOG handling</th><th>Leg</th><th>Type</th><th>Hours</th><th>Fuel burned [kg]</th><th>BOG generated [kg]</th><th>BOG consumed [kg]</th><th>BOG lost [kg]</th></tr></thead><tbody>{leg_rows}</tbody></table>
<p class="caption">Table 7. Per-leg fuel and boil-off of the synthetic LH2 voyage at the converged tank size, for consumed and lost BOG handling.</p>
<p>Venting all BOG raises the required LH2 by {fcl['required_fuel_mass_kg'] - fco['required_fuel_mass_kg']:.3f} kg and the gross tank by {fcl['gross_tank_volume_m3'] - fco['gross_tank_volume_m3']:.3f} m<sup>3</sup>. The BOR of {fco['boil_off']['bog_rate_percent_per_day']:.3f} %/day follows from the synthetic 5 W/m<sup>2</sup> heat flux on a 35 m<sup>3</sup> tank; it is not a measured tank figure. On both sea legs the BOG rate stays below the burn rate, so the consumed assumption holds and no warning is raised [S].</p>
<table><thead><tr><th>TWS [m/s]</th><th>TWA [deg]</th><th>Probability</th><th>Signed thrust [kN]</th><th>Credit [kN]</th><th>Saving [kW]</th><th>Weighted saving [kW]</th></tr></thead><tbody>{wind_rows}</tbody></table>
<p class="caption">Table 8. Assumed wind rose at 12 kn. The last column sums to {wind['expected_power_saving_kw']:.3f} kW before rounding [H, S].</p>
<table><thead><tr><th>Constant</th><th>Module</th><th>NIST</th><th>Difference [%]</th><th>NIST basis</th></tr></thead><tbody>{const_rows}</tbody></table>
<p class="caption">Table 9. Revision G constants review: each fuel constant of <code>constants</code> against its NIST Chemistry WebBook re-read; locators in <a href="results.json">results.json</a> [W].</p>
<p>All twelve constants agree with NIST within 0.1 %. The largest difference is <code>{esc(worst['name'])}</code>, {worst['module_value']:g} against {worst['nist_value']:.6g} ({worst['relative_difference_percent']:+.3f} %); the next are the ammonia density (682.0 against 681.635 kg/m<sup>3</sup>, +0.054 %) and the methanol boiling point (337.8 K, the NIST phase-change average, against 337.632 K from the fluid equation of state). The constants are kept; the worked cases do not change [W, S].</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> <code>tonnage(50000, 30000, 10, 15, 0, nan)</code> returned NT NaN and <code>inf</code> returned NT infinity; fractional and bool counts were accepted. Counts must now be nonnegative integers, as in the <code>naval_architecture.tonnage</code> facade [S, T].</li>
<li><b>F2, fixed.</b> <code>apparent_wind</code> and <code>sail_forces_apparent</code> passed NaN or infinite speeds, angles and centre-of-effort heights through to NaN or infinite forces; they now raise ValueError [S, T].</li>
<li><b>F3, fixed (revision F).</b> <code>alt_fuel_ship_sizing.tonnage</code> accepted a draught above the moulded depth (the factor was then capped at 1), which the facade refuses as outside concept screening. The shared equations now raise ValueError for d &gt; D; the Reg 4 unity cap still applies for 0.75 D &lt; d &le; D (d = D = 12 m gives factor 1) [S, T].</li>
<li><b>F4, fixed (revision E).</b> The volume and dimension inputs of <code>alt_fuel_ship_sizing.tonnage</code> accepted bools (True as 1 m<sup>3</sup>), and very large values returned inf or NaN where the facade refuses them as unrepresentable. The shared equations now raise ValueError for both [S, T].</li>
<li><b>F5, fixed (revision I).</b> <code>SailCoefficients</code> allows a negative lift coefficient, and angles are folded to [0, 180] deg; the side force and heeling moment were reported as magnitudes, so a side force towards the wind read as one to leeward. Both are now signed about the wind: positive to leeward, negative to windward. With C<sub>L</sub> -1.0, C<sub>D</sub> 0.1, 100 m<sup>2</sup>, 1.225 kg/m<sup>3</sup> and 10 m/s at 60 deg, Y = -6125 cos 60&deg; + 612.5 sin 60&deg; = {f5['side_force_n']:.3f} N and the heeling moment at 30 m is {f5['heeling_moment_nm']:.3f} N m [H, S, T]. Which side of the ship the wind is on is still not reported.</li>
<li><b>F6, fixed.</b> <code>cylindrical_tank_geometry</code> checked only for values at or below zero: a NaN volume or L/D gave a NaN tank, an infinite volume an infinite tank, and an infinite L/D a 0 m diameter with a NaN surface. Both inputs must now be finite and positive [S, T].</li>
<li><b>F7, fixed.</b> <code>size_fuel_chain_voyage</code> and <code>size_fuel_chain</code> checked only for a negative fuel margin: a NaN or infinite margin ran the tank iteration to "did not converge" (RuntimeError) instead of naming the input. It now raises ValueError [S, T].</li>
<li><b>F8, fixed.</b> <code>max_iterations</code> and <code>tolerance_kg</code> were not checked: zero or negative iterations raised "did not converge", 2.5 raised TypeError, and a negative or NaN tolerance could never be met. <code>max_iterations</code> must now be a positive integer and <code>tolerance_kg</code> positive and finite (<code>{esc(ts['f8_zero_iterations'])}</code>) [S, T].</li>
<li><b>F9, fixed.</b> <code>shaft_power_at_speed</code> did not check the cube-law inputs: a zero reference speed raised ZeroDivisionError, a negative reference power gave a negative shaft power and NaN gave NaN. Reference speed, reference power and exponent must now be positive and finite (<code>{esc(ts['f9_zero_reference_speed'])}</code>) [S, T].</li>
<li><b>F10, fixed.</b> <code>run_trade_study</code> wrote a 0 % fuel saving for a wind-assist row when no no-wind case was run at that speed, so a saving that was never computed read as no saving. Such a row now carries None (here: {ts['f10_wind_only_saving_percent']}) [S, T].</li>
<li><b>F11, fixed.</b> Infinite speed could select the top row and text or booleans could become numbers. The wind inputs now require finite numbers in range, positive demand for a defined fraction and no positive thrust in calm. Overflow raises ValueError before the cap [S, T].</li>
<li><b>F12, fixed.</b> Rounding excess in the rose could give negative shaft demand. For totals just above one within tolerance, each weight is divided by the total. Larger excess raises ValueError. The default tolerance of 1e-6 can only be tightened [S, T].</li>
<li><b>F13, fixed (revision G).</b> The <code>constants</code> docstrings carried three statements the NIST re-read does not support: an ammonia density span of 681.9-682.8 kg/m<sup>3</sup> that excludes the NIST value 681.635 kg/m<sup>3</sup>, a methanol combustion enthalpy of -726.1 kJ/mol that is not among the values NIST lists (-725.7, -726.34, -726.5 kJ/mol), and a methanol vaporization enthalpy said to round from 1099 kJ/kg where NIST gives 1101.07 kJ/kg. The docstrings now state the NIST values; no constant value changes [W, S].</li>
<li><b>F14, fixed (revision H).</b> <code>workflow.router</code> read <code>economics.fuel_price_per_kg</code> with <code>float()</code> instead of the numeric parser used for every other input: the text "nan" gave a NaN fuel cost, <code>true</code> a price of 1, a negative price a negative cost, and the text "4750" was accepted. The price must now be a finite non-negative number (<code>{esc(wf['f14_nan_text_price'])}</code>; <code>{esc(wf['f14_negative_price'])}</code>) [S, T].</li>
<li><b>F15, fixed (revision H).</b> A <code>fuel</code>, <code>economics</code>, <code>trade_study</code> or <code>tonnage</code> section given as a list raised AttributeError. It now raises ValueError naming the section (<code>{esc(wf['f15_list_economics'])}</code>) [S, T].</li>
<li><b>F16, open.</b> <code>constants.py</code> cites NBS Monograph 168 and Leachman et al. (2009) for an LH2 density of 70.85 kg/m<sup>3</sup> and an NBP of 20.28 K, but those sources give 70.78 and 70.828 kg/m<sup>3</sup> and 20.268 and 20.271 K for parahydrogen; this report marks both values assumed (Table 2). The constants and their docstrings should be reconciled with the published values [S].</li>
<li>NOT_EVALUATED (wind assist). Device losses, real wind statistics, regulatory credit and resulting fuel savings for this assumed rose are not established.</li>
<li>NOT_EVALUATED (fuel chain): tank structure and supports, pressure build-up in a closed tank, ortho-para conversion heat, heat flux of a real insulation system, partial-fill and sloshing BOG, and the speed-power curve (shaft power is an input).</li>
<li>NOT_EVALUATED: certified admeasurement of V and Vc, exempted spaces, wind gradient and twist over the rig height, rig interaction, hull windage, leeway and the induced resistance of the side force.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>Revision F moved the facade's draught-above-depth check into the shared tonnage equations, so both entry points refuse the same inputs. Revision G re-read the <code>constants</code> from NIST (Table 9). Revision H reviewed the engine route in <code>workflow</code> (F14, F15). Revision I signs the side force and heeling moment about the wind (F5). Revision J leaves F16 open for the LH2 presets in Table 2.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the arithmetic in section 5.</li>
<li>[S] Module source, the regulation formulae and the fuel constants with the sources it states; digests below. ITC 1969 Annex I Regs 3 and 4, formulae only; no text is reproduced.</li>
<li>[G] <a href="https://docs.scipy.org/doc/scipy-1.15.3/reference/generated/scipy.interpolate.RegularGridInterpolator.html">{GRID_SOURCE}</a>. Numerical interpolation check only.</li>
<li>[N] <a href="https://physics.nist.gov/cuu/pdf/sp811.pdf">{KNOT_SOURCE}</a>. This checks the speed conversion only.</li>
<li>[T] The test files named in section 6.</li>
<li>[W] <a href="https://webbook.nist.gov/chemistry/">NIST Chemistry WebBook, SRD 69</a>: fluid tables at 0.101325 MPa and gas and liquid thermochemistry pages, read 28 Dec 2026. Values only; per-constant locators are in results.json.</li>
<li>[A] Assumed: a preset value that the cited sources do not give; Table 2 states the published values beside it.</li>
<li>Leachman, J. W., Jacobsen, R. T, Penoncello, S. G., Lemmon, E. W., Fundamental equations of state for parahydrogen, normal hydrogen, and orthohydrogen, J. Phys. Chem. Ref. Data 38 (3), 721-748 (2009), Tables 13 and 14: <a href="https://srd.nist.gov/jpcrdreprint/1.3160306.pdf">srd.nist.gov</a>.</li>
<li>McCarty, R. D., Hord, J., Roder, H. M., Selected properties of hydrogen (engineering design data), NBS Monograph 168 (1981), section 1.2.15: <a href="https://www.govinfo.gov/content/pkg/GOVPUB-C13-16cf1d9f0c247008262065f7cf144b3e/pdf/GOVPUB-C13-16cf1d9f0c247008262065f7cf144b3e.pdf">govinfo.gov</a>.</li>
<li>NIST Chemistry WebBook, water, gas-phase thermochemistry: <a href="https://webbook.nist.gov/cgi/cbook.cgi?ID=C7732185&amp;Mask=1">webbook.nist.gov</a>; hydrogen molecular weight: <a href="https://webbook.nist.gov/cgi/cbook.cgi?ID=C1333740">webbook.nist.gov</a>.</li>
</ul>
<p>Delivery files: <a href="results.json">results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = f"""# Alternative-fuel ship sizing module report

The [module report](index.html) reviews the `tonnage`, `sail_forces`
and `lh2_fuel_chain` modules of `{PACKAGE}`, works ITC 1969 gross and net
tonnage (with passengers and with the Reg 4 floors), the sail forces of a
synthetic rig and a three-leg LH2 voyage with port dwell by hand, and sweeps the
true wind angle. Revision E fixes F4, revision F fixes F3 and F5 is fixed in revision I.
Revision C adds the shaft power at speed of `trade_study`, worked by hand,
and three more fixed defects (F8 to F10). Revision D adds `wind_assist`, a hand check
of interpolation and wind-rose savings, and fixes F11 and F12. Revision G
re-reads the twelve fuel constants from the NIST Chemistry WebBook (all within
0.1 %) and fixes F13 in their docstrings. Revision H reviews `workflow`
(the engine route) and fixes F14 and F15. The side force and heeling moment
are signed about the wind (positive to leeward) in revision I, which fixes F5.
Revision J marks the LH2 density and NBP assumed, as the cited sources
give other values (F16).

To rebuild from the repository root, run

```sh
PYTHONPATH=src python scripts/reports/build_alt_fuel_ship_sizing_module_report.py --output-dir {OUT}
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_alt_fuel_ship_sizing_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.
"""


def build(output_dir):
    """Write deterministic artifacts and bind their bytes in a manifest."""
    data = calculate()
    output_dir = Path(output_dir)
    output_dir.mkdir(parents=True, exist_ok=True)
    outputs = {"index.html": render(data), "results.json": json_text(data),
               "changes.json": json_text(CHANGES), "README.md": README}
    for name, text in outputs.items():
        (output_dir / name).write_text(text, encoding="utf-8", newline="\n")
    manifest = {
        "schema_version": 1,
        "wind_assist": {"speed_conversion": KNOT_SOURCE, "matrix_and_rose": "assumed",
                        "interpolation_check": GRID_SOURCE,
                        "method": "Bilinear thrust and probability-weighted capped shaft saving, section 5"},
        "digest_convention": "SHA-256 over exact UTF-8 bytes with LF line endings; manifest excludes itself.",
        "sources": {p: hashlib.sha256((ROOT / p).read_bytes()).hexdigest() for p in SOURCES},
        "artifacts": {n: hashlib.sha256((output_dir / n).read_bytes()).hexdigest() for n in outputs},
    }
    (output_dir / "manifest.json").write_text(json_text(manifest), encoding="utf-8", newline="\n")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output-dir", type=Path, required=True)
    build(parser.parse_args().output_dir)


if __name__ == "__main__":
    main()
