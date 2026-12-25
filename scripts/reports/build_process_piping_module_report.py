# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the process_piping module report (#7112) from committed code.

Both --scratch (outside the checkout) and --output-dir must be explicit.
Only public package functions run on synthetic inputs; no licensed text is used.
"""
import math
from pathlib import Path
import sys

sys.path.insert(0, str(Path(__file__).resolve().parent))
import module_report_kit as kit  # noqa: E402

PACKAGE = "src/digitalmodel/process_piping"
MODULES = ("__init__", "_basis", "hydraulics", "npsh", "pressure", "line_sizing", "reverse_osmosis",
           "b31_wall_thickness")
SPEC = kit.ReportSpec(
    slug="process_piping",
    title="Process piping module analysis",
    subtitle="Pipe head loss, friction factor, minor loss, NPSH available and margin, "
             "pump total dynamic head, pressure wall thickness, hydrostatic test pressure "
             "line sizing, a reverse-osmosis stage screen and a four-code B31 wall comparison",
    package=PACKAGE,
    reviewed_revision="7d17115f733bfaa1ae3e73170fb4c00de0c4d6c5",
    builder="scripts/reports/build_process_piping_module_report.py",
    report_test="tests/reporting/test_process_piping_module_report.py",
    sources=[f"{PACKAGE}/{name}.py" for name in MODULES],
    changes=[{"revision": "A", "date": "2026-12-25", "change":
              "Initial module report for #7112: public API inventory of the hydraulics and "
              "pump-suction core, a synthetic worked example checked against hand "
              "calculations, fix F1 (ZeroDivisionError at an underflowing Hazen-Williams "
              "flow), NOT_EVALUATED limits."},
             {"revision": "B", "date": "2026-12-25", "change":
              "Adds pressure.py: the B31.3 304.1.2(a) eq. (3a) wall thickness with corrosion "
              "allowance and mill tolerance, the 304.1.2(b) refusal and the 345.4.2 eq. (24) "
              "hydrostatic test target with its elastic yield screen, two synthetic walls "
              "checked against hand calculations (H6, H7). The review found no defect."},
             {"revision": "C", "date": "2026-12-25", "change":
              "Adds line_sizing.py: the ASHRAE water velocity bound, continuity and "
              "Darcy-Weisbach head loss with Swamee-Jain friction, smallest-NPS selection, "
              "the API RP 14E eq. (2.14) two-phase erosional velocity and the horizontal "
              "isothermal gas outlet, checked against hand calculations (H8 to H12). Fix F2: "
              "size_line refuses a bare string schedule, which iterated as single "
              "characters and reported no candidate without a reason."},
             {"revision": "D", "date": "2026-12-25", "change":
              "Adds reverse_osmosis.py: recovery, the concentrate salt balance, ideal van 't Hoff "
              "osmotic pressures, the mid-stage and exit driving pressures and the flux of one "
              "synthetic stage, checked against hand calculations (H13). Fix F3: an integer too "
              "large for a float raised OverflowError, not ValueError. Fix F4: finite inputs "
              "that overflow returned inf osmotic pressures with driving pressures of exactly "
              "0.0, or an inf flux with feasible=True; both are now refused."},
             {"revision": "E", "date": "2026-12-25", "change":
              "Adds b31_wall_thickness.py: one synthetic pipe compared under B31.1, B31.3, "
              "B31.4 and B31.8, checked against hand calculations (H14), with the tie rule for "
              "the governing code. Fix F5: an integer too large for a float raised "
              "OverflowError in every scalar check of _basis, so in every module of the "
              "package; it is now ValueError. Fix F6: a code block of the wrong type, such as "
              "a tuple for b31_4, raised AttributeError; it is now refused with ValueError "
              "naming the block."}],
    readme_intro=("inventories the hydraulics and pump-suction API of\n"
                  "`src/digitalmodel/process_piping`, works one synthetic example against\n"
                  "independent hand calculations and records fix F1. Revision B adds the\n"
                  "pressure wall thickness and hydrostatic test target; revision C adds\n"
                  "line sizing and fix F2; revision D adds the reverse-osmosis stage\n"
                  "screen and fixes F3 and F4; revision E adds the four-code B31\n"
                  "wall comparison and fixes F5 and F6. All inputs are\n"
                  "synthetic; code values and physical validation are `NOT_EVALUATED`."),
)
INPUTS = {
    "laminar_friction": {"reynolds": 1000.0, "relative_roughness": 0.0},
    "minor_loss": {"velocity_m_s": 2.0, "k": 0.5},
    "fixed_f_pipe": {"length_m": 100.0, "diameter_m": 0.1, "friction_factor": 0.02,
                     "minor_loss_k": 2.0, "flow_m3_s": 0.01},
    "npsh": {"surface_pressure_pa_abs": 101325.0, "vapour_pressure_pa_abs": 2339.0,
             "density_kg_m3": 998.0, "surface_height_m": 2.0, "suction_loss_m": 0.5,
             "npshr_m": 3.0, "required_ratio": 1.1},
    "tdh": {"source_pressure_pa": 0.0, "destination_pressure_pa": 500000.0,
            "density_kg_m3": 1000.0, "source_elevation_m": 0.0,
            "destination_elevation_m": 20.0, "suction_loss_m": 1.0, "discharge_loss_m": 3.0},
    "f1_probe": {"length_m": 100.0, "diameter_m": 0.1, "hazen_williams_c": 130.0,
                 "flow_m3_s": 1e-170},
    # Revision B, pressure.py. S, E, W, Y, c and mill tolerance are synthetic
    # inputs, not values read from B31.3 tables.
    "pressure_design": {"pressure_pa": 5e6, "outside_diameter_m": 0.1683,
                        "allowable_stress_pa": 138e6, "quality_factor": 1.0,
                        "weld_strength_factor": 1.0, "y": 0.4,
                        "corrosion_allowance_m": 1.5e-3, "mechanical_allowance_m": 0.0,
                        "mill_tolerance_fraction": 0.125},
    "special_pressure_pa": 55.2e6,
    "hydrotest": {"design_pressure_pa": 5e6, "design_allowable_pa": 115e6,
                  "test_allowable_pa": 138e6, "design_temperature_k": 450.0,
                  "test_temperature_k": 293.15, "outside_diameter_m": 0.1683,
                  "test_yield_pa": 241e6, "other_longitudinal_stress_pa": 0.0,
                  "component_test_limit_pa": 10e6},
    "hydrotest_walls_m": {"thick_wall": 5e-3, "thin_wall": 2e-3},
    # Revision C, line_sizing.py. Fluid properties, roughness and C are synthetic.
    "water_line": {"phase": "liquid", "flow_m3_s": 0.02, "density_kg_m3": 998.0,
                   "viscosity_pa_s": 1.0e-3, "length_m": 100.0, "roughness_m": 4.5e-5,
                   "fittings_k": 2.0, "elevation_change_m": 5.0},
    "water_candidate_nps": [3.0, 3.5, 4.0, 6.0],
    "two_phase_line": {"phase": "two_phase", "flow_m3_s": 0.05, "density_kg_m3": 100.0,
                       "viscosity_pa_s": None, "length_m": 100.0, "roughness_m": 4.5e-5,
                       "erosional_c_us": 100.0,
                       "erosional_c_basis": "synthetic report input C = 100"},
    "two_phase_limit_m_s": 20.0,
    "gas_line": {"phase": "gas", "density_kg_m3": 50.0, "viscosity_pa_s": 1.2e-5,
                 "length_m": 1000.0, "roughness_m": 4.5e-5, "inlet_pressure_pa_abs": 5e6},
    "gas_flows_m3_s": {"gas_low_drop": 0.05, "gas_isothermal": 0.1},
    "gas_limit_m_s": 60.0,
    # Revision D, reverse_osmosis.py. Flows, concentration, salt passage, pressures and
    # area are synthetic; i = 2 is the ideal full dissociation of a 1:1 salt such as NaCl.
    "ro_stage": {"feed_flow_m3_h": 100.0, "permeate_flow_m3_h": 40.0,
                 "feed_concentration_mol_m3": 600.0, "salt_passage": 0.005,
                 "van_t_hoff_factor": 2.0, "temperature_c": 25.0, "feed_pressure_bar": 60.0,
                 "feed_channel_drop_bar": 1.0, "permeate_pressure_bar": 0.5,
                 "membrane_area_m2": 2000.0},
    # Revision E, b31_wall_thickness.py. Every stress and factor is a synthetic input,
    # not a value read from a code table or a location-class table.
    "b31_wall": {"pressure_pa": 10e6, "outside_diameter_m": 0.27305, "corrosion_allowance_m": 3e-3,
                 "mill_tolerance_fraction": 0.125, "smys_pa": 358e6, "smts_pa": 455e6},
    "b31_1": {"allowable_stress_pa": 130e6, "joint_efficiency": 1.0, "weld_strength_factor": 1.0,
              "y": 0.4},
    "b31_3": {"allowable_stress_pa": 130e6, "quality_factor": 1.0, "weld_strength_factor": 1.0,
              "y": 0.4},
    "b31_4": {"design_factor": 0.72, "joint_factor": 1.0},
    "b31_8": {"design_factor": 0.60, "joint_factor": 1.0, "temperature_derating_factor": 1.0},
}


def calculate(scratch):
    """Run the public functions on the synthetic inputs."""
    kit.check_scratch(scratch)
    from digitalmodel.process_piping.hydraulics import (
        Pipe, friction_factor, minor_loss_head, pipe_head_loss,
    )
    from digitalmodel.process_piping.npsh import check_suction, total_dynamic_head

    p = INPUTS["fixed_f_pipe"]
    pipe = Pipe("A", "B", p["length_m"], p["diameter_m"], minor_loss_k=p["minor_loss_k"],
                friction_factor=p["friction_factor"])
    flow = pipe_head_loss(pipe, p["flow_m3_s"])
    n = dict(INPUTS["npsh"])
    suction = check_suction(**n, required_ratio_basis="synthetic report input")
    tdh = total_dynamic_head(**INPUTS["tdh"])
    probe = INPUTS["f1_probe"]
    hw = Pipe("A", "B", probe["length_m"], probe["diameter_m"],
              hazen_williams_c=probe["hazen_williams_c"])
    tiny = pipe_head_loss(hw, probe["flow_m3_s"])
    return kit.canonical({
        **calculate_pressure(),
        **calculate_line_sizing(),
        **calculate_reverse_osmosis(),
        **calculate_b31_wall(),
        "inputs": INPUTS,
        "laminar_friction_factor": friction_factor(**INPUTS["laminar_friction"]),
        "minor_loss_head_m": minor_loss_head(**INPUTS["minor_loss"]),
        "fixed_f_pipe": {"velocity_m_s": flow.velocity_m_s, "friction_head_m": flow.friction_head_m,
                         "minor_head_m": flow.minor_head_m, "head_loss_m": flow.head_loss_m,
                         "slope_s_m2": flow.slope_s_m2},
        "npsh": {"npsha_m": suction.npsha_m, "margin_m": suction.margin_m,
                 "margin_ratio": suction.margin_ratio, "acceptable": suction.acceptable},
        "tdh": {"pressure_head_m": tdh.pressure_head_m, "static_head_m": tdh.static_head_m,
                "loss_head_m": tdh.loss_head_m, "tdh_m": tdh.tdh_m},
        "f1_probe": {"equivalent_factor_is_nan": math.isnan(tiny.friction_factor),
                     "slope_finite": math.isfinite(tiny.slope_s_m2)},
    })


def calculate_pressure():
    """Revision B: wall thickness, the special-consideration refusal and two test walls."""
    from digitalmodel.process_piping.pressure import (
        PressureDesign, hydrotest_pressure, pressure_thickness,
    )

    design = INPUTS["pressure_design"]
    t = pressure_thickness(PressureDesign(**design))
    try:
        pressure_thickness(PressureDesign(**{**design, "pressure_pa": INPUTS["special_pressure_pa"]}))
        refused = False
    except ValueError as error:
        refused = "304.1.2(b)" in str(error)
    tests = {}
    for name, wall in INPUTS["hydrotest_walls_m"].items():
        h = hydrotest_pressure(**INPUTS["hydrotest"], minimum_test_wall_m=wall)
        tests[name] = {"required_pressure_pa": h.required_pressure_pa,
                       "yield_pressure_limit_pa": h.yield_pressure_limit_pa,
                       "target_pressure_pa": h.target_pressure_pa,
                       "reduced_for_yield": h.reduced_for_yield,
                       "component_limit_satisfied": h.component_limit_satisfied}
    return {"pressure": {
        "thickness": {"pressure_thickness_m": t.pressure_thickness_m,
                      "minimum_finished_thickness_m": t.minimum_finished_thickness_m,
                      "minimum_nominal_thickness_m": t.minimum_nominal_thickness_m},
        "special_consideration_refused": refused,
        "hydrotest": tests}}


def calculate_line_sizing():
    """Revision C: water line, NPS selection, two-phase screen, two gas branches, F2."""
    from digitalmodel.process_piping.line_sizing import (
        Flow, evaluate_line, service_velocity_limit, size_line,
    )

    limit = service_velocity_limit("general_water").value
    water = Flow(**INPUTS["water_line"])
    w = evaluate_line(water, nps=4.0, schedule="40", velocity_limit_m_s=limit)
    chosen = size_line(water, velocity_limit_m_s=limit,
                       candidate_nps=tuple(INPUTS["water_candidate_nps"]))
    rejected = {name: evaluate_line(water, nps=nps, schedule="40",
                                    velocity_limit_m_s=limit).velocity_m_s
                for name, nps in (("nps3", 3.0), ("nps3_5", 3.5))}
    tp = evaluate_line(Flow(**INPUTS["two_phase_line"]), nps=4.0, schedule="40",
                       velocity_limit_m_s=INPUTS["two_phase_limit_m_s"])
    gas = {}
    for name, q in INPUTS["gas_flows_m3_s"].items():
        g = evaluate_line(Flow(**INPUTS["gas_line"], flow_m3_s=q), nps=4.0, schedule="40",
                          velocity_limit_m_s=INPUTS["gas_limit_m_s"])
        gas[name] = {"method": g.method, "velocity_m_s": g.velocity_m_s,
                     "pressure_drop_pa": g.pressure_drop_pa,
                     "outlet_pressure_pa_abs": g.outlet_pressure_pa_abs,
                     "friction_factor": g.friction_factor, "reynolds": g.reynolds}
    try:
        size_line(water, velocity_limit_m_s=limit, schedules="40")
        refused = False
    except ValueError as error:
        refused = "schedules must be a tuple" in str(error)
    return {"line_sizing": {
        "general_water_limit_m_s": limit,
        "water_nps4": {"inner_diameter_m": w.inner_diameter_m, "velocity_m_s": w.velocity_m_s,
                       "reynolds": w.reynolds, "friction_factor": w.friction_factor,
                       "pressure_drop_pa": w.pressure_drop_pa,
                       "within_velocity_limit": w.within_velocity_limit},
        "rejected_velocity_m_s": rejected,
        "selected_nps": chosen.nps,
        "two_phase_nps4": {"velocity_m_s": tp.velocity_m_s,
                           "erosional_velocity_m_s": tp.erosional_velocity_m_s,
                           "within_velocity_limit": tp.within_velocity_limit},
        **gas,
        "bare_string_schedule_refused": refused}}


def _escape(text):
    """Escape a refusal message for an element body."""
    return text.replace("&", "&amp;").replace("<", "&lt;").replace(">", "&gt;")


def _refusal(call):
    try:
        call()
    except ValueError as error:
        return f"ValueError: {error}"
    return "accepted"


def calculate_reverse_osmosis():
    """Revision D: one synthetic stage, and the F3 and F4 refusals."""
    from dataclasses import asdict

    from digitalmodel.process_piping.reverse_osmosis import ro_stage

    base = INPUTS["ro_stage"]
    return {"reverse_osmosis": {
        "stage": asdict(ro_stage(**base)),
        "f3_huge_integer": _refusal(lambda: ro_stage(**{**base, "feed_flow_m3_h": 10**400})),
        "f4_osmotic_overflow": _refusal(lambda: ro_stage(
            **{**base, "feed_concentration_mol_m3": 1e306})),
        "f4_flux_overflow": _refusal(lambda: ro_stage(**{**base, "membrane_area_m2": 1e-320})),
    }}


def calculate_b31_wall():
    """Revision E: one pipe under four codes, and the F5 and F6 refusals."""
    from digitalmodel.process_piping import b31_wall_thickness as b31

    i = INPUTS

    def case(**extra):
        return b31.B31WallCase(**{**i["b31_wall"], **extra})

    blocks = {"b31_1": b31.PowerPiping(**i["b31_1"]), "b31_3": b31.ProcessPiping(**i["b31_3"]),
              "b31_4": b31.LiquidPipeline(**i["b31_4"]), "b31_8": b31.GasPipeline(**i["b31_8"])}
    r = b31.compare_b31_wall_thickness(case(**blocks))
    return {"b31_wall": {
        "results": [{"code": x.code, "pressure_design_thickness_m": x.pressure_design_thickness_m,
                     "minimum_thickness_m": x.minimum_thickness_m,
                     "nominal_thickness_m": x.nominal_thickness_m,
                     "mill_tolerance_applied": x.mill_tolerance_applied,
                     "stress_basis_pa": x.stress_basis_pa} for x in r.results],
        "governing_code": r.governing_code,
        "governing_nominal_thickness_m": r.governing_nominal_thickness_m,
        "thinnest_nominal_thickness_m": r.thinnest_nominal_thickness_m,
        "f5_huge_integer": _refusal(lambda: b31.compare_b31_wall_thickness(
            case(smys_pa=10**400, b31_8=blocks["b31_8"]))),
        "f6_wrong_block": _refusal(lambda: b31.compare_b31_wall_thickness(case(b31_4=(0.72, 1.0)))),
    }}


def sections(data):
    """The ten section bodies."""
    pf, npsh, tdh = data["fixed_f_pipe"], data["npsh"], data["tdh"]
    pr = data["pressure"]
    th, thick, thin = pr["thickness"], pr["hydrotest"]["thick_wall"], pr["hydrotest"]["thin_wall"]
    ro = data["reverse_osmosis"]
    st = ro["stage"]
    bw = data["b31_wall"]
    bwr = {x["code"]: x for x in bw["results"]}
    ls = data["line_sizing"]
    wl, tp, g1, g2 = ls["water_nps4"], ls["two_phase_nps4"], ls["gas_low_drop"], ls["gas_isothermal"]
    mm = 1e3
    mpa = 1e-6
    numbers = kit.number_rows([
        ("Laminar Darcy f at Re = 1000", data["laminar_friction_factor"], "-", "[H, H1]"),
        ("Minor loss K = 0.5 at 2 m/s", data["minor_loss_head_m"], "m", "[H, H2]"),
        ("Pipe velocity at 0.01 m³/s", pf["velocity_m_s"], "m/s", "[H, H3]"),
        ("Pipe friction head", pf["friction_head_m"], "m", "[H, H3]"),
        ("Pipe minor head", pf["minor_head_m"], "m", "[H, H3]"),
        ("Pipe head loss", pf["head_loss_m"], "m", "[H, H3]"),
        ("NPSH available", npsh["npsha_m"], "m", "[N, H4]"),
        ("NPSH margin over NPSHr", npsh["margin_m"], "m", "[N, H4]"),
        ("NPSHa / NPSHr", npsh["margin_ratio"], "-", "[N, H4]"),
        ("TDH pressure head", tdh["pressure_head_m"], "m", "[N, H5]"),
        ("Total dynamic head", tdh["tdh_m"], "m", "[N, H5]"),
        ("Pressure design thickness t", th["pressure_thickness_m"] * mm, "mm", "[P, H6]"),
        ("Minimum finished thickness t + c", th["minimum_finished_thickness_m"] * mm, "mm", "[P, H6]"),
        ("Minimum ordered nominal thickness", th["minimum_nominal_thickness_m"] * mm, "mm", "[P, H6]"),
        ("Hydrostatic test required pressure", thick["required_pressure_pa"] * mpa, "MPa", "[P, H7]"),
        ("Yield screen limit, 5.000 mm test wall", thick["yield_pressure_limit_pa"] * mpa, "MPa", "[P, H7]"),
        ("Test target, 5.000 mm test wall", thick["target_pressure_pa"] * mpa, "MPa", "[P, H7]"),
        ("Yield screen limit, 2.000 mm test wall", thin["yield_pressure_limit_pa"] * mpa, "MPa", "[P, H7]"),
        ("Test target, 2.000 mm test wall", thin["target_pressure_pa"] * mpa, "MPa", "[P, H7]"),
        ("General water velocity bound", ls["general_water_limit_m_s"], "m/s", "[L, H8]"),
        ("Water velocity, NPS 4 Sch 40", wl["velocity_m_s"], "m/s", "[L, H8]"),
        ("Water Reynolds number", wl["reynolds"], "-", "[L, H8]"),
        ("Water Darcy f, Swamee-Jain", wl["friction_factor"], "-", "[L, H8]"),
        ("Water pressure drop with 5 m rise", wl["pressure_drop_pa"] * 1e-3, "kPa", "[L, H8]"),
        ("Water velocity, NPS 3 Sch 40", ls["rejected_velocity_m_s"]["nps3"], "m/s", "[L, H9]"),
        ("Water velocity, NPS 3-1/2 Sch 40", ls["rejected_velocity_m_s"]["nps3_5"], "m/s", "[L, H9]"),
        ("Selected NPS", ls["selected_nps"], "in", "[L, H9]"),
        ("Two-phase velocity, NPS 4 Sch 40", tp["velocity_m_s"], "m/s", "[L, H10]"),
        ("Erosional velocity, C = 100, 100 kg/m³", tp["erosional_velocity_m_s"], "m/s", "[L, H10]"),
        ("Gas pressure drop, 0.05 m³/s", g1["pressure_drop_pa"] * 1e-3, "kPa", "[L, H11]"),
        ("Gas outlet velocity, 0.05 m³/s", g1["velocity_m_s"], "m/s", "[L, H11]"),
        ("Gas outlet pressure, 0.1 m³/s, isothermal", g2["outlet_pressure_pa_abs"] * mpa, "MPa abs", "[L, H12]"),
        ("Gas outlet velocity, 0.1 m³/s", g2["velocity_m_s"], "m/s", "[L, H12]"),
        ("RO recovery Qp/Qf", st["recovery"], "-", "[R, H13]"),
        ("RO concentrate concentration", st["concentrate_concentration_mol_m3"], "mol/m³", "[R, H13]"),
        ("RO feed osmotic pressure", st["feed_osmotic_bar"], "bar", "[R, H13]"),
        ("RO concentrate osmotic pressure", st["concentrate_osmotic_bar"], "bar", "[R, H13]"),
        ("RO permeate osmotic pressure", st["permeate_osmotic_bar"], "bar", "[R, H13]"),
        ("RO net driving pressure, mid-stage", st["net_driving_pressure_bar"], "bar", "[R, H13]"),
        ("RO exit driving pressure", st["exit_driving_pressure_bar"], "bar", "[R, H13]"),
        ("RO flux", st["flux_lmh"], "L/(m² h)", "[R, H13]"),
        ("RO specific flux", st["specific_flux_lmh_bar"], "L/(m² h bar)", "[R, H13]"),
        *[(f"{code} pressure design thickness", x["pressure_design_thickness_m"] * mm, "mm", "[B, H14]")
          for code, x in bwr.items()],
        *[(f"{code} nominal wall", x["nominal_thickness_m"] * mm, "mm", "[B, H14]")
          for code, x in bwr.items()],
    ])
    inventory = kit.inventory(PACKAGE, [
        ("_basis", "public citation register and scalar checks"),
        ("hydraulics", "Re, k/D → Darcy f; pipe L, D m, flow m³/s → head loss m; network → flows m³/s, heads m"),
        ("npsh", "pressures Pa abs, density kg/m³, heights m → NPSHa m and margin; pressures, elevations, losses → TDH m"),
        ("pressure", "P Pa, D m, S Pa, E, W, Y, c m, mill fraction → t, t + c and ordered wall m; P, S, St Pa, temperatures K, D m, test wall m, yield Pa → test target Pa"),
        ("line_sizing", "actual Q m³/s, ρ kg/m³, μ Pa·s, L m, ε m, K, Δz m, p1 Pa abs, NPS, schedule, velocity bound m/s → velocity, Re, Darcy f, Δp Pa, outlet Pa abs; smallest feasible NPS"),
        ("b31_wall_thickness", "P Pa, D m, c m, mill fraction, SMYS and SMTS Pa, per code S Pa or F, E, W, y, T → pressure design, minimum and nominal wall m per code; governing and thinnest nominal wall"),
        ("reverse_osmosis", "Qf, Qp m³/h, Cf mol/m³, salt passage, i, T °C, Pf, ΔP, Pp bar, A m² → recovery, Cp, Cc mol/m³, osmotic and driving pressures bar, flux L/(m² h), feasible flag"),
    ])
    return [
        f"<p>The hydraulics and pump-suction functions of <code>process_piping</code> reproduce independent hand values for every number in this report: the laminar Darcy factor 64/Re [H1], the minor loss K V²/(2g) [H2], a fixed-f pipe head loss of {pf['head_loss_m']:.3f} m at 0.01 m³/s [H3], an NPSHa of {npsh['npsha_m']:.3f} m against 1.1 × 3.000 m NPSHr [H4] and a total dynamic head of {tdh['tdh_m']:.3f} m [H5]. The code review found one defect, fixed here (F1, section 8): a Hazen-Williams pipe raised <code>ZeroDivisionError</code> at a flow whose velocity head underflows to zero.</p>"
        f"<p>Revision B adds <code>pressure.py</code>. For a synthetic 0.1683 m pipe at 5 MPa with S = 138 MPa, E = W = 1 and Y = 0.4, the B31.3 304.1.2(a) eq. (3a) pressure thickness is {th['pressure_thickness_m'] * mm:.3f} mm; with a 1.500 mm corrosion allowance and a 12.5 % mill tolerance the minimum ordered wall is {th['minimum_nominal_thickness_m'] * mm:.3f} mm [H6]. The 345.4.2 eq. (24) test pressure is 1.5 × 5 × 138/115 = {thick['required_pressure_pa'] * mpa:.3f} MPa; a 5.000 mm test wall holds it inside the elastic yield screen, and a 2.000 mm wall reduces the target to {thin['target_pressure_pa'] * mpa:.3f} MPa [H7]. The review of <code>pressure.py</code> found no defect. </p>"
        f"<p>Revision C adds <code>line_sizing.py</code>. A synthetic water line of 0.02 m³/s in NPS 4 Sch 40 runs at {wl['velocity_m_s']:.3f} m/s against the 3.048 m/s (10 ft/s) general-water bound, with a Swamee-Jain Darcy factor of {wl['friction_factor']:.5f} and a pressure drop of {wl['pressure_drop_pa'] * 1e-3:.3f} kPa over 100 m with a 5 m rise [H8]. NPS 3 and 3-1/2 exceed the bound, so <code>size_line</code> selects NPS 4 [H9]. The API RP 14E eq. (2.14) erosional velocity at C = 100 and 100 kg/m³ is {tp['erosional_velocity_m_s']:.3f} m/s [H10]. A 5 MPa gas line keeps the inlet-density drop at 0.05 m³/s [H11] and switches to the isothermal outlet at 0.1 m³/s, where the outlet pressure {g2['outlet_pressure_pa_abs'] * mpa:.3f} MPa abs satisfies the momentum equation [H12]. The review found one defect, fixed here (F2, section 8): <code>size_line(schedules=\"40\")</code> read the string as the schedules \"4\" and \"0\" and reported no candidate without a reason. B31 wall comparison, flange rating and bolting are not exercised here.</p>"
        f"<p>Revision D adds <code>reverse_osmosis.py</code>; the defects below were found in its version last changed on main at <code>af818ca7031b77e18afd6bfec8c23de2ac9a3131</code>. A synthetic stage with 100 m³/h feed at 600 mol/m³, 40 m³/h permeate and 0.5 % salt passage has a recovery of {st['recovery']:.3f}, a concentrate of {st['concentrate_concentration_mol_m3']:.3f} mol/m³, an ideal mid-stage net driving pressure of {st['net_driving_pressure_bar']:.3f} bar and an exit driving pressure of {st['exit_driving_pressure_bar']:.3f} bar at 60 bar feed, so it is screened feasible; the flux is {st['flux_lmh']:.3f} L/(m² h) [H13]. The review found two defects, fixed here (section 8): an integer too large for a float raised <code>OverflowError</code> (F3), and finite inputs that overflow returned inf osmotic pressures with driving pressures of exactly 0.0, or an inf flux with <code>feasible=True</code> (F4). The van 't Hoff relation is ideal; for strong brines it is not a bound in either direction, as the module docstring records.</p>",
        f"<p>Revision E adds <code>b31_wall_thickness.py</code>. One synthetic 0.27305 m pipe at 10 MPa with a 3.000 mm allowance and a 12.5 % mill tolerance needs a nominal wall of {bwr['ASME B31.1']['nominal_thickness_m'] * mm:.3f} mm under B31.1 and B31.3 (S = 130 MPa, E = W = 1, y = 0.4), {bwr['ASME B31.8']['nominal_thickness_m'] * mm:.3f} mm under B31.8 (F = 0.60, E = T = 1) and {bwr['ASME B31.4']['nominal_thickness_m'] * mm:.3f} mm under B31.4 (F = 0.72, E = 1) [H14]. B31.1 and B31.3 tie, and the comparison names the first in code order, {_escape(bw['governing_code'])}, as governing. The difference between the codes comes mainly from the stress basis and the mill tolerance: with the same inputs the four codes differ by a factor of {bw['governing_nominal_thickness_m'] / bw['thinnest_nominal_thickness_m']:.3f} in nominal wall. The code review found two defects, fixed here (F5, F6, section 8).</p>"
        f"<p>Reviewed source revision: <code>{SPEC.reviewed_revision}</code>. The package covers process piping screening: B31 wall thickness, flange class, bolt-up, line sizing, Darcy-Weisbach and Hazen-Williams hydraulics with a Hardy Cross network solver, pump suction and head, and reverse-osmosis pressure. Report scope is the hydraulics and pump-suction core, pressure design, line sizing, the reverse-osmosis stage screen and the B31 wall comparison below; flange rating, bolting and the network solver are listed as follow-up work on the issue.</p>{inventory}",
        "<p>All inputs are synthetic and chosen so every result is a short closed form.</p>"
        + kit.table(["Input", "Value and units", "Basis"], [
            ("Laminar friction", "Re = 1000, k/D = 0", "Synthetic"),
            ("Minor loss", "V = 2.0 m/s, K = 0.5", "Synthetic"),
            ("Pipe", "L = 100 m, D = 0.1 m, fixed f = 0.02, K = 2.0, Q = 0.01 m³/s", "Synthetic"),
            ("Pump suction", "101 325 Pa abs surface, 2339 Pa abs vapour, 998 kg/m³, surface 2.0 m above datum, loss 0.5 m, NPSHr 3.0 m, required ratio 1.1", "Synthetic"),
            ("Pump head", "0 Pa to 500 000 Pa gauge, 1000 kg/m³, 0 m to 20 m, losses 1.0 m and 3.0 m", "Synthetic"),
            ("F1 probe", "Hazen-Williams C = 130, L = 100 m, D = 0.1 m, Q = 10⁻¹⁷⁰ m³/s", "Synthetic"),
            ("Pressure design", "P = 5 MPa gauge, D = 0.1683 m, S = 138 MPa, E = 1, W = 1, Y = 0.4, c = 1.500 mm, mechanical allowance 0.000 mm, mill tolerance 12.5 %", "Synthetic; not values read from B31.3 tables"),
            ("Special-consideration probe", "P = 55.2 MPa, other inputs as above (P/(SE) = 0.4)", "Synthetic"),
            ("Hydrostatic test", "P = 5 MPa, S = 115 MPa at 450 K, St = 138 MPa at 293.15 K, D = 0.1683 m, test walls 5.000 mm and 2.000 mm, test yield 241 MPa, no other longitudinal stress, component test limit 10 MPa", "Synthetic"),
            ("Water line", "Q = 0.02 m³/s, ρ = 998 kg/m³, μ = 1.0 × 10⁻³ Pa·s, L = 100 m, ε = 0.045 mm, K = 2.0, Δz = +5 m, Sch 40, candidates NPS 3, 3-1/2, 4 and 6", "Synthetic; general-water bound from the module's ASHRAE locator"),
            ("Two-phase line", "Q = 0.05 m³/s, ρ_m = 100 kg/m³, C = 100, NPS 4 Sch 40, velocity bound 20 m/s", "Synthetic; C is a caller choice"),
            ("Reverse-osmosis stage", "Qf = 100 m³/h, Qp = 40 m³/h, Cf = 600 mol/m³, salt passage 0.005, i = 2, T = 25 °C, Pf = 60 bar g, feed-channel drop 1.0 bar, Pp = 0.5 bar g, A = 2000 m²", "Synthetic; i = 2 is ideal full dissociation of a 1:1 salt"),
            ("B31 wall comparison", "P = 10 MPa gauge, D = 0.27305 m, c = 3.000 mm, mill tolerance 12.5 %, SMYS 358 MPa, SMTS 455 MPa; B31.1 and B31.3 S = 130 MPa, E = W = 1, y = 0.4; B31.4 F = 0.72, E = 1; B31.8 F = 0.60, E = T = 1", "Synthetic; not values read from code, material or location-class tables"),
            ("Gas line", "Q = 0.05 and 0.1 m³/s actual at inlet, p1 = 5 MPa abs, ρ1 = 50 kg/m³, μ = 1.2 × 10⁻⁵ Pa·s, L = 1000 m, ε = 0.045 mm, K = 0, horizontal, NPS 4 Sch 40, velocity bound 60 m/s", "Synthetic"),
        ], "Table 3.1. Synthetic inputs."),
        "<p>[H] Darcy-Weisbach h_f = f (L/D) V²/(2g); laminar f = 64/Re below Re = 2300, else Colebrook-White or Swamee-Jain; minor loss h_m = K V²/(2g); g = 9.80665 m/s². [N] NPSHa = (p_surface − p_vapour)/(ρ g) + z_surface − h_loss, accepted when NPSHa ≥ ratio × NPSHr. TDH = (p_dest − p_src)/(ρ g) + (z_dest − z_src) + (v_dest² − v_src²)/(2g) + h_suction + h_discharge. [P] Wall: t = P D/[2(S E W + P Y)], t_m = t + c, ordered wall t_m/(1 − mill fraction); P/(S E) &gt; 0.385 is refused for 304.1.2(b) special consideration, and an ordered wall ≥ D/6 is refused as a project rule. Test: P_T = 1.5 P × max(1, S_T/S) when the design temperature exceeds the test temperature, else 1.5 P; the elastic screen limits the inner-surface Lamé hoop stress P (r_o² + r_i²)/(r_o² − r_i²) and the closed-end longitudinal stress P r_i²/(r_o² − r_i²) plus any other longitudinal stress to the test yield, and the target is the lower of P_T and that limit. [L] V = 4Q/(π D²) with D the B36.10M catalog bore; Re = ρ V D/μ; Swamee-Jain f = 0.25/[log10(ε/(3.7 D) + 5.74/Re^0.9)]² for Re ≥ 2300; Δp = (f L/D + K) ρ V²/2 + ρ g Δz for liquid; general-water bound 10 ft/s × 0.3048; two-phase V_e = 0.3048 C/√(ρ_m/16.01846337396); gas uses the inlet-density Δp when Δp/p1 ≤ 0.10, else the root of p1² − p2² = G² (p1/ρ1)(R + 2 ln(p1/p2)), R = f L/D + K, G = ρ1 V1, and reports the outlet velocity V1 p1/p2. [R] r = Qp/Qf; Cp = SP Cf; Cc = Cp + Cf (1 − SP) Qf/(Qf − Qp); π = i C R T with R = 8.314462618 J/(mol K) and T in K; NDP = Pf − ΔP/2 − Pp − (π of the mean feed-side minus permeate concentration); exit = Pf − ΔP − Pp − π(Cc − Cp); flux = 1000 Qp/A; feasible when the exit value is positive. [B] B31.1: t_m = P D/[2(S E W + P y)] + A, ordered wall t_m/(1 − mill); B31.3 through <code>pressure_thickness</code> with the same form; B31.4: t = P D/(2 S), S = F E SMYS, nominal t + A without mill deduction; B31.8: t = P D/(2 SMYS F E T), nominal t + A without mill deduction. S is refused above SMTS/3.5 (B31.1) or SMTS/3 (B31.3), F above 0.72 (B31.4) or 0.80 (B31.8); an ordered wall ≥ D/6 is refused; the governing code has the largest nominal wall, the first in the order B31.1, B31.3, B31.4, B31.8 on a tie.</p>",
        "<p>[H1] f = 64/1000 = 0.064.</p>"
        "<p>[H2] h_m = 0.5 × 2.0²/(2 × 9.80665) = 0.102 m.</p>"
        "<p>[H3] A = π × 0.1²/4 = 7.854 × 10⁻³ m²; V = 0.01/A = 1.273 m/s; V²/(2g) = 0.08265 m; h_f = 0.02 × 1000 × 0.08265 = 1.653 m; h_m = 2.0 × 0.08265 = 0.165 m; total 1.818 m. The Hardy Cross slope with f fixed is 2 h/Q = 363.7 s/m².</p>"
        "<p>[H4] ρ g = 998 × 9.80665 = 9787.0 Pa/m; NPSHa = (101 325 − 2339)/9787.0 + 2.0 − 0.5 = 11.614 m. Required 1.1 × 3.0 = 3.3 m, so the suction is accepted; margin 8.614 m.</p>"
        "<p>[H5] Pressure head 500 000/9806.65 = 50.986 m; static 20.000 m; losses 4.000 m; TDH = 74.986 m.</p>"
        "<p>[H6] t = 5 × 0.1683/[2(138 + 5 × 0.4)] m = 0.8415/280 m = 3.005 mm; t_m = 3.005 + 1.500 = 4.505 mm; ordered wall 4.505/0.875 = 5.149 mm, below D/6 = 28.050 mm. At P = 55.2 MPa, P/(SE) = 0.4 &gt; 0.385 and the call is refused.</p>"
        "<p>[H7] Required P_T = 1.5 × 5 × 138/115 = 9.000 MPa. Test wall 5.000 mm: r_o = 84.150 mm, r_i = 79.150 mm, hoop limit 241 × (r_o² − r_i²)/(r_o² + r_i²) = 14.744 MPa, longitudinal limit 241 × (r_o² − r_i²)/r_i² = 31.410 MPa, so the target stays 9.000 MPa. Test wall 2.000 mm: r_i = 82.150 mm, hoop limit 5.796 MPa, so the target is reduced to 5.796 MPa. Both are within the 10 MPa component limit.</p>"
        f"<p>[H8] D = (4.500 − 2 × 0.237) in × 0.0254 = 0.1022604 m; V = 0.02/(π D²/4) = {wl['velocity_m_s']:.3f} m/s ≤ 3.048 m/s; Re = 998 × V × D/0.001 = {wl['reynolds']:.0f}; ε/D = 4.40 × 10⁻⁴; f = {wl['friction_factor']:.5f}; Δp = (f × 100/D + 2.0) × 998 V²/2 + 998 × 9.80665 × 5 = {wl['pressure_drop_pa'] * 1e-3:.3f} kPa.</p>"
        f"<p>[H9] NPS 3 Sch 40 bore (3.500 − 0.432) in = 0.0779272 m gives {ls['rejected_velocity_m_s']['nps3']:.3f} m/s; NPS 3-1/2 bore (4.000 − 0.452) in = 0.0901192 m gives {ls['rejected_velocity_m_s']['nps3_5']:.3f} m/s; both exceed 3.048 m/s, so NPS 4 is the smallest feasible size.</p>"
        f"<p>[H10] V = 0.05/(π D²/4) = {tp['velocity_m_s']:.3f} m/s; ρ_m = 100/16.01846337396 = 6.2428 lb/ft³; V_e = 100/√6.2428 = 40.023 ft/s = {tp['erosional_velocity_m_s']:.3f} m/s; V is below both V_e and the 20 m/s bound.</p>"
        f"<p>[H11] V1 = 0.05/(π D²/4) = 6.088 m/s; Re = 50 × V1 × D/1.2 × 10⁻⁵ = {g1['reynolds']:.0f}; f = {g1['friction_factor']:.5f}; Δp = f × 1000/D × 50 V1²/2 = {g1['pressure_drop_pa'] * 1e-3:.3f} kPa, Δp/p1 = {g1['pressure_drop_pa'] / 5e6:.4f} ≤ 0.10; outlet velocity V1 × 5/(5 − Δp/10⁶) = {g1['velocity_m_s']:.3f} m/s.</p>"
        f"<p>[H12] V1 = 12.176 m/s; the inlet-density Δp would be {g2['friction_factor'] * 1000 / 0.1022604 * 50 * (0.1 / (math.pi * 0.1022604 ** 2 / 4)) ** 2 / 2 / 5e6:.4f} p1 &gt; 0.10, so the isothermal root is used. With R = f L/D = {g2['friction_factor'] * 1000 / 0.1022604:.3f}, p2 = {g2['outlet_pressure_pa_abs'] * mpa:.3f} MPa abs makes both sides of the momentum equation equal at relative tolerance 1e-9; outlet velocity V1 p1/p2 = {g2['velocity_m_s']:.3f} m/s.</p>"
        f"<p>[H13] r = 40/100 = 0.4; Qc = 60 m³/h; Cp = 0.005 × 600 = 3 mol/m³; Cc − Cp = 600 × 0.995 × 100/60 = 995 mol/m³, Cc = {st['concentrate_concentration_mol_m3']:.3f} mol/m³. R T = 8.314462618 × 298.15 = 2478.957 J/mol, so π = 2 × C × 2478.957/10⁵ bar per mol/m³ = 0.04957914 C bar: π_f = {st['feed_osmotic_bar']:.3f} bar, π_c = {st['concentrate_osmotic_bar']:.3f} bar, π_p = {st['permeate_osmotic_bar']:.3f} bar. Mean feed-side difference (597 + 995)/2 = 796 mol/m³ gives 39.465 bar; NDP = 60 − 0.5 − 0.5 − 39.465 = {st['net_driving_pressure_bar']:.3f} bar. Exit: 60 − 1.0 − 0.5 − 0.04957914 × 995 = {st['exit_driving_pressure_bar']:.3f} bar &gt; 0, feasible. Flux 40 × 1000/2000 = {st['flux_lmh']:.3f} L/(m² h); specific flux {st['specific_flux_lmh_bar']:.4f} L/(m² h bar).</p>"
        f"<p>[H14] P D = 10 × 0.27305 = 2.7305 MN/m. B31.1 and B31.3: t = 2.7305/[2(130 + 10 × 0.4)] m = 2.7305/268 m = {bwr['ASME B31.1']['pressure_design_thickness_m'] * mm:.3f} mm; t + 3.000 = {bwr['ASME B31.1']['minimum_thickness_m'] * mm:.3f} mm; ordered wall /0.875 = {bwr['ASME B31.1']['nominal_thickness_m'] * mm:.3f} mm; P/(S E) = 10/130 = 0.077 ≤ 0.385; S = 130 MPa = SMTS/3.5 is at the B31.1 limit and accepted. B31.4: S = 0.72 × 358 = 257.76 MPa; t = 2.7305/515.52 m = {bwr['ASME B31.4']['pressure_design_thickness_m'] * mm:.3f} mm; nominal {bwr['ASME B31.4']['nominal_thickness_m'] * mm:.3f} mm. B31.8: S = 358 × 0.60 = 214.8 MPa; t = 2.7305/429.6 m = {bwr['ASME B31.8']['pressure_design_thickness_m'] * mm:.3f} mm; nominal {bwr['ASME B31.8']['nominal_thickness_m'] * mm:.3f} mm. Every ordered wall is below D/6 = 45.508 mm.</p>",
        "<p>The report test [Q] compares the delivered results and a fresh run of the public functions with H1 to H12 at relative tolerance 1e-9, and checks the F1 probe, the 304.1.2(b) refusal and the F2 refusal. A negative control regenerates a consistent report with a wrong TDH and requires the hand checks to fail. Two clean builds must give identical bytes, equal to the committed files, and every manifest digest is read back. The F1 regression is in <code>tests/process_piping/test_hazen_williams_tiny_flow_7112.py</code>; the F2 regression is in <code>tests/process_piping/test_line_sizing_string_schedules_7112.py</code>; the F3 and F4 regressions are in <code>tests/process_piping/test_reverse_osmosis_overflow_7112.py</code>. H13 and the F3 and F4 refusals are checked by the same report test. The F5 and F6 regressions are in <code>tests/process_piping/test_b31_wall_inputs_7112.py</code>; H14 and the F5 and F6 refusals are checked by the report test.</p>",
        "<p>Every cell is formatted from the canonical results; values carry 13 significant digits in <a href=\"results.json\">results.json</a>.</p>"
        + kit.table(["Quantity", "Value", "Unit", "Source"], numbers, "Table 7.1. Numbers in this report with their sources (section 10)."),
        "<p>F1 (fixed). <code>pipe_head_loss</code> on a Hazen-Williams pipe divides the friction head by L/D × V²/(2g) to report an equivalent Darcy factor. At Q = 10⁻¹⁷⁰ m³/s the velocity head underflows to zero and the call raised <code>ZeroDivisionError</code>. The factor is now NaN in that case, as the docstring already states for zero flow; the head loss and slope are unchanged.</p>"
        "<p>F2 (fixed). <code>size_line</code> accepted <code>schedules=\"40\"</code> because a string is a sequence of one-character strings. The schedules \"4\" and \"0\" are not in the catalog, every NPS was skipped and the call raised \"no candidate meets supplied criteria; \" with no reason, which reads as a velocity or pressure-budget failure. A bare string is now refused with a message that names the tuple form; tuples are unchanged.</p>"
        f"<p>F3 (fixed). Every input of <code>ro_stage</code> and <code>osmotic_pressure_pa</code> raised <code>OverflowError: int too large to convert to float</code> for an integer of 10⁴⁰⁰, so a caller that catches <code>ValueError</code> missed it. Now: <code>{_escape(ro['f3_huge_integer'])}</code>.</p>"
        f"<p>F4 (fixed). Finite inputs that overflow were returned as results: a feed concentration of 10³⁰⁶ mol/m³ gave infinite feed and concentrate osmotic pressures, and the roundoff rule then reported the net and exit driving pressures as exactly 0.0 instead of refusing; a 10⁻³²⁰ m² membrane gave an infinite flux and specific flux with <code>feasible=True</code>. Now: <code>{_escape(ro['f4_osmotic_overflow'])}</code>; <code>{_escape(ro['f4_flux_overflow'])}</code>.</p>"
        f"<p>F5 (fixed). The shared scalar checks <code>positive</code> and <code>nonnegative</code> in <code>_basis</code> called <code>math.isfinite</code> on the raw input, which raised <code>OverflowError: int too large to convert to float</code> for an integer of 10⁴⁰⁰. Every module of the package that uses them, <code>b31_wall_thickness</code> among them, therefore raised an exception a caller catching <code>ValueError</code> missed. Now: <code>{_escape(bw['f5_huge_integer'])}</code>.</p>"
        f"<p>F6 (fixed). <code>compare_b31_wall_thickness</code> read the fields of each supplied code block without checking its type, so a tuple for <code>b31_4</code> or a string for <code>b31_1</code> raised <code>AttributeError</code>. Now: <code>{_escape(bw['f6_wrong_block'])}</code>.</p>"
        "<p>NOT_EVALUATED: the B31.1, B31.4 and B31.8 equation forms, design-factor limits and the SMTS/3.5 and SMTS/3 stress bases against publisher copies of a named edition (the module records 'edition not checked'); the omission of the mill tolerance for B31.4 and B31.8 against those codes; the Colebrook-White and Swamee-Jain factors against a published Moody chart point (covered by the module tests, not repeated here); NPSHr and the required ratio against a pump maker's data or a Hydraulic Institute edition; the B31.3 clause numbers, the 0.385 boundary and the removal of the S_T/S cap of 6.5 in the 2024 edition against the publisher copy (the module records the cap removal as an assumption); allowable stresses, quality factors and Y for a real material; the ASHRAE 2017 Table 22 bounds and the API RP 14E eq. (2.14) constant against the publisher copies (the module records their locators); constant-viscosity, constant-Z gas flow against a compressible-flow reference; noise, solids and two-phase pressure drop, which the module does not model; the network solver against a published loop example; physical validation against measured head loss; the ideal van 't Hoff osmotic pressure against measured seawater or brine values, concentration polarisation, the temperature correction of permeability, scaling limits and multi-stage arrays (the module does not model these).</p>",
        "<p>The other modules (flange rating, bolting) and the network solver against a published loop example should be reported in follow-up revisions, each with a worked example against its cited clause.</p>",
        f"<ul><li>[H] {kit.source_link(PACKAGE + '/hydraulics.py')}: Darcy-Weisbach, Colebrook-White, Swamee-Jain, Hazen-Williams and Hardy Cross.</li>"
        f"<li>[N] {kit.source_link(PACKAGE + '/npsh.py')}: pump suction energy balance and total dynamic head.</li>"
        f"<li>[P] {kit.source_link(PACKAGE + '/pressure.py')}: ASME B31.3-2024 304.1.1, 304.1.2(a) eq. (3a), 304.1.2(b), 345.4.2 eq. (24) and 345.2.1(a), as the module cites them; public corroboration LANL VAR-2010-001 section 3.3 (B31.3-2008).</li>"
        f"<li>[L] {kit.source_link(PACKAGE + '/line_sizing.py')}: continuity, Darcy-Weisbach, Swamee and Jain (1976) ASCE 102(5) 657-664, ASHRAE Fundamentals 2017 Ch. 22 Table 22 (water bounds), API RP 14E 1991 2.5(a) eq. (2.14), isothermal momentum per fluids 1.3.1, as the module cites them; B36.10M catalog dimensions from <code>materials.line_pipe</code>.</li>"
        f"<li>[R] {kit.source_link(PACKAGE + '/reverse_osmosis.py')}: recovery, salt balance, ideal van 't Hoff osmotic pressure and the mid-stage and exit driving pressures, as the module docstring states.</li>"
        f"<li>[B] {kit.source_link(PACKAGE + '/b31_wall_thickness.py')}: the B31.1, B31.3, B31.4 and B31.8 straight-pipe internal-pressure forms as the module docstring states them; B31.1, B31.4 and B31.8 editions not checked.</li>"
        f"<li>[C] {kit.source_link(PACKAGE + '/_basis.py')}: public citation register and scalar checks.</li>"
        f"<li>[Q] {kit.source_link(SPEC.report_test)}: hand checks, negative control, links and byte rebuild.</li>"
        "<li>[H1] to [H14]: hand calculations in section 5.</li></ul>",
    ]


def build(scratch, output_dir):
    """Write the five deliverables."""
    data = calculate(scratch)
    kit.build(SPEC, data, sections(data), output_dir)


if __name__ == "__main__":
    kit.main(build, __doc__)
