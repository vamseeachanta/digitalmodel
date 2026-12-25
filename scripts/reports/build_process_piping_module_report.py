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
MODULES = ("__init__", "_basis", "hydraulics", "npsh", "pressure")
SPEC = kit.ReportSpec(
    slug="process_piping",
    title="Process piping module analysis",
    subtitle="Pipe head loss, friction factor, minor loss, NPSH available and margin, "
             "pump total dynamic head, pressure wall thickness and hydrostatic test pressure",
    package=PACKAGE,
    reviewed_revision="f934289d65579b26bda9bb3db1333106d1558580",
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
              "checked against hand calculations (H6, H7). The review found no defect."}],
    readme_intro=("inventories the hydraulics and pump-suction API of\n"
                  "`src/digitalmodel/process_piping`, works one synthetic example against\n"
                  "independent hand calculations and records fix F1. Revision B adds the\n"
                  "pressure wall thickness and hydrostatic test target. All inputs are\n"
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


def sections(data):
    """The ten section bodies."""
    pf, npsh, tdh = data["fixed_f_pipe"], data["npsh"], data["tdh"]
    pr = data["pressure"]
    th, thick, thin = pr["thickness"], pr["hydrotest"]["thick_wall"], pr["hydrotest"]["thin_wall"]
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
    ])
    inventory = kit.inventory(PACKAGE, [
        ("_basis", "public citation register and scalar checks"),
        ("hydraulics", "Re, k/D → Darcy f; pipe L, D m, flow m³/s → head loss m; network → flows m³/s, heads m"),
        ("npsh", "pressures Pa abs, density kg/m³, heights m → NPSHa m and margin; pressures, elevations, losses → TDH m"),
        ("pressure", "P Pa, D m, S Pa, E, W, Y, c m, mill fraction → t, t + c and ordered wall m; P, S, St Pa, temperatures K, D m, test wall m, yield Pa → test target Pa"),
    ])
    return [
        f"<p>The hydraulics and pump-suction functions of <code>process_piping</code> reproduce independent hand values for every number in this report: the laminar Darcy factor 64/Re [H1], the minor loss K V²/(2g) [H2], a fixed-f pipe head loss of {pf['head_loss_m']:.3f} m at 0.01 m³/s [H3], an NPSHa of {npsh['npsha_m']:.3f} m against 1.1 × 3.000 m NPSHr [H4] and a total dynamic head of {tdh['tdh_m']:.3f} m [H5]. The code review found one defect, fixed here (F1, section 8): a Hazen-Williams pipe raised <code>ZeroDivisionError</code> at a flow whose velocity head underflows to zero.</p>"
        f"<p>Revision B adds <code>pressure.py</code>. For a synthetic 0.1683 m pipe at 5 MPa with S = 138 MPa, E = W = 1 and Y = 0.4, the B31.3 304.1.2(a) eq. (3a) pressure thickness is {th['pressure_thickness_m'] * mm:.3f} mm; with a 1.500 mm corrosion allowance and a 12.5 % mill tolerance the minimum ordered wall is {th['minimum_nominal_thickness_m'] * mm:.3f} mm [H6]. The 345.4.2 eq. (24) test pressure is 1.5 × 5 × 138/115 = {thick['required_pressure_pa'] * mpa:.3f} MPa; a 5.000 mm test wall holds it inside the elastic yield screen, and a 2.000 mm wall reduces the target to {thin['target_pressure_pa'] * mpa:.3f} MPa [H7]. The review of <code>pressure.py</code> found no defect. B31 wall comparison, flange rating, bolting, line sizing and reverse osmosis are not exercised here.</p>",
        f"<p>Reviewed source revision: <code>{SPEC.reviewed_revision}</code>. The package covers process piping screening: B31 wall thickness, flange class, bolt-up, line sizing, Darcy-Weisbach and Hazen-Williams hydraulics with a Hardy Cross network solver, pump suction and head, and reverse-osmosis pressure. Report scope is the hydraulics and pump-suction core below; the other modules are listed as follow-up work on the issue.</p>{inventory}",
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
        ], "Table 3.1. Synthetic inputs."),
        "<p>[H] Darcy-Weisbach h_f = f (L/D) V²/(2g); laminar f = 64/Re below Re = 2300, else Colebrook-White or Swamee-Jain; minor loss h_m = K V²/(2g); g = 9.80665 m/s². [N] NPSHa = (p_surface − p_vapour)/(ρ g) + z_surface − h_loss, accepted when NPSHa ≥ ratio × NPSHr. TDH = (p_dest − p_src)/(ρ g) + (z_dest − z_src) + (v_dest² − v_src²)/(2g) + h_suction + h_discharge. [P] Wall: t = P D/[2(S E W + P Y)], t_m = t + c, ordered wall t_m/(1 − mill fraction); P/(S E) &gt; 0.385 is refused for 304.1.2(b) special consideration, and an ordered wall ≥ D/6 is refused as a project rule. Test: P_T = 1.5 P × max(1, S_T/S) when the design temperature exceeds the test temperature, else 1.5 P; the elastic screen limits the inner-surface Lamé hoop stress P (r_o² + r_i²)/(r_o² − r_i²) and the closed-end longitudinal stress P r_i²/(r_o² − r_i²) plus any other longitudinal stress to the test yield, and the target is the lower of P_T and that limit.</p>",
        "<p>[H1] f = 64/1000 = 0.064.</p>"
        "<p>[H2] h_m = 0.5 × 2.0²/(2 × 9.80665) = 0.102 m.</p>"
        "<p>[H3] A = π × 0.1²/4 = 7.854 × 10⁻³ m²; V = 0.01/A = 1.273 m/s; V²/(2g) = 0.08265 m; h_f = 0.02 × 1000 × 0.08265 = 1.653 m; h_m = 2.0 × 0.08265 = 0.165 m; total 1.818 m. The Hardy Cross slope with f fixed is 2 h/Q = 363.7 s/m².</p>"
        "<p>[H4] ρ g = 998 × 9.80665 = 9787.0 Pa/m; NPSHa = (101 325 − 2339)/9787.0 + 2.0 − 0.5 = 11.614 m. Required 1.1 × 3.0 = 3.3 m, so the suction is accepted; margin 8.614 m.</p>"
        "<p>[H5] Pressure head 500 000/9806.65 = 50.986 m; static 20.000 m; losses 4.000 m; TDH = 74.986 m.</p>"
        "<p>[H6] t = 5 × 0.1683/[2(138 + 5 × 0.4)] m = 0.8415/280 m = 3.005 mm; t_m = 3.005 + 1.500 = 4.505 mm; ordered wall 4.505/0.875 = 5.149 mm, below D/6 = 28.050 mm. At P = 55.2 MPa, P/(SE) = 0.4 &gt; 0.385 and the call is refused.</p>"
        "<p>[H7] Required P_T = 1.5 × 5 × 138/115 = 9.000 MPa. Test wall 5.000 mm: r_o = 84.150 mm, r_i = 79.150 mm, hoop limit 241 × (r_o² − r_i²)/(r_o² + r_i²) = 14.744 MPa, longitudinal limit 241 × (r_o² − r_i²)/r_i² = 31.410 MPa, so the target stays 9.000 MPa. Test wall 2.000 mm: r_i = 82.150 mm, hoop limit 5.796 MPa, so the target is reduced to 5.796 MPa. Both are within the 10 MPa component limit.</p>",
        "<p>The report test [Q] compares the delivered results and a fresh run of the public functions with H1 to H7 at relative tolerance 1e-9, and checks the F1 probe and the 304.1.2(b) refusal. A negative control regenerates a consistent report with a wrong TDH and requires the hand checks to fail. Two clean builds must give identical bytes, equal to the committed files, and every manifest digest is read back. The F1 regression is in <code>tests/process_piping/test_hazen_williams_tiny_flow_7112.py</code>.</p>",
        "<p>Every cell is formatted from the canonical results; values carry 13 significant digits in <a href=\"results.json\">results.json</a>.</p>"
        + kit.table(["Quantity", "Value", "Unit", "Source"], numbers, "Table 7.1. Numbers in this report with their sources (section 10)."),
        "<p>F1 (fixed). <code>pipe_head_loss</code> on a Hazen-Williams pipe divides the friction head by L/D × V²/(2g) to report an equivalent Darcy factor. At Q = 10⁻¹⁷⁰ m³/s the velocity head underflows to zero and the call raised <code>ZeroDivisionError</code>. The factor is now NaN in that case, as the docstring already states for zero flow; the head loss and slope are unchanged.</p>"
        "<p>NOT_EVALUATED: the Colebrook-White and Swamee-Jain factors against a published Moody chart point (covered by the module tests, not repeated here); NPSHr and the required ratio against a pump maker's data or a Hydraulic Institute edition; the B31.3 clause numbers, the 0.385 boundary and the removal of the S_T/S cap of 6.5 in the 2024 edition against the publisher copy (the module records the cap removal as an assumption); allowable stresses, quality factors and Y for a real material; the network solver against a published loop example; physical validation against measured head loss.</p>",
        "<p>The other modules (B31 wall comparison, flange rating, bolting, line sizing, reverse osmosis) should be reported in follow-up issues, each with a worked example against its cited clause.</p>",
        f"<ul><li>[H] {kit.source_link(PACKAGE + '/hydraulics.py')}: Darcy-Weisbach, Colebrook-White, Swamee-Jain, Hazen-Williams and Hardy Cross.</li>"
        f"<li>[N] {kit.source_link(PACKAGE + '/npsh.py')}: pump suction energy balance and total dynamic head.</li>"
        f"<li>[P] {kit.source_link(PACKAGE + '/pressure.py')}: ASME B31.3-2024 304.1.1, 304.1.2(a) eq. (3a), 304.1.2(b), 345.4.2 eq. (24) and 345.2.1(a), as the module cites them; public corroboration LANL VAR-2010-001 section 3.3 (B31.3-2008).</li>"
        f"<li>[C] {kit.source_link(PACKAGE + '/_basis.py')}: public citation register and scalar checks.</li>"
        f"<li>[Q] {kit.source_link(SPEC.report_test)}: hand checks, negative control, links and byte rebuild.</li>"
        "<li>[H1] to [H7]: hand calculations in section 5.</li></ul>",
    ]


def build(scratch, output_dir):
    """Write the five deliverables."""
    data = calculate(scratch)
    kit.build(SPEC, data, sections(data), output_dir)


if __name__ == "__main__":
    kit.main(build, __doc__)
