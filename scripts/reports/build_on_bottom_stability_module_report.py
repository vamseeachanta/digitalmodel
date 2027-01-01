# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the subsea/on_bottom_stability module report (#7858) from committed code.

Both --scratch (outside the checkout) and --output-dir must be explicit.
Only public package functions run. Every factor and coefficient is a synthetic
caller input: no DNV-RP-F109 table value is used or reproduced.
The core covered is ``dnv_rp_f109``; the other modules are inventoried only.
"""
import html
import math
from pathlib import Path
import sys

sys.path.insert(0, str(Path(__file__).resolve().parent))
import module_report_kit as kit  # noqa: E402

PACKAGE = "src/digitalmodel/subsea/on_bottom_stability"
SPEC = kit.ReportSpec(
    slug="on_bottom_stability",
    title="On-bottom stability module analysis: absolute static check",
    subtitle=("Submerged weight, diameter-mean current, peak loads and the no-slip lateral and "
              "uplift checks with caller-supplied factors; draft for technical review"),
    package=PACKAGE,
    reviewed_revision="3bf22882c8eca0153300680b09f1d3da557e6412",
    builder="scripts/reports/build_on_bottom_stability_module_report.py",
    report_test="tests/reporting/test_on_bottom_stability_module_report.py",
    sources=[f"{PACKAGE}/{name}.py" for name in ("__init__", "dnv_rp_f109", "simplified")]
            + ["tests/subsea/on_bottom_stability/test_dnv_rp_f109.py",
               "tests/subsea/on_bottom_stability/test_f109_text_inputs_7858.py"],
    changes=[{"revision": "A", "date": "2026-12-25", "change":
              "Initial module report for #7858: public API inventory, a synthetic concrete-coated "
              "pipe checked by hand through submerged weight, diameter-mean current, peak loads, "
              "the no-slip check and the required weight, a concrete thickness sweep, fix F1 "
              "(text and None raise ValueError, not TypeError) and open findings "
              "F2 to F5."},
             {"revision": "B", "date": "2026-12-26", "change":
              "The manifest binds the correction to the reviewed main baseline. Reject NumPy arrays "
              "as scalar demands (F1). Correct the sweep description "
              "because the velocities and their ratio stay fixed (F2)."},
             {"revision": "C", "date": "2026-12-27", "change":
              "Require positive submerged weight before either utilisation check."},
             {"revision": "D", "date": "2026-12-27", "change":
              "Current, weight and stability checks use validated real scalars converted "
              "to Python floats before arithmetic. The worked example is unchanged."}],
    readme_intro=("reviews the absolute static check of\n"
                  "`src/digitalmodel/subsea/on_bottom_stability` (`dnv_rp_f109`), works one\n"
                  "synthetic concrete-coated pipe by hand, sweeps the concrete thickness and\n"
                  "records fix F1 and open findings F2 to F5. `simplified` is inventoried; the\n"
                  "`e305_*` modules are listed for follow-up. Every factor and coefficient is a\n"
                  "synthetic input; no DNV-RP-F109 table value is used."),
)
# [H] synthetic inputs chosen for clean hand arithmetic. The factor, friction and
# force coefficients are NOT values from DNV-RP-F109 tables; they are placeholders.
INPUTS = {
    "D_steel_m": 0.300, "t_wall_m": 0.015, "rho_steel": 7800.0,
    "rho_coat": 2400.0, "t_coat_m": 0.050, "rho_contents": 0.0, "rho_w": 1025.0,
    "V_ref_m_s": 0.6, "reference_height_m": 3.0, "roughness_m": 1.0e-4,
    "heading_rad": math.pi / 2,
    "U_extreme_m_s": 1.0, "T_extreme_s": 10.0, "V_extreme_m_s": 0.5,
    "C_H": 1.5, "C_Z": 1.0, "reduction_horizontal": 1.0, "reduction_vertical": 0.9,
    "mu_soil": 0.6, "gamma_SC": 1.1,
    "sweep_t_coat_m": [0.050, 0.075, 0.100, 0.125, 0.150],
}


def _case(api, t_coat):
    i = INPUTS
    coated = i["D_steel_m"] + 2 * t_coat
    ws = api.submerged_weight_per_meter(i["D_steel_m"], i["t_wall_m"], i["rho_steel"],
                                        i["rho_coat"], t_coat, i["rho_contents"], i["rho_w"])
    peaks = api.absolute_peak_loads(i["rho_w"], coated, i["U_extreme_m_s"], i["T_extreme_s"],
                                    i["V_extreme_m_s"], i["C_H"], i["C_Z"],
                                    i["reduction_horizontal"], i["reduction_vertical"])
    check = api.absolute_stability_check(ws, peaks.horizontal_N_m, peaks.lift_N_m,
                                         i["mu_soil"], i["gamma_SC"])
    margin = api.absolute_stability_margin(ws, peaks.horizontal_N_m, peaks.lift_N_m,
                                           i["mu_soil"], i["gamma_SC"])
    d = check.details
    return {"t_coat_m": t_coat, "coated_diameter_m": coated, "W_s_N_m": ws,
            "peaks": peaks._asdict(),
            "check": {"utilisation": check.utilisation, "is_stable": check.is_stable,
                      "demand_N_m": d["demand"], "capacity_N_m": d["capacity"],
                      "lateral_utilisation": d["lateral_utilisation"],
                      "vertical_utilisation": d["vertical_utilisation"],
                      "governing_check": d["governing_check"]},
            "margin": margin._asdict()}


def calculate(scratch):
    """Call the public API on the synthetic inputs."""
    kit.check_scratch(scratch)
    from digitalmodel.subsea.on_bottom_stability import dnv_rp_f109 as api

    i = INPUTS
    data = {
        "inputs": i,
        "V_D_m_s": api.diameter_mean_current(i["V_ref_m_s"], i["D_steel_m"] + 2 * i["t_coat_m"],
                                             i["reference_height_m"], i["roughness_m"],
                                             i["heading_rad"]),
        "worked": _case(api, i["t_coat_m"]),
        "sweep": [_case(api, t) for t in i["sweep_t_coat_m"]],
    }
    refused = []
    for value in ("1000", None):
        try:
            api.absolute_stability_check(value, 100.0, 50.0, 0.6, 1.1)
        except ValueError:
            refused.append(repr(value))
    data["f1_refused_weights"] = refused
    return kit.canonical(data)


def sections(data):
    i, w = data["inputs"], data["worked"]
    p, c, m = w["peaks"], w["check"], w["margin"]
    mm = lambda v: f"{v * 1000:.3f}"  # noqa: E731
    sweep_rows = [
        (mm(r["t_coat_m"]), mm(r["coated_diameter_m"]), f"{r['W_s_N_m']:.2f}",
         f"{r['peaks']['horizontal_N_m']:.2f}", f"{r['peaks']['lift_N_m']:.2f}",
         f"{r['check']['lateral_utilisation']:.4f}", f"{r['check']['vertical_utilisation']:.4f}",
         f"{r['margin']['required_weight_N_m']:.2f}",
         "no slip" if r["check"]["is_stable"] else "fails")
        for r in data["sweep"]]
    s1 = (f"<p>For the synthetic 300.000 mm steel pipe with a 15.000 mm wall and a 50.000 mm "
          f"concrete coating, empty, the public API gives a submerged weight of "
          f"{w['W_s_N_m']:.2f} N/m [H, S]. With synthetic peak coefficients C<sub>H</sub> = 1.5 "
          f"and C<sub>Z</sub> = 1.0, a 1.0 m/s wave amplitude and a 0.5 m/s current, the peak "
          f"horizontal and lift loads are {p['horizontal_N_m']:.3f} and {p['lift_N_m']:.3f} N/m. "
          f"With μ = 0.6 and γ = 1.1 (synthetic placeholders, not table values) the lateral "
          f"utilisation is {c['lateral_utilisation']:.4f} and the pipe fails the no-slip check; "
          f"the required submerged weight is {m['required_weight_N_m']:.3f} N/m [H, S]. Every "
          f"value matches the hand calculation of section 5 to a relative tolerance of 1e-12 "
          f"[T].</p><p>The code review fixed one defect (F1: text or None raised TypeError, not "
          f"ValueError) and records four open findings in section 8. This report covers "
          f"<code>dnv_rp_f109</code>; the <code>e305_*</code> modules and "
          f"<code>stability_cases</code> are listed for follow-up reports.</p>")
    s2 = (f"<p>The package {kit.source_link(PACKAGE + '/__init__.py', PACKAGE)} holds static "
          f"on-bottom stability checks of a pipeline on the seabed [S]. "
          f"{kit.source_link(PACKAGE + '/dnv_rp_f109.py', 'dnv_rp_f109')} is the canonical surface: "
          f"submerged weight, log-profile current, peak loads from caller-supplied coefficients and "
          f"the absolute no-slip check with its weight inversion. "
          f"{kit.source_link(PACKAGE + '/simplified.py', 'simplified')} keeps older kN wrappers. "
          f"The scope here is the canonical static check. Generalised displacement and dynamic "
          f"methods are not implemented in the package.</p>")
    s3 = kit.table(("Number", "Value", "Unit", "Source"), kit.number_rows([
        ("Steel outside diameter", i["D_steel_m"] * 1000, "mm", "[H]"),
        ("Steel wall", i["t_wall_m"] * 1000, "mm", "[H]"),
        ("Concrete coating thickness", i["t_coat_m"] * 1000, "mm", "[H]"),
        ("Steel; coating; contents density", "7800; 2400; 0", "kg/m³", "[H]; empty pipe"),
        ("Water density", i["rho_w"], "kg/m³", "[H]"),
        ("Gravity in submerged weight", "9.81", "m/s²", "[S] module constant"),
        ("Reference current; height; roughness", "0.6; 3.0; 0.0001", "m/s; m; m", "[H]"),
        ("Current heading to pipe axis", "90", "deg", "[H]"),
        ("Wave amplitude; period; current", "1.0; 10.0; 0.5", "m/s; s; m/s", "[H]"),
        ("C_H; C_Z", "1.5; 1.0", "-", "[H] placeholders, not table values"),
        ("Load reduction, horizontal; vertical", "1.0; 0.9", "-", "[H]"),
        ("Friction μ; factor γ", "0.6; 1.1", "-", "[H] placeholders, not table values"),
    ]), "Table 2. Numbers used, with sources.")
    s4 = ("<p>Submerged weight: w = g π/4 [ρ<sub>s</sub>(D² − D<sub>i</sub>²) + "
          "ρ<sub>c</sub>(D<sub>c</sub>² − D²) + ρ<sub>i</sub>D<sub>i</sub>² − ρ<sub>w</sub>"
          "D<sub>c</sub>²], g = 9.81 m/s². Diameter-mean current: V<sub>D</sub> = V sinθ "
          "[(1 + 1/x) ln(1 + x) − 1] / ln(1 + z<sub>r</sub>/z<sub>0</sub>), x = D<sub>c</sub>/z<sub>0</sub>. "
          "Peak loads: q = ½ ρ<sub>w</sub> D<sub>c</sub> (U + V)², F<sub>H</sub> = r<sub>H</sub> "
          "C<sub>H</sub> q, F<sub>Z</sub> = r<sub>Z</sub> C<sub>Z</sub> q, KC = U T / D<sub>c</sub>. "
          "Require w &gt; 0 before computing either utilisation. A pipe with w ≤ 0 fails for lack of support. η<sub>h</sub> = γ (F<sub>H</sub> + μ F<sub>Z</sub>) / (μ w + F<sub>R</sub>) "
          "and η<sub>z</sub> = γ F<sub>Z</sub> / w, both ≤ 1. Required weight = max((γ(F<sub>H</sub> + "
          "μ F<sub>Z</sub>) − F<sub>R</sub>)/μ, γ F<sub>Z</sub>) [S]. Equation numbers are those "
          "cited in the module docstrings; no standard text is reproduced.</p>"
          + kit.inventory(PACKAGE, [
              ("dnv_rp_f109", "SI: m, kg/m³, m/s, s, N/m → N/m, m/s, -; utilisation and margins"),
              ("simplified", "SI and kN/m wrappers (inventory only)")])
          + '<p class="caption">Table 3. Public functions and classes, read from source.</p>')
    x = (i["D_steel_m"] + 2 * i["t_coat_m"]) / i["roughness_m"]
    s5 = ("<p>Weight. D<sub>i</sub> = 0.270 m, D<sub>c</sub> = 0.400 m. Bracket: 7800 × 0.0171 + "
          "2400 × 0.07 + 0 − 1025 × 0.16 = 133.38 + 168 − 164 = 137.38 kg/m per π/4; "
          f"w = 9.81 × π/4 × 137.38 = {w['W_s_N_m']:.3f} N/m [H].</p>"
          f"<p>Current. x = 0.4/0.0001 = {x:.0f}; (1 + 1/4000) ln 4001 − 1 = "
          f"{(1 + 1 / x) * math.log1p(x) - 1:.6f}; / ln 30001 = "
          f"{((1 + 1 / x) * math.log1p(x) - 1) / math.log1p(30000):.6f}; V<sub>D</sub> = "
          f"{data['V_D_m_s']:.5f} m/s [H]. The peak-load case below takes the synthetic 0.5 m/s "
          "directly.</p>"
          f"<p>Peak loads. q = 0.5 × 1025 × 0.4 × 1.5² = {p['dynamic_pressure_N_m']:.3f} N/m; "
          f"F<sub>H</sub> = 1.5 q = {p['horizontal_N_m']:.3f} N/m; F<sub>Z</sub> = 0.9 × 1.0 q = "
          f"{p['lift_N_m']:.3f} N/m; KC = 1.0 × 10/0.4 = {p['KC_extreme']:.1f}; M = "
          f"{p['current_ratio']:.1f} [H].</p>"
          f"<p>Check. Demand 1.1 × (691.875 + 0.6 × 415.125) = {c['demand_N_m']:.4f} N/m; capacity "
          f"0.6 w = {c['capacity_N_m']:.3f} N/m; η<sub>h</sub> = {c['lateral_utilisation']:.4f}; "
          f"η<sub>z</sub> = 1.1 × 415.125 / w = {c['vertical_utilisation']:.4f}; governing "
          f"{html.escape(c['governing_check'])}. Required weight {c['demand_N_m']:.4f}/0.6 = "
          f"{m['required_weight_N_m']:.3f} N/m, against uplift 1.1 × 415.125 = "
          f"{m['required_vertical_weight_N_m']:.4f} N/m [H].</p>")
    s6 = (f"<p>{kit.source_link(SPEC.report_test)} asserts the section 5 values from closed forms "
          "written with numbers, recomputes the sweep, and rebuilds the report byte for byte with a "
          "manifest check [T]. "
          f"{kit.source_link('tests/subsea/on_bottom_stability/test_f109_text_inputs_7858.py')} holds "
          "fix F1; the existing package tests (583 in "
          "<code>tests/subsea/on_bottom_stability</code>) pass with it. The comparator class is "
          "closed-form hand calculation; no measured or cross-solver comparison is made.</p>")
    s7 = (kit.table(("Concrete [mm]", "D_c [mm]", "w [N/m]", "F_H [N/m]", "F_Z [N/m]", "η_h",
                     "η_z", "Required w [N/m]", "Result"), sweep_rows,
                    "Table 4. Concrete thickness sweep. Coating adds weight and also raises the "
                    "loads through D_c; coefficients held fixed.")
          + "<p>Displayed values are rounded; results.json keeps 13 significant digits.</p>")
    s8 = ("<ul>"
          "<li><b>F1, fixed.</b> <code>_finite</code> now raises ValueError for text, None "
          "and NumPy arrays. A singleton Boolean array could previously give zero horizontal "
          "demand and a false pass. Refused weights in this run: "
          f"{html.escape(', '.join(data['f1_refused_weights']))} [S, T].</li>"
          "<li><b>F2, open.</b> The sweep holds C<sub>H</sub> and C<sub>Z</sub> fixed. "
          "KC falls from 25 to 16.6667 as coated diameter rises from 0.4 to 0.6 m. "
          "M = V/U stays at 0.5 because both velocities are fixed. The caller must check "
          "the coefficients at each KC. The module gives no warning when KC changes.</li>"
          "<li><b>F3, open.</b> <code>submerged_weight_per_meter</code> takes one coating layer; "
          "multilayer coatings (corrosion coat plus concrete) and concrete water absorption are "
          "NOT_EVALUATED.</li>"
          "<li><b>F4, open.</b> Gravity is fixed at 9.81 m/s² in the weight [S]; callers cannot "
          "supply a different value.</li>"
          "<li><b>F5, open.</b> <code>generalized_stability_check</code> is a deprecated alias of "
          "the absolute check; the generalised displacement and dynamic methods are not "
          "implemented [S].</li>"
          "<li>NOT_EVALUATED: factor and coefficient selection from the standard tables, "
          "soil passive resistance, displacement, flotation, trench and penetration reductions "
          "beyond the supplied multipliers, and any code acceptance.</li></ul>")
    s9 = ("<p>F2 could be closed by returning KC and M with a flag when a sweep moves them. "
          "Follow-up reports are recommended for the <code>e305_*</code> simplified-method "
          "modules, <code>checked_e305</code> and <code>stability_cases</code> (#7297).</p>")
    s10 = ("<ul><li>[H] Synthetic inputs and the arithmetic of section 5.</li>"
           "<li>[S] Module source and its docstring clause locators; digests below.</li>"
           "<li>[T] The test files named in section 6.</li></ul>")
    return [s1, s2, s3, s4, s5, s6, s7, s8, s9, s10]


def build(scratch, output_dir):
    data = calculate(scratch)
    kit.build(SPEC, data, sections(data), output_dir)


if __name__ == "__main__":
    kit.main(build, __doc__)
