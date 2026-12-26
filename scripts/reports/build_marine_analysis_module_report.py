# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the marine_ops/marine_analysis module report (#7846) from committed code.

Both --scratch (outside the checkout) and --output-dir must be explicit.
Only public package functions run; no licensed solver is used.
"""
from pathlib import Path
import sys

sys.path.insert(0, str(Path(__file__).resolve().parent))
import module_report_kit as kit  # noqa: E402

PACKAGE = "src/digitalmodel/marine_ops/marine_analysis"
CORE = f"{PACKAGE}/catenary/simplified.py"
SPEC = kit.ReportSpec(
    slug="marine_analysis",
    title="Marine analysis module analysis",
    subtitle="Closed-form simplified catenary: angle route, force route and fairlead forces",
    package=PACKAGE,
    reviewed_revision="e0161057e85cc044c559e530e0b22702a069544b",
    builder="scripts/reports/build_marine_analysis_module_report.py",
    report_test="tests/reporting/test_marine_analysis_module_report.py",
    sources=[CORE] + [f"tests/marine_ops/marine_analysis/{name}.py" for name in (
        "test_simplified_catenary_angle_audit_4278", "test_simplified_catenary_non_finite_6473")],
    changes=[{"revision": "A", "date": "2026-12-25", "change":
              "Initial module report for #7846: API inventory of the closed-form simplified "
              "catenary (catenary/simplified.py), a synthetic line worked by hand through the angle "
              "and force routes and the fairlead forces, open findings F1 (missing dictionary keys "
              "escape as KeyError), F2 (conflicting inputs) and F3 (rest of the package not "
              "covered)."}],
    readme_intro=("inventories the closed-form simplified catenary of\n"
                  "`src/digitalmodel/marine_ops/marine_analysis` (`catenary/simplified.py`), works a\n"
                  "synthetic line by hand through the angle route, the force route and the fairlead\n"
                  "forces, and records open findings F1 to F3. The RAO readers, the BVP and\n"
                  "lazy-wave solvers and the rest of the package are outside this revision. Code\n"
                  "conformance is `NOT_EVALUATED`."),
)
INPUTS = {
    "vertical_distance_m": 100.0,
    "angle_from_vertical_deg": 30.0,
    "weight_per_length_N_per_m": 500.0,
    "fairlead_force_N": 100000.0,
}


def calculate(scratch):
    """Run the public functions on the synthetic inputs."""
    kit.check_scratch(scratch)
    from digitalmodel.marine_ops.marine_analysis.catenary.simplified import (
        SimplifiedCatenarySolver, solve_catenary_dict,
    )

    solver = SimplifiedCatenarySolver()
    d, q, w, f = (INPUTS[k] for k in ("vertical_distance_m", "angle_from_vertical_deg",
                                      "weight_per_length_N_per_m", "fairlead_force_N"))
    angle = solver.solve_from_angle(q, d)
    force = solver.solve_from_force(f, w, d)
    fv, ft, fh = solver.calculate_forces(w, angle.arc_length, 90.0 - q)
    try:
        solve_catenary_dict({"F": f, "d": d})
        f1 = "no error"
    except (KeyError, ValueError) as exc:
        f1 = f"{type(exc).__name__}: {exc}"
    return kit.canonical({
        "inputs": INPUTS,
        "angle_bend_radius_m": angle.bend_radius,
        "angle_arc_length_m": angle.arc_length,
        "angle_horizontal_distance_m": angle.horizontal_distance,
        "force_horizontal_tension_N": force.horizontal_tension,
        "force_catenary_parameter_m": force.horizontal_tension / w,
        "force_arc_length_m": force.arc_length,
        "force_horizontal_distance_m": force.horizontal_distance,
        "force_weight_suspended_N": force.weight_suspended,
        "force_shape_parameter_per_m": force.shape_parameter,
        "fairlead_vertical_N": fv,
        "fairlead_total_N": ft,
        "fairlead_horizontal_N": fh,
        "f1_missing_w": f1,
    })


def sections(data):
    """The ten section bodies."""
    numbers = kit.number_rows([
        ("Angle route: catenary parameter a (bend radius at touchdown)", data["angle_bend_radius_m"], "m", "[S, H1]"),
        ("Angle route: suspended length S", data["angle_arc_length_m"], "m", "[S, H1]"),
        ("Angle route: horizontal span X", data["angle_horizontal_distance_m"], "m", "[S, H1]"),
        ("Fairlead vertical force F_v", data["fairlead_vertical_N"], "N", "[S, H2]"),
        ("Fairlead total force F", data["fairlead_total_N"], "N", "[S, H2]"),
        ("Fairlead horizontal force F_h", data["fairlead_horizontal_N"], "N", "[S, H2]"),
        ("Force route: horizontal tension H", data["force_horizontal_tension_N"], "N", "[S, H3]"),
        ("Force route: catenary parameter a = H/w", data["force_catenary_parameter_m"], "m", "[S, H3]"),
        ("Force route: horizontal span X", data["force_horizontal_distance_m"], "m", "[S, H3]"),
        ("Force route: suspended length S", data["force_arc_length_m"], "m", "[S, H3]"),
        ("Force route: suspended weight W", data["force_weight_suspended_N"], "N", "[S, H3]"),
        ("Force route: shape parameter w/H", data["force_shape_parameter_per_m"], "1/m", "[S, H3]"),
    ])
    inventory = kit.inventory(PACKAGE, [
        ("catenary/simplified", "q from vertical (deg), d (m) → a, S, X (m); F (N), w (N/m), d (m) → H (N), "
         "S, X (m), W (N), w/H (1/m); w, S, angle from horizontal → F_v, F, F_h (N)"),
    ])
    return [
        f"<p>The closed-form simplified catenary of <code>marine_ops/marine_analysis</code> reproduces independent hand values for a synthetic line with d = 100 m and w = 500 N/m. The angle route at 30° from vertical gives a = {data['angle_bend_radius_m']:.3f} m, S = {data['angle_arc_length_m']:.3f} m and X = {data['angle_horizontal_distance_m']:.3f} m [H1]. The fairlead forces on that geometry are F_v = {data['fairlead_vertical_N']:.3f} N, F = {data['fairlead_total_N']:.3f} N and F_h = {data['fairlead_horizontal_N']:.3f} N [H2]. The force route fed F = 100 000 N returns the same catenary, H = {data['force_horizontal_tension_N']:.3f} N and X = {data['force_horizontal_distance_m']:.3f} m [H3]. No defect changes a reported value. Open findings: F1 (a missing dictionary key escapes as KeyError), F2 (conflicting inputs) and F3 (the rest of the package). Code conformance is NOT_EVALUATED.</p>",
        f"<p>Reviewed source revision: <code>{SPEC.reviewed_revision}</code>. The package holds 52 Python files: RAO readers and processors (AQWA, OrcaFlex), the catenary BVP, multi-segment and lazy-wave solvers, hydrodynamic-coefficient parsers, OCIMF extraction, profiling, validation and plotting. This revision covers the closed-form core, <code>catenary/simplified.py</code>, below. The rest are follow-ups (F3).</p>{inventory}",
        "<p>All inputs are synthetic. The line is inextensible and uniform, with the catenary low point at the touchdown.</p>"
        + kit.table(["Input", "Value and units", "Basis"], [
            ("Vertical distance fairlead to touchdown d", "100 m", "Synthetic"),
            ("Departure angle q", "30° from vertical (60° from horizontal)", "Synthetic"),
            ("Submerged weight per length w", "500 N/m", "Synthetic"),
            ("Fairlead force F (force route)", "100 000 N", "Synthetic; chosen to equal the H2 result"),
        ], "Table 3.1. Synthetic inputs."),
        "<p>[S] Catenary with the low point at the touchdown: y = a(cosh(x/a) − 1), a = H/w, T = H + w y. Angle route, with θ = 90° − q the angle from horizontal at the fairlead: sinh(X/a) = tan θ and cosh(X/a) = 1/cos θ, so a = d cos θ/(1 − cos θ), S = a tan θ and X = a asinh(tan θ). Fairlead forces: F_v = w S, F = F_v/sin θ, F_h = F cos θ. Force route: H = F − w d, a = H/w, X = a acosh(1 + d/a), S = a sinh(X/a), W = w S, shape parameter w/H. The model neglects elastic stretch, bending stiffness, seabed friction, current drag and dynamics.</p>",
        f"<p>[H1] θ = 60°, cos θ = 0.5, tan θ = √3 = 1.732051. a = 100 × 0.5/0.5 = {data['angle_bend_radius_m']:.3f} m; S = 100 × 1.732051 = {data['angle_arc_length_m']:.3f} m; X = 100 × asinh(√3) = 100 × ln(2 + √3) = {data['angle_horizontal_distance_m']:.3f} m.</p>"
        f"<p>[H2] F_v = 500 × {data['angle_arc_length_m']:.6f} = {data['fairlead_vertical_N']:.3f} N; F = {data['fairlead_vertical_N']:.3f}/sin 60° = {data['fairlead_total_N']:.3f} N; F_h = {data['fairlead_total_N']:.3f} × 0.5 = {data['fairlead_horizontal_N']:.3f} N. Check: F_h = w a = 500 × 100 = 50 000 N and F = H + w d = 50 000 + 50 000 N.</p>"
        f"<p>[H3] H = 100 000 − 500 × 100 = {data['force_horizontal_tension_N']:.3f} N; a = 50 000/500 = {data['force_catenary_parameter_m']:.3f} m; X = 100 × acosh(2) = 100 × ln(2 + √3) = {data['force_horizontal_distance_m']:.3f} m; S = 100 × sinh(acosh 2) = 100 × √3 = {data['force_arc_length_m']:.3f} m; W = 500 × S = {data['force_weight_suspended_N']:.3f} N; w/H = {data['force_shape_parameter_per_m']:.6f} 1/m. The force route closes on the angle route: same a, S and X.</p>",
        "<p>The report test [Q] compares the delivered results and a fresh run with H1 to H3 at relative tolerance 1e-12. A negative control regenerates a consistent report with a wrong span and requires the hand checks to fail. Two clean builds must give identical bytes, and every manifest digest is read back. The module tests [T] cover the angle datum and non-finite and boolean inputs.</p>",
        "<p>Every cell is formatted from the canonical results; values carry 13 significant digits in <a href=\"results.json\">results.json</a>.</p>"
        + kit.table(["Quantity", "Value", "Unit", "Source"], numbers, "Table 7.1. Numbers in this report with their sources (section 10)."),
        f"<p>F1 (open). <code>solve_catenary_dict</code> documents ValueError for invalid input, and <code>calculate_forces_dict</code> documents ValueError only for a geometry record that matches neither datum, but a missing <code>w</code>, <code>d</code>, <code>q</code>, <code>S</code> or <code>weightPerUnitLength</code> escapes as KeyError: the force-route call without <code>w</code> gives <code>{data['f1_missing_w']}</code>. A name-checked ValueError is the intended fix. The source file is bound by digest in the mooring screening run record and the passing-ship preparation manifest, so the fix needs those records rebuilt in the same change.</p>"
        "<p>F2 (open). <code>solve_catenary_dict</code> takes the force route whenever <code>F</code> is present and ignores a supplied <code>q</code> or <code>X</code> without a message, so a record with inconsistent F and q is not detected. Refusing, or checking, a second definition is a design decision for the next revision.</p>"
        "<p>F3 (open). The RAO readers and processors, the BVP, multi-segment and lazy-wave catenary solvers, the hydrodynamic-coefficient parsers, OCIMF extraction, profiling, validation and plotting are not reviewed here. Their results are not established by this report.</p>"
        "<p>NOT_EVALUATED: elastic stretch, seabed contact length and friction, current and wave loading, line dynamics, any mooring code check (no safety factor is applied) and physical validation.</p>",
        "<p>The next revision should fix F1 and rebuild the two bound records, settle F2 with tests that fail on this revision, then extend the report to the multi-segment catenary (<code>catenary/multi_segment.py</code>) against an elastic hand case, and then to the RAO processing chain one module at a time (F3).</p>",
        f"<ul><li>[S] {kit.source_link(CORE)}: closed-form simplified catenary; the formulation is stated in the module docstrings (no external source is cited there).</li>"
        f"<li>[T] {kit.source_link('tests/marine_ops/marine_analysis/test_simplified_catenary_angle_audit_4278.py')}, {kit.source_link('tests/marine_ops/marine_analysis/test_simplified_catenary_non_finite_6473.py')}: module tests.</li>"
        f"<li>[Q] {kit.source_link(SPEC.report_test)}: hand checks, negative control, links and byte rebuild.</li>"
        "<li>[H1] to [H3]: hand calculations in section 5.</li></ul>",
    ]


def build(scratch, output_dir):
    """Write the five deliverables."""
    data = calculate(scratch)
    kit.build(SPEC, data, sections(data), output_dir)


if __name__ == "__main__":
    kit.main(build, __doc__)
