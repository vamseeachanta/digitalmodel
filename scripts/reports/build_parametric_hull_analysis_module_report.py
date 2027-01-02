# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the hydrodynamics/parametric_hull_analysis module report (#3327) from committed code.

Both --scratch (outside the checkout) and --output-dir must be explicit.
Only public package functions run; no BEM solver is run.
"""
import json
from pathlib import Path
import sys

sys.path.insert(0, str(Path(__file__).resolve().parent))
import module_report_kit as kit  # noqa: E402

PACKAGE = "src/digitalmodel/hydrodynamics/parametric_hull_analysis"
SPEC = kit.ReportSpec(
    slug="parametric_hull_analysis",
    title="Parametric hull analysis module analysis",
    subtitle="Dispersion, encounter frequency, depth classes and shallow-water factors",
    package=PACKAGE,
    reviewed_revision="4ee637112ffa856e418b14085de19a95ab8ba9dd",
    builder="scripts/reports/build_parametric_hull_analysis_module_report.py",
    report_test="tests/reporting/test_parametric_hull_analysis_module_report.py",
    sources=[f"{PACKAGE}/{name}.py" for name in ("__init__", "forward_speed", "models", "shallow_water", "sweep",
                                                        "passing_ship_sweep")]
            + [f"{PACKAGE}/docs/agent-pack.md",
               "src/digitalmodel/hydrodynamics/hull_library/profile_schema.py",
               "src/digitalmodel/hydrodynamics/hull_library/parametric_hull.py",
               "tests/hydrodynamics/parametric_hull_analysis/test_passing_ship_sweep_depth.py",
               "tests/hydrodynamics/parametric_hull_analysis/test_review_fixes_3327.py",
               "tests/hydrodynamics/parametric_hull_analysis/test_variation_id_scale_keys_3327.py"],
    changes=[{"revision": "A", "date": "2026-12-22", "change":
              "Initial module report for #3327: API inventory, wave number, encounter frequency, "
              "depth class and shallow-water factor values checked by hand, fix F1 (wave_number "
              "refuses a non-physical g), open findings F2 to F4."},
             {"revision": "B", "date": "2026-12-24", "change":
              "Rebuilt on #6391: wave_number stops on a relative Newton step; no computed "
              "value in this report changed."},
             {"revision": "C", "date": "2026-12-24", "change":
              "Fix F5 (passing-ship hull parameters keep underscore keys such as length_scale), "
              "F6 (two passing-ship sweep settings were ignored; corrected on main by #6775, issue #6744 closed), issue #6743 for F2, "
              "passing_ship_sweep added to the inventory, source status of ITTC (2002) and "
              "DNV-RP-C205 stated; no computed value in this report changed."},
             {"revision": "D", "date": "2026-12-27", "change":
              "Rebuilt on #6392: wave_number refuses a positive omega whose omega^2, omega^2 / g or "
              "omega^2 h / g is not a finite normal float; no computed value in this report changed."},
             {"revision": "E", "date": "2026-12-27", "change":
              "Check both dimensional fit limits and describe the zero-speed sweep and input restrictions."},
             {"revision": "F", "date": "2026-12-28", "change":
              "Preserve the supplied midship coefficient through the hull catalog and scaled variants."},
             {"revision": "G", "date": "2026-12-28", "change":
              "Keep an omitted midship coefficient absent when serializing a generated hull profile."},
             {"revision": "H", "date": "2026-12-27", "change":
              "Depth classification preserves decimal boundaries. Encounter and sweep inputs and matched heave comparisons are checked before use."}],
    readme_intro=("inventories the public API of\n"
                  "`src/digitalmodel/hydrodynamics/parametric_hull_analysis`, checks the dispersion,\n"
                  "encounter-frequency, depth-class and shallow-water-factor functions against hand\n"
                  "calculations and records fixes F1, F5 and F6 and open findings F2 to F4. All inputs are\n"
                  "synthetic; BEM results and physical validation are `NOT_EVALUATED`."),
)
G = 9.81
INPUTS = {
    "g_m_s2": G,
    "deep_omega_rad_s": 0.6,
    "finite_depth": {"depth_m": 10.0, "target_k_per_m": 0.1},
    "encounter": {"speed_m_s": 5.0, "headings_deg": [180.0, 90.0, 0.0]},
    "depth_classes": {"draft_m": 10.0, "depths_m": [35.0, 30.0, 20.0, 15.0, 12.0]},
    "shallow_factor": [["heave", 2.0], ["sway", 3.0], ["heave", 5.0], ["heave", 5.0001]],
}


def calculate(scratch):
    """Run the public functions on the synthetic inputs."""
    kit.check_scratch(scratch)
    import math
    import numpy as np
    from digitalmodel.hydrodynamics.parametric_hull_analysis.forward_speed import (
        encounter_frequency, wave_number,
    )
    from digitalmodel.hydrodynamics.parametric_hull_analysis.models import classify_depth
    from digitalmodel.hydrodynamics.parametric_hull_analysis.shallow_water import dnv_shallow_water_factor

    fd = INPUTS["finite_depth"]
    omega_fd = math.sqrt(G * fd["target_k_per_m"] * math.tanh(fd["target_k_per_m"] * fd["depth_m"]))
    enc = INPUTS["encounter"]
    omega_e = encounter_frequency(np.array([INPUTS["deep_omega_rad_s"]]), enc["speed_m_s"],
                                  np.deg2rad(enc["headings_deg"]), g=G)
    dc = INPUTS["depth_classes"]
    refused = []
    try:
        wave_number(np.array([0.6]), g=0.0)
    except ValueError:
        refused.append("g = 0")
    return kit.canonical({
        "inputs": INPUTS,
        "deep_k_per_m": float(wave_number(np.array([INPUTS["deep_omega_rad_s"]]), g=G)[0]),
        "finite_depth_omega_rad_s": omega_fd,
        "finite_depth_k_per_m": float(wave_number(np.array([omega_fd]), fd["depth_m"], g=G)[0]),
        "encounter_rad_s": {f"{h:g}": float(omega_e[0, i]) for i, h in enumerate(enc["headings_deg"])},
        "depth_classes": {f"{d:g}": classify_depth(d, dc["draft_m"]).name for d in dc["depths_m"]},
        "shallow_factor": {f"{dof} {r:g}": dnv_shallow_water_factor(r, dof) for dof, r in INPUTS["shallow_factor"]},
        "f1_refused": refused,
    })


def sections(data):
    """Render the canonical result mapping returned by calculate()."""
    e, sf, dcls = data["encounter_rad_s"], data["shallow_factor"], data["depth_classes"]
    numbers = kit.number_rows([
        ("Deep-water k at ω = 0.6 rad/s", f'{data["deep_k_per_m"]:.6f}', "1/m", "[F, H1]"),
        ("ω for k = 0.1 1/m at h = 10 m", f'{data["finite_depth_omega_rad_s"]:.6f}', "rad/s", "[H1]"),
        ("Finite-depth k recovered at that ω", f'{data["finite_depth_k_per_m"]:.6f}', "1/m", "[F, H1]"),
        ("Encounter ω, head seas (180°), 5 m/s", f'{e["180"]:.6f}', "rad/s", "[F, H2]"),
        ("Encounter ω, beam seas (90°)", f'{e["90"]:.6f}', "rad/s", "[F, H2]"),
        ("Encounter ω, following seas (0°)", f'{e["0"]:.6f}', "rad/s", "[F, H2]"),
        *[(f"Depth class, h = {d} m, T = 10 m", c, "—", "[M, H3]") for d, c in dcls.items()],
        ("Shallow-water factor, heave, h/T = 2", sf["heave 2"], "dimensionless", "[S, H4]"),
        ("Shallow-water factor, sway, h/T = 3", sf["sway 3"], "dimensionless", "[S, H4]"),
        ("Shallow-water factor, heave, h/T = 5", sf["heave 5"], "dimensionless", "[S, H4]"),
        ("Shallow-water factor, heave, h/T = 5.0001", sf["heave 5.0001"], "dimensionless", "[S, H4]"),
    ])
    inventory = kit.inventory(PACKAGE, [
        ("forward_speed", "ω rad/s, depth m, g m/s², speed m/s, heading rad → k 1/m, ω_e rad/s, remapped RAOs, 6×6 speed terms"),
        ("models", "depth m and draft m → PIANC depth class; sweep configuration models"),
        ("shallow_water", "h/T and degree of freedom → added-mass factor; bank geometry → PIANC suction force and clearance width"),
        ("sweep", "hull profile, parameter ranges, BEM delegate → sweep results (solver run delegated)"),
        ("passing_ship_sweep", "hull variants, passing vessel, separations m, speeds m/s, depths m → peak surge and sway N, yaw N·m (calculator delegated)"),
    ])
    return [
        f"<p>The dispersion, encounter-frequency, depth-class and shallow-water-factor functions of <code>hydrodynamics/parametric_hull_analysis</code> reproduce independent hand values: the deep-water and finite-depth wave numbers [H1], encounter frequencies {e['180']:.6f}, {e['90']:.6f} and {e['0']:.6f} rad/s in head, beam and following seas at 5 m/s [H2], the PIANC h/T classes inside the bands and the package's local convention at three band edges [H3] and the shallow-water added-mass fit [H4]. Fix F1: <code>wave_number</code> refused no gravity value; g = 0 gave infinite wave numbers. Fix F5: the passing-ship sweep reduced the hull library's parameter labels such as <code>length_scale=0.9</code> to <code>scale</code>. Open finding F2: the shallow-water factor steps from {sf['heave 5']:.3f} to {sf['heave 5.0001']:.3f} at h/T = 5 (#6743); F6: two passing-ship sweep settings were ignored; main corrected them in #6775 (#6744). BEM results, passing-ship forces, squat and physical validation are NOT_EVALUATED.</p>",
        f"<p>The reviewed baseline is <code>{SPEC.reviewed_revision}</code>. "
        "This report uses the current files under <code>sources</code> in the manifest. "
        "Compare their hashes with <code>reviewed_sources</code> or see <code>changed_since_review</code> for the list of differences.</p>"
        f"<p>The parametric BEM sweep solves RAOs at zero forward speed only. Separate functions provide forward-speed and shallow-water corrections. This report checks the closed-form helpers; the sweep, the RAO remapping, the passing-ship route and the squat modules are covered by the knowledge pack [A] and the module tests.</p>{inventory}",
        "<p>All inputs are synthetic.</p>"
        + kit.table(["Input", "Value and units", "Basis"], [
            ("Gravity g", "9.81 m/s² (package default)", "[F]"),
            ("Deep-water frequency", "ω = 0.6 rad/s", "Synthetic"),
            ("Finite depth", "h = 10 m; ω chosen so that k = 0.1 1/m", "Synthetic"),
            ("Forward speed and headings", "5 m/s; 180° (head), 90° (beam), 0° (following)", "Synthetic"),
            ("Depth classes", "draft 10 m; depths 35, 30, 20, 15 and 12 m", "Synthetic band edges"),
            ("Shallow-water factor", "heave at h/T 2, 5 and 5.0001; sway at h/T 3", "Synthetic"),
        ], "Table 3.1. Synthetic inputs."),
        "<p>[F] Dispersion ω² = g k tanh(kh), deep water k = ω²/g, solved by Newton iteration to a relative step |Δk|/k below 1e-10 (#6391; an absolute step was used before). Encounter frequency ω_e = ω − k U cos β with β = π head seas. [M] PIANC (1992) bands as reported by ITTC (2002): deep h/T &gt; 3, medium 1.5 &lt; h/T &lt; 3, shallow 1.2 &lt; h/T &lt; 1.5, very shallow h/T &lt; 1.2. The published bands use strict inequalities and assign none of the boundaries 3.0, 1.5 and 1.2. The package assigns each boundary to the shallower class by local convention: medium 1.5 &lt; h/T ≤ 3, shallow 1.2 &lt; h/T ≤ 1.5, very shallow h/T ≤ 1.2. [S] The local fit applies for 1.05 ≤ h/T ≤ 5. Smaller ratios raise ValueError. The factor is 1 + a/(h/T − 1)^b with (a, b) = (0.40, 0.80) heave and (0.30, 0.75) sway, and 1 above h/T = 5.</p>",
        "<p>[H1] k = 0.36/9.81 = 0.036697 1/m. With k = 0.1 and h = 10 m, ω = √(9.81 × 0.1 × tanh 1) = 0.864363 rad/s; the solver must return k = 0.1.</p>"
        "<p>[H2] ω_e = 0.6 − 0.036697 × 5 × cos β: head 0.6 + 0.183486 = 0.783486, beam 0.6, following 0.416514 rad/s.</p>"
        "<p>[H3] Draft 10 m: depths 35, 30, 20, 15 and 12 m give h/T = 3.5, 3.0, 2.0, 1.5 and 1.2. The published bands give 3.5 deep and 2.0 medium. 3.0, 1.5 and 1.2 lie on boundaries that the published bands leave unassigned, so these three cases test the package's local convention, not the source: 3.0 medium, 1.5 shallow, 1.2 very shallow.</p>"
        "<p>[H4] Heave at 2: 1 + 0.4/1 = 1.4. Sway at 3: 1 + 0.3/2^0.75 = 1.178381. Heave at 5: 1 + 0.4/4^0.8 = 1.131951; above 5 the function returns 1.</p>",
        "<p>The report test [Q] compares the delivered results and a fresh run with H1 to H4: relative 1e-12 for closed forms and 1e-9 for the Newton solution. A negative control regenerates a consistent report with a wrong encounter frequency and requires the hand checks to fail. Two clean builds must give identical bytes, and every manifest digest is read back. Fixes F1 and F5 have their own tests [T, T5], which fail on the code before each fix.</p>",
        "<p>Every cell is formatted from the canonical results; values carry 13 significant digits in <a href=\"results.json\">results.json</a>.</p>"
        + kit.table(["Quantity", "Value", "Unit", "Source"], numbers, "Table 7.1. Numbers in this report with their sources (section 10)."),
        "<p>F1 (corrected). <code>wave_number</code> validated depth and frequency but not gravity: g = 0 returned infinite wave numbers, a negative g negative ones and NaN a NaN array, and <code>encounter_frequency</code> passed them on. Both now raise <code>ValueError</code>. Tests [T] fail on the reviewed revision.</p>"
        "<p>F2 (open). <code>dnv_shallow_water_factor</code> returns the fit up to h/T = 5 and 1 above it, so heave added mass drops by 11.7 % across h/T = 5 (1.132 to 1.000). The fit is stated as approximating DNV-RP-C205 Table 7-1; the table and its range are not verified here. A change of either the cut-off or the fit moves published factors and needs the source table. Tracked in <a href=\"https://github.com/vamseeachanta/digitalmodel/issues/6743\">#6743</a>.</p>"
        "<p>F3 (open). At ω = 0 in finite depth <code>wave_number</code> returns 1e-12 1/m (the positivity floor), not 0. The encounter shift this gives is k U |cos β|, at most 10⁻¹² × 10 = 10⁻¹¹ rad/s at 10 m/s (reached at β = 0 and β = π), and does not affect results.</p>"
        "<p>F4 (open). The package default g = 9.81 m/s² differs from standard gravity 9.80665 m/s²; the docstring states the 3.4e-4 relative effect on k.</p>"
        "<p>The passing-ship sweep requires a block coefficient Cb. A hull profile may also supply a finite midship coefficient 0 &lt; Cm ≤ 1. Generated profiles omit an unset Cm on serialization. An explicit null Cm in a catalog entry is invalid. Catalog files and scaled variants preserve Cm, so the midship area uses the variant beam and draft times Cm. If Cm is omitted, the parabola implies Cm = 3 Cb / 2 and requires Cb ≤ 2/3. An independent Cm inconsistent with that parabola produces a volume warning.</p>"
        "<p>F5 (corrected). <code>HullParametricSpace</code> labels each variant <code>&lt;base&gt;__beam_scale=1.1_length_scale=0.9</code>, and the code and its docstring name only underscore keys (<code>length_scale</code>, <code>beam_scale</code>, <code>draft_scale</code>, <code>depth_scale</code>). <code>_parse_variation_id</code> in <code>passing_ship_sweep</code> split the label at every <code>_</code>, so <code>run_passing_ship_sweep</code> stored <code>hull_params = {'scale': 0.9}</code> for that variant and lost the other parameters. The parser reads the suffix after the last <code>__</code>. Each value ends at the next <code>_</code> or the end of the label. Hull scales must be finite and positive. Tests [T5] fail on the code before the fix.</p>"
        "<p>F6 (corrected, #6775). <code>PassingShipSweepConfig.stagger_n_points</code> (then default 50, described as points along the track) and <code>parallel</code> (then default true) were not read by <code>run_passing_ship_sweep</code>: the time history used a 1 s step from −2 to +2 times the moored hull’s length between perpendiculars (<code>length_bp</code>), excluding the end point. The scenarios ran in series, so a caller who set either field got no change and no error. Main corrected both in #6775: <code>stagger_n_points</code> now defaults to None, which keeps the 1 s step, and otherwise must be a whole number of at least 100 and is passed to <code>generate_time_history</code> as <code>n_points</code>; <code>parallel</code> now defaults to false and true is refused. <a href=\"https://github.com/vamseeachanta/digitalmodel/issues/6744\">#6744</a> is closed.</p>"
        "<p>NOT_EVALUATED: BEM sweeps (delegated to Capytaine), RAO remapping against a forward-speed solver, strip-theory speed terms, PIANC bank suction and clearance, squat and passing-ship forces, and physical validation.</p>",
        "<p>The DNV-RP-C205 table behind the shallow-water fit should be checked against the licensed edition before F2 is resolved; the fit should then be continuous at its upper limit. A forward-speed RAO from a solver with speed terms would be the next validation case for the remapping.</p>",
        f"<ul><li>[F] {kit.source_link(PACKAGE + '/forward_speed.py')}: dispersion, encounter frequency, RAO remapping, strip-theory terms.</li>"
        f"<li>[M] {kit.source_link(PACKAGE + '/models.py')}: depth classes; PIANC (1992) as reported in ITTC (2002), 23rd ITTC, vol. I, Appendix A.1, p. 201, with strict inequalities; the assignment of the three boundaries is a local convention of the package. The ITTC report is confirmed as the Manoeuvring Committee final report, Proceedings of the 23rd ITTC, Venice 2002, pp. 153–234; the band values at p. 201 were not re-read for revision C and are assumed as recorded in revision A. The PIANC (1992) report itself is not established.</li>"
        f"<li>[S] {kit.source_link(PACKAGE + '/shallow_water.py')}: shallow-water factor and bank effects. The cited DNV-RP-C205 (2021) Table 7-1 is assumed: table number, content and range are not established without the licensed edition.</li>"
        f"<li>[P] {kit.source_link(PACKAGE + '/passing_ship_sweep.py')}: passing-ship sweep and variation-label parsing.</li>"
        f"<li>[A] {kit.source_link(PACKAGE + '/docs/agent-pack.md')}: module knowledge pack.</li>"
        f"<li>[T] {kit.source_link('tests/hydrodynamics/parametric_hull_analysis/test_review_fixes_3327.py')}: tests of fix F1.</li>"
        f"<li>[T5] {kit.source_link('tests/hydrodynamics/parametric_hull_analysis/test_variation_id_scale_keys_3327.py')}: tests of fix F5.</li>"
        f"<li>[Q] {kit.source_link(SPEC.report_test)}: hand checks, negative control, links and byte rebuild.</li>"
        "<li>[H1] to [H4]: hand calculations in section 5.</li></ul>",
    ]


def build(scratch, output_dir):
    """Build from synthetic inputs using an external scratch path and an output directory."""
    data = calculate(scratch)
    kit.build(SPEC, data, sections(data), output_dir)

    # Keep builds reproducible without Git history. The report test verifies
    # every baseline digest against the pinned main commit.
    path = Path(output_dir) / "manifest.json"
    manifest = json.loads(path.read_text(encoding="utf-8"))
    sources = manifest["sources"]
    reviewed = sources | {
        "src/digitalmodel/hydrodynamics/hull_library/parametric_hull.py":
            "df83c05234db1c9bf42a41aeff6fbd91b8f798d670d8c487d98b720ada2a2ede",
        "src/digitalmodel/hydrodynamics/hull_library/profile_schema.py":
            "31cad96b9175f0783cd0ba9c7e716f78e1875b3889751dd47f251eee1ebb8157",
        f"{PACKAGE}/forward_speed.py":
            "687065f9e6404ddd11b4a3bffbf67afd4b52efb7a3d4ba9c8a48fa43f6c83cbe",
        f"{PACKAGE}/models.py":
            "ba981ec96ba6925fa4362a86f849dc6d853ab4b0631ea63937f14d380fb5ded7",
        f"{PACKAGE}/passing_ship_sweep.py":
            "d80fefdce61c2a0d815327ee0f315c3c3f0368e8d8cb59413fc02ca7bfca38bb",
        f"{PACKAGE}/shallow_water.py":
            "beac136b0d3de460c80f5f6d242bf42b3d08934056ac48440386c03d18806e54",
        f"{PACKAGE}/sweep.py":
            "ac63a62d463756cd8c64aae353dd5cff154388174b610a414af719b09dc6695a",
        SPEC.report_test:
            "d607da0e9af6aa23f32cc1da03910eeb65ba0e3f9843e82db0bac4e6e62a8525",
    }
    manifest["reviewed_sources"] = reviewed
    manifest["changed_since_review"] = sorted(p for p in sources if sources[p] != reviewed[p])
    path.write_text(kit.json_text(manifest), encoding="utf-8", newline="\n")


if __name__ == "__main__":
    kit.main(build, __doc__)
