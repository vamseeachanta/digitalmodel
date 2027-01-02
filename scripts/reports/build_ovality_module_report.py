# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the structural/ovality module report (#8002) from committed code.

Both --scratch (outside the checkout) and --output-dir must be explicit.
Only public package functions run; no FE or collapse solver is run.
"""
from pathlib import Path
import sys

sys.path.insert(0, str(Path(__file__).resolve().parent))
import module_report_kit as kit  # noqa: E402

PACKAGE = "src/digitalmodel/structural/ovality"
SPEC = kit.ReportSpec(
    slug="ovality",
    title="Pipe ovality module analysis",
    subtitle="Out-of-roundness from diameters, harmonic radial profile and caller-supplied roundness limits",
    package=PACKAGE,
    reviewed_revision="99c38bcff69f26bfd14245033500eebc3655d697",
    builder="scripts/reports/build_ovality_module_report.py",
    report_test="tests/reporting/test_ovality_module_report.py",
    sources=[f"{PACKAGE}/{name}.py" for name in ("__init__", "harmonic_profile", "workflow")]
            + [f"{PACKAGE}/docs/agent-pack.md",
               "tests/structural/ovality/test_workflow_input_checks_8002.py"],
    changes=[{"revision": "A", "date": "2026-12-25", "change":
              "Initial module report for #8002: API inventory, the diameter and fraction routes of "
              "the workflow router, the harmonic radial profile, its sampled summary and the capped "
              "roundness allowance worked by hand on one synthetic 12.75 in pipe; fix F1 (the router "
              "accepted NaN, infinity, booleans, text and a fraction of 2 or more), open findings F2 to F4."},
             {"revision": "B", "date": "2026-12-26", "change":
              "Distinguish selected-route checks from CLI defaults and identify the workbook attribution. Default extremes are now null."}],
    readme_intro=("inventories the public API of `src/digitalmodel/structural/ovality`,\n"
                  "checks the workflow router, the harmonic radial profile and the capped roundness\n"
                  "allowance against hand calculations on one synthetic pipe and records fix F1 and\n"
                  "open findings F2 to F4. Code acceptance limits, collapse and physical validation are\n"
                  "`NOT_EVALUATED`."),
)
INPUTS = {
    "diameter_in": 12.75,
    "out_of_roundness_mm": 2.3,
    "wall_thickness_m": 0.0127,
    "profile_angles_deg": [0.0, 45.0, 90.0, 135.0, 180.0, 270.0, -90.0],
    "summary_grid_step_deg": 15,
    "axis_offset_m": 0.001,
    "synthetic_policy": {"relative_limit_fraction": 0.015, "absolute_limit_m": 0.0035},
    "router_mm": {"nominal_OD": 323.85, "max_OD": 325.0, "min_OD": 322.7, "allowable": 0.03},
    "router_fraction": {"nominal_OD": 323.85, "ovality_fraction": 0.01},
    "refused": [["nominal_OD", "nan"], ["allowable", "inf"], ["nominal_OD", "True"],
                ["ovality_fraction", "2.0"]],
}


def calculate(scratch):
    """Run the public functions on the synthetic inputs."""
    work = kit.check_scratch(scratch)
    from digitalmodel.structural.ovality.harmonic_profile import (
        HarmonicPipe, RoundnessLimit, capped_roundness_limit, diameter_thickness_ratio,
        sample_profile, summarize_profile,
    )
    from digitalmodel.structural.ovality.workflow import router

    pipe = HarmonicPipe.from_inches_and_mm(INPUTS["diameter_in"], INPUTS["out_of_roundness_mm"])
    points = sample_profile(pipe, INPUTS["profile_angles_deg"])
    grid = range(0, 361, INPUTS["summary_grid_step_deg"])
    summary = summarize_profile(pipe, grid, axis_offset_m=INPUTS["axis_offset_m"])
    policy = INPUTS["synthetic_policy"]
    allowance = capped_roundness_limit(RoundnessLimit(pipe.diameter_m, **policy))
    lower_cap = capped_roundness_limit(RoundnessLimit(pipe.diameter_m, policy["relative_limit_fraction"], 0.01))

    def run(name, settings):
        cfg = {"_config_dir_path": str(work), "basename": name,
               "pipe_ovality": {**settings, "output_dir": "out"}}
        out = router(cfg)["pipe_ovality"]
        return {k: out[k] for k in ("nominal_OD", "max_OD", "min_OD", "out_of_roundness",
                                    "ovality_percent", "allowable", "passes")}

    values = {"nan": float("nan"), "inf": float("inf"), "True": True, "2.0": 2.0}
    refused = []
    for key, text in INPUTS["refused"]:
        settings = {"nominal_OD": 323.85, "max_OD": 325.0, "min_OD": 322.7}
        if key == "ovality_fraction":
            settings = {"nominal_OD": 323.85}
        settings[key] = values[text]
        try:
            run("refused", settings)
        except ValueError:
            refused.append(f"{key} = {text}")
    assert not (work / "out" / "refused_ovality.csv").exists()
    return kit.canonical({
        "inputs": INPUTS,
        "pipe": {"diameter_m": pipe.diameter_m, "out_of_roundness_m": pipe.out_of_roundness_m,
                 "ovality_fraction": pipe.ovality_fraction},
        "d_over_t": diameter_thickness_ratio(pipe.diameter_m, INPUTS["wall_thickness_m"]),
        "profile": {f"{p.angle_deg:g}": {"radius_m": p.radius_m, "x_m": p.x_m, "y_m": p.y_m,
                                         "radial_difference_m": p.radial_difference_m} for p in points},
        "summary": {name: getattr(summary, name) for name in summary.__dataclass_fields__},
        "allowance_m": {"relative": allowance.relative_limit_m, "capped": allowance.capped_limit_m,
                        "capped_cap_above_relative": lower_cap.capped_limit_m},
        "router_diameters": run("diameters", INPUTS["router_mm"]),
        "router_fraction": run("fraction", INPUTS["router_fraction"]),
        "f1_refused": refused,
    })


def sections(data):
    """The ten section bodies."""
    p, s, a = data["pipe"], data["summary"], data["allowance_m"]
    rd, rf, pr = data["router_diameters"], data["router_fraction"], data["profile"]
    numbers = kit.number_rows([
        ("Diameter D (12.75 in)", f'{p["diameter_m"]:.5f}', "m", "[P, H1]"),
        ("Diameter difference q (2.3 mm)", f'{p["out_of_roundness_m"]:.4f}', "m", "[P, H1]"),
        ("Ovality q/D", f'{p["ovality_fraction"]:.9f}', "dimensionless", "[P, H1]"),
        ("D/t at t = 12.700 mm", f'{data["d_over_t"]:.3f}', "dimensionless", "[P, H1]"),
        ("Radius at 0°", f'{pr["0"]["radius_m"]:.6f}', "m", "[P, H2]"),
        ("Radius at 45°", f'{pr["45"]["radius_m"]:.6f}', "m", "[P, H2]"),
        ("Radius at 90°", f'{pr["90"]["radius_m"]:.6f}', "m", "[P, H2]"),
        ("Sampled max x (15° grid)", f'{s["max_x_m"]:.6f}', "m", "[P, H3]"),
        ("Sampled max y (15° grid)", f'{s["max_y_m"]:.6f}', "m", "[P, H3]"),
        ("Axis-product area proxy π max(x) max(y)", f'{s["axis_product_area_m2"]:.9f}', "m²", "[P, H3]"),
        ("Reference circle area π (D/2)²", f'{s["circle_area_m2"]:.9f}', "m²", "[P, H3]"),
        ("Diameter difference from the samples", f'{s["diameter_difference_m"]:.4f}', "m", "[P, H3]"),
        ("Relative allowance D f (f = 0.015, synthetic)", f'{a["relative"]:.8f}', "m", "[P, H4]"),
        ("Capped allowance, cap 0.0035 m (synthetic)", f'{a["capped"]:.4f}', "m", "[P, H4]"),
        ("Router out-of-roundness, diameter route", f'{rd["out_of_roundness"]:.9f}', "dimensionless", "[W, H5]"),
        ("Router max_OD, fraction route O = 0.01", f'{rf["max_OD"]:.5f}', "mm", "[W, H5]"),
        ("Router min_OD, fraction route O = 0.01", f'{rf["min_OD"]:.5f}', "mm", "[W, H5]"),
    ])
    inventory = kit.inventory(PACKAGE, [
        ("harmonic_profile", "D m, q m (or in and mm), angles deg, axis offset m, caller policy fraction and cap m → ovality, radial profile m, sampled axes m, area proxies m², allowance m"),
        ("workflow", "configuration mapping with nominal_OD, max_OD and min_OD (any one length unit) or a fraction, optional allowable → out-of-roundness, verdict, one CSV row"),
    ])
    return [
        f"<p>The public functions of <code>structural/ovality</code> reproduce independent hand values for one synthetic 12.75 in pipe with a 2.3 mm diameter difference: ovality q/D = {p['ovality_fraction']:.6f} [H1], the harmonic radii {pr['0']['radius_m']:.6f}, {pr['45']['radius_m']:.6f} and {pr['90']['radius_m']:.6f} m at 0°, 45° and 90° [H2], the sampled summary [H3], the capped allowance [H4] and both routes of the workflow router [H5]. F1 applies to inputs on the selected route. The router accepted NaN, infinity, booleans, text and an ovality fraction of 2 or more, and wrote a CSV row and a verdict for them; it now raises <code>ValueError</code> and writes nothing. Open findings F2 to F4 are listed in section 8. API 5L and DNV-OS-F101 acceptance limits, collapse and physical validation are NOT_EVALUATED.</p>",
        f"<p>Reviewed source revision: <code>{SPEC.reviewed_revision}</code> with the correction F1 of this report. The package has two entry points: the <code>pipe_ovality</code> engine workflow [W], which turns three diameters or a fraction into an out-of-roundness and a pass/fail against an allowable, and the harmonic profile helpers [P], which describe an oval section as r(θ) = D/2 (1 + S cos 2θ). The harmonic method comes from a legacy workbook [P]. Its attribution to page 48 is unverified. Both entry points are geometry only.</p>{inventory}",
        "<p>All inputs are synthetic; the policy fraction and cap are not taken from any code.</p>"
        + kit.table(["Input", "Value and units", "Basis"], [
            ("Diameter", "12.75 in = 0.32385 m (exact inch factor 0.0254 m)", "Synthetic"),
            ("Diameter difference q", "2.3 mm", "Synthetic"),
            ("Wall thickness", "12.700 mm", "Synthetic"),
            ("Profile angles", "0, 45, 90, 135, 180, 270 and −90°", "Synthetic"),
            ("Summary grid", "0 to 360° in 15° steps; axis offset 0.001 m", "Synthetic"),
            ("Roundness policy", "fraction 0.015; cap 0.0035 m, then 0.01 m", "Synthetic, not a code value"),
            ("Router, diameter route", "nominal 323.85 mm, max 325.0 mm, min 322.7 mm, allowable 0.03", "Synthetic workflow example"),
            ("Router, fraction route", "nominal_OD: 323.85, max_OD: null, min_OD: null, ovality_fraction: 0.01", "Synthetic CLI input in mm, default allowable"),
        ], "Table 3.1. Synthetic inputs."),
        "<p>[W] O = (D_max − D_min)/D_nom; with a fraction O instead, D_max = D (1 + O/2) and D_min = D (1 − O/2). The verdict is O ≤ allowable (<code>within_limit</code>); the allowable defaults to 0.03. [P] S = (q/D)/2 and r(θ) = D/2 (1 + S cos 2θ), so r − D/2 = (q/4) cos 2θ; x = r cos θ, y = r sin θ. The summary takes max(x) and max(y) over the samples, the area proxy π max(x) max(y), the reference circle π (D/2)² and the diameter difference 2 (max Δr − min Δr). The enclosed area of the harmonic curve is π (D/2)² (1 + S²/2), which the code does not return. The allowance is D f and min(D f, cap), both from the caller.</p>",
        "<p>[H1] D = 12.75 × 0.0254 = 0.32385 m; q = 0.0023 m; q/D = 0.0023/0.32385 = 0.007102053; D/t = 0.32385/0.0127 = 25.500.</p>"
        "<p>[H2] q/4 = 0.000575 m and D/2 = 0.161925 m. At 0° and 180°: r = 0.162500 m; at 45° and 135°: cos 90° = 0, r = 0.161925 m; at 90°, 270° and −90°: r = 0.161350 m. At 0°, x = 0.162500 m and y = 0.</p>"
        "<p>[H3] On the 15° grid max(x) = 0.162500 m at 0°. y = (R + a) s − 2 a s³ with s = sin θ, R = 0.161925 m and a = 0.000575 m; dy/ds = R + a − 6 a s² &gt; 0 for s ≤ 1 because R &gt; 5a, so max(y) = R − a = 0.161350 m at 90°. Area proxy π × 0.1625 × 0.16135 = π (R² − a²) = 0.082370596 m²; circle π × 0.161925² = 0.082371635 m²; the enclosed area π R² (1 + S²/2) = 0.082372154 m² is larger than both, so the proxy is 1.891e-5 relative below the enclosed area. Diameter difference 2 (0.000575 + 0.000575) = 0.0023 m = q. Offset axes 0.163500 and 0.162350 m.</p>"
        "<p>[H4] D f = 0.32385 × 0.015 = 0.00485775 m; min(0.00485775, 0.0035) = 0.0035 m; with a 0.01 m cap the relative value 0.00485775 m governs.</p>"
        "<p>[H5] Diameter route: (325.0 − 322.7)/323.85 = 0.007102053, 0.710 %, ≤ 0.03 so it passes. Fraction route: 323.85 × 1.005 = 325.46925 mm and 323.85 × 0.995 = 322.23075 mm.</p>",
        "<p>The report test [Q] compares the delivered results and a fresh run with H1 to H5 at relative 1e-12. A negative control regenerates a consistent report with a wrong ovality and requires the hand checks to fail. Two clean builds must give identical bytes, and every manifest digest is read back. Fix F1 has its own tests [T], which fail on the reviewed revision (13 failed, 1 passed).</p>",
        "<p>Every cell is formatted from the canonical results; values carry 13 significant digits in <a href=\"results.json\">results.json</a>.</p>"
        + kit.table(["Quantity", "Value", "Unit", "Source"], numbers, "Table 7.1. Numbers in this report with their sources (section 10)."),
        "<p>F1 (corrected). <code>router</code> read every number through <code>float()</code> with only a sign check, so NaN passed every <code>&lt;= 0</code> test: a NaN nominal diameter or allowable, an infinite maximum diameter, <code>True</code> as a 1 mm diameter and a fraction of 2 (minimum diameter 0) all wrote a CSV row and a verdict. The router now rejects each invalid input on the selected route before writing a file [T]. Two supplied diameters take precedence. The CLI defaults for both extremes are now null so a fraction of 0.06 alone gives 6% and fails against 3%.</p>"
        "<p>F2 (open). The router applies a default allowable of 0.03 when none is given. No source for the value is named in the module, while <code>harmonic_profile</code> states that no acceptance defaults are supplied. A change of the default alters verdicts and needs an owner decision and a cited code value.</p>"
        "<p>F3 (open). The diameter route does not check that D_min ≤ D_nom ≤ D_max; diameters 330 and 329 mm on a 323.85 mm nominal give O = 1/323.85 = 0.00309 and pass. Whether such inputs are an error or a valid measurement basis is not established.</p>"
        "<p>F4 (open). The workflow docstring names the DNV-OS-F101 ovality parameter O0 = (D_max − D_min)/D; the edition and clause are not stated, and <code>harmonic_profile</code> records the API 5L 44th edition locator only as named by the source workbook. Neither is checked here against the code text.</p>"
        "<p>NOT_EVALUATED: API 5L and DNV-OS-F101 out-of-roundness limits, collapse and combined-load effects of ovality, wall stresses, FE solutions, sampled-maximum convergence on other grids and physical validation.</p>",
        "<p>The cited out-of-roundness limit should be read from the code editions before F2 is resolved; the default allowable should then carry its source or be removed. A diameter-ordering check (F3) should follow an owner decision on the measurement basis.</p>",
        f"<ul><li>[W] {kit.source_link(PACKAGE + '/workflow.py')}: engine router, both routes and the verdict.</li>"
        f"<li>[P] {kit.source_link(PACKAGE + '/harmonic_profile.py')}: harmonic profile, summary, allowance and D/t.</li>"
        f"<li>[A] {kit.source_link(PACKAGE + '/docs/agent-pack.md')}: module knowledge pack.</li>"
        f"<li>[T] {kit.source_link('tests/structural/ovality/test_workflow_input_checks_8002.py')}: tests of fix F1.</li>"
        f"<li>[Q] {kit.source_link(SPEC.report_test)}: hand checks, negative control, links and byte rebuild.</li>"
        "<li>[H1] to [H5]: hand calculations in section 5.</li></ul>",
    ]


def build(scratch, output_dir):
    """Write the five deliverables."""
    data = calculate(scratch)
    kit.build(SPEC, data, sections(data), output_dir)


if __name__ == "__main__":
    kit.main(build, __doc__)
