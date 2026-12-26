# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the marine_ops/marine_engineering module report (#7849) from committed code.

Both --scratch (outside the checkout) and --output-dir must be explicit.
Only public package functions run; no licensed solver is used.
"""
from pathlib import Path
import sys

sys.path.insert(0, str(Path(__file__).resolve().parent))
import module_report_kit as kit  # noqa: E402

PACKAGE = "src/digitalmodel/marine_ops/marine_engineering"
SCREEN = "mooring_analysis/spread_mooring_screen"
CATENARY = "src/digitalmodel/marine_ops/marine_analysis/catenary/multi_segment.py"
SPEC = kit.ReportSpec(
    slug="marine_engineering",
    title="Marine engineering module analysis",
    subtitle="Spread-mooring screen: quasi-static offset and line tensions, intact and one line lost",
    package=PACKAGE,
    reviewed_revision="3dc49777a993006d3483b1f0ce1841bc8d2a2d2f",
    builder="scripts/reports/build_marine_engineering_module_report.py",
    report_test="tests/reporting/test_marine_engineering_module_report.py",
    sources=[f"{PACKAGE}/__init__.py", f"{PACKAGE}/mooring_analysis/__init__.py", f"{PACKAGE}/{SCREEN}.py",
             CATENARY, "tests/marine_ops/marine_engineering/test_spread_mooring_screen.py",
             "tests/marine_ops/marine_engineering/test_spread_independent.py",
             "tests/marine_ops/marine_engineering/test_spread_pattern_check_7849.py"],
    changes=[{"revision": "A", "date": "2026-12-25", "change":
              "Initial module report for #7849: API inventory of the spread-mooring screen, a synthetic "
              "four-line chain spread worked by hand (intact and the windward line lost), open findings "
              "F1 (no check that the offset stays inside the anchor pattern) and F2 (other sub-packages "
              "outside the report)."},
             {"revision": "B", "date": "2026-12-25", "change":
              "F1 fixed: the screen reports the zero-offset pretension resultant (pattern_check) and, per "
              "case, the lines whose fairlead has passed its anchor, each with a warning. No reported value "
              "for the balanced spread changes. F2 stays open."},
             {"revision": "C", "date": "2026-12-25", "change":
              "Rebinds the reviewed source revision to main commit 3dc49777 (the merge of #7952), which "
              "holds the bound bytes. Revision B named a21ee9dc, where the spread-mooring screen still had "
              "its revision A bytes. No reported value changes. F2 stays open."}],
    readme_intro=("inventories the spread-mooring screen of\n"
                  "`src/digitalmodel/marine_ops/marine_engineering` (quasi-static offset and line\n"
                  "tensions, intact and one line lost), works a synthetic four-line chain spread\n"
                  "against an independent closed-form catenary, records F1 (fixed in revision B)\n"
                  "and open finding F2.\n"
                  "The other sub-packages are outside this revision. Code conformance and dynamic\n"
                  "response are `NOT_EVALUATED`."),
)
DEPTH, LENGTH, W, R, PRE, LOAD = 200.0, 1000.0, 1500.0, 30.0, 1.0e6, 4.0e5


def stable(value, digits=9):
    """Round iterative-solver output so a rebuild is byte-identical across platforms."""
    if isinstance(value, bool) or not isinstance(value, float):
        return value
    return float(f"{value:.{digits}g}")


def spread(azimuths=(0.0, 90.0, 180.0, 270.0)):
    """Four 1000 m chain lines, near-inextensible, 4.0e5 N along +x."""
    import math

    lines = [{"name": f"L{i + 1}",
              "fairlead": [R * math.cos(math.radians(az)), R * math.sin(math.radians(az)), -10.0],
              "segments": [{"name": "chain", "length": LENGTH, "weight_per_length": W, "ea": 1e15,
                            "mbl": 8.0e6}],
              "pretension": PRE} for i, az in enumerate(azimuths)]
    return {"water_depth": DEPTH, "lines": lines, "load": {"magnitude": LOAD, "heading_deg": 0.0}}


def calculate(scratch):
    """Run the public screen on the synthetic spread."""
    kit.check_scratch(scratch)
    import math

    from digitalmodel.marine_ops.marine_engineering.mooring_analysis.spread_mooring_screen import screen

    zero = spread()
    zero["load"]["magnitude"] = 0.0
    base = screen(spread())
    intact = base["intact"]
    lines = {row["line"]: row for row in intact["lines"]}
    residual = [LOAD, 0.0]
    for name, (ax, ay) in base["anchors"].items():
        index = int(name[1:]) - 1
        az = math.radians((0.0, 90.0, 180.0, 270.0)[index])
        fx = R * math.cos(az) + intact["offset_x_m"]
        fy = R * math.sin(az) + intact["offset_y_m"]
        span = math.hypot(ax - fx, ay - fy)
        h = lines[name]["horizontal_tension_N"]
        residual[0] += h * (ax - fx) / span
        residual[1] += h * (ay - fy) / span
    lost = next(c for c in base["line_removed"] if c["removed_line"] == "L3")
    one_sided = screen(spread((0.0, 10.0, 20.0, 30.0)))
    out = {
        "zero_load_horizontal_tension_N": [r["horizontal_tension_N"] for r in screen(zero)["intact"]["lines"]],
        "anchor_radius_m": math.hypot(*base["anchors"]["L1"]),
        "intact": {
            "offset_x_m": intact["offset_x_m"],
            "offset_y_m": intact["offset_y_m"],
            "L3_fairlead_tension_N": lines["L3"]["fairlead_tension_N"],
            "min_safety_factor": intact["min_safety_factor"],
            "governing_line": intact["governing_line"],
            "stiffness_along_load_N_per_m": base["intact_stiffness_along_load_N_per_m"],
            "lines": [{"line": r["line"], "T": r["fairlead_tension_N"], "H": r["horizontal_tension_N"],
                       "grounded": r["grounded_length_m"]} for r in intact["lines"]],
        },
        "force_polygon_residual_N": math.hypot(*residual),
        "worst_line_to_lose": base["worst_line_to_lose"],
        "worst_case_min_safety_factor": base["worst_case_min_safety_factor"],
        "l3_removed_offset_x_m": lost["offset_x_m"],
        "l3_removed_L1_slack": next(r["slack"] for r in lost["lines"] if r["line"] == "L1"),
        "f1_one_sided_offset_m": one_sided["intact"]["offset_m"],
        "f1_one_sided_anchor_radius_m": max(math.hypot(*a) for a in one_sided["anchors"].values()),
        "f1_one_sided_min_safety_factor": one_sided["intact"]["min_safety_factor"],
        "f1_one_sided_zero_load_residual_N": one_sided["pattern_check"]["zero_load_residual_N"],
        "f1_one_sided_balanced": one_sided["pattern_check"]["balanced"],
        "f1_one_sided_intact_lines_past_anchor": one_sided["intact"]["lines_past_anchor"],
        "f1_one_sided_warning_count": len(one_sided["warnings"]),
        "balanced_warnings": base["warnings"],
        "balanced_zero_load_residual_N": round(base["pattern_check"]["zero_load_residual_N"], 3) + 0.0,
    }

    def walk(value):
        if isinstance(value, dict):
            return {k: walk(v) for k, v in value.items()}
        if isinstance(value, list):
            return [walk(v) for v in value]
        return stable(value)

    out = walk(out)
    # The polygon closes to solver round-off (about 1e-9 N); keep it to 0.001 N.
    out["force_polygon_residual_N"] = round(out["force_polygon_residual_N"], 3) + 0.0
    return kit.canonical({"inputs": spread(), **out})


def sections(data):
    """The ten section bodies."""
    i = data["intact"]
    x0 = data["anchor_radius_m"] - R
    numbers = kit.number_rows([
        ("Horizontal tension at zero load, each line", data["zero_load_horizontal_tension_N"][0], "N", "[M, H1]"),
        ("Anchor radius from the platform centre", data["anchor_radius_m"], "m", "[M, H1]"),
        ("Intact offset along the load", i["offset_x_m"], "m", "[S, H2]"),
        ("Intact fairlead tension, line L3", i["L3_fairlead_tension_N"], "N", "[S, H2]"),
        ("Intact smallest safety factor (MBL/T)", i["min_safety_factor"], "dimensionless", "[S, H2]"),
        ("Intact stiffness along the load", i["stiffness_along_load_N_per_m"], "N/m", "[S]"),
        ("Force polygon residual, to 0.001 N", data["force_polygon_residual_N"], "N", "[H3]"),
        ("Offset with L3 lost", data["l3_removed_offset_x_m"], "m", "[S, H4]"),
        ("Smallest safety factor with L3 lost", data["worst_case_min_safety_factor"], "dimensionless", "[S, H4]"),
        ("F1: one-sided spread offset / anchor radius", f"{data['f1_one_sided_offset_m']:.3f} / {data['f1_one_sided_anchor_radius_m']:.3f}", "m", "[F1]"),
        ("F1: one-sided spread zero-offset pretension resultant", data["f1_one_sided_zero_load_residual_N"], "N", "[F1, H5]"),
    ])
    inventory = kit.inventory(PACKAGE, [
        (SCREEN, "water depth (m), lines (fairlead m, segments m, N/m, N), pretension (N), load (N, deg) → offsets (m), tensions (N), safety factors, stiffness (N/m)"),
    ])
    return [
        f"<p>The spread-mooring screen of <code>marine_ops/marine_engineering</code> reproduces an independent closed-form catenary for a synthetic four-line chain spread in 200 m of water. A pretension of 1 000 000 N gives H0 = 715 000 N and anchors at {data['anchor_radius_m']:.3f} m [H1]. A 400 000 N load along +x moves the platform {i['offset_x_m']:.3f} m, and the line anchored on the far side carries {i['L3_fairlead_tension_N']:.0f} N [H2]. The line forces close on the load to within 0.001 N, and every line meets T − H = w h [H3]. Losing that line (L3, found as the worst of the four by the screen) gives a quasi-static offset of {data['l3_removed_offset_x_m']:.3f} m with the opposite line slack and a smallest safety factor of {data['worst_case_min_safety_factor']:.3f} on MBL [H4]. No defect changes a reported value for a balanced spread. F1 is fixed in revision B: a one-sided spread that returns an offset of {data['f1_one_sided_offset_m']:.3f} m, beyond its own {data['f1_one_sided_anchor_radius_m']:.3f} m anchor radius, now carries a zero-offset imbalance of {data['f1_one_sided_zero_load_residual_N']:.3f} N and a passed-anchor warning; the balanced spread carries none. Open finding F2: the other sub-packages are not covered. Code conformance and transient overshoot are NOT_EVALUATED.</p>",
        f"<p>Reviewed source revision: <code>{SPEC.reviewed_revision}</code>. The package holds the spread-mooring screen (the engine of the Deckhand mooring line-loss tool), a CALM buoy fatigue module, OCIMF environmental loading, hydrodynamic coefficient parsing and plotting, an FPSO mooring workflow, a component database and visualisation helpers. This revision covers the spread-mooring screen; its line law, the elastic multi-segment catenary, lives in <code>marine_analysis/catenary</code> and is bound as a source. The other sub-packages are follow-ups (F2).</p>{inventory}",
        "<p>All inputs are synthetic. The chain is near-inextensible (EA 1e15 N) so that the closed-form catenary is an exact comparator.</p>"
        + kit.table(["Input", "Value and units", "Basis"], [
            ("Water depth", "200 m; fairleads at z = −10 m, so rise h = 190 m", "Synthetic"),
            ("Lines", "Four, azimuths 0°, 90°, 180°, 270°, fairleads at radius 30 m", "Synthetic"),
            ("Line make-up", "One chain segment, 1000 m, submerged weight 1500 N/m, EA 1e15 N, MBL 8 000 000 N", "Synthetic"),
            ("Pretension", "1 000 000 N fairlead tension at zero offset", "Synthetic"),
            ("Load", "400 000 N, heading 0° (along +x)", "Synthetic"),
        ], "Table 3.1. Synthetic inputs."),
        "<p>[M] Each line is the elastic multi-segment catenary with a frictionless grounded part: H constant along the line, V rising by w per unit length, T = √(H² + V²). Anchors are placed along each line's azimuth at the span that gives the stated pretension at zero offset. [S] The screen solves surge and sway equilibrium, load + Σ H_i e_i = 0 with e_i the unit vector from fairlead to anchor, by damped Newton with a polish, for the intact system and with each line removed in turn; stiffness is the central difference of the line force. The worst line to lose is the case with the smallest safety factor. Only the quasi-static offset is computed.</p>",
        f"<p>[H1] At touchdown V = 0 and T = H + w h on an inextensible line, so H0 = 1 000 000 − 1500 × 190 = 715 000 N. The span X of a grounded line (Irvine 1981) is X = L − s + a asinh(s/a), with a = H/w and s = √(h² + 2 h a). Solving X(H0) gives X0 = {x0:.3f} m, so the anchor radius is 30 + X0.</p>"
        f"<p>[H2] Under F = 400 000 N along +x, with H(X) from H1, the offset d solves F = H(X0 + d) − H(X0 − d) + 2 H(√(X0² + d²)) d/√(X0² + d²); the last term is the two side lines. The root is d = {i['offset_x_m']:.3f} m, and L3, anchored on −x, carries H(X0 + d) + w h.</p>"
        "<p>[H3] The force polygon Σ H_i e_i + F is rebuilt from the reported anchors, offset and horizontal tensions; for each line T − H = w h and T = √(H² + (w (L − grounded length))²).</p>"
        f"<p>[H4] With L3 removed, L1 slackens once its span falls to L − h = 810 m (H = 0), and the side lines alone hold the load: F + H(X0 − d) = 2 H(√(X0² + d²)) d/√(X0² + d²), root d = {data['l3_removed_offset_x_m']:.3f} m.</p>"
        f"<p>[H5] At zero offset every line of the one-sided spread carries H0 = 715 000 N along its azimuth (0°, 10°, 20°, 30°), so the resultant is H0 × |Σ e_i| = {data['f1_one_sided_zero_load_residual_N']:.3f} N; for the balanced spread the unit vectors cancel and the resultant is {data['balanced_zero_load_residual_N']:.3f} N.</p>",
        "<p>The report test [K] solves H1, H2 and H4 independently of the package with the closed-form catenary and Brent's method, and compares them at relative tolerance 1e-5 (offsets) to 1e-8 (tension); the H3 identities at 1e-6 and 1e-9. A negative control regenerates a consistent report with a wrong intact offset and requires the hand checks to fail. Two clean builds must give identical bytes, and every manifest digest is read back. The module tests [T] add a Gauss-quadrature elastic check of mixed chain-polyester-chain spreads, refusals by input name and clearance to hull points.</p>",
        "<p>Every cell is formatted from the canonical results; solver outputs are rounded to 9 significant digits, so a rebuild is byte-identical across platforms, in <a href=\"results.json\">results.json</a>.</p>"
        + kit.table(["Quantity", "Value", "Unit", "Source"], numbers, "Table 7.1. Numbers in this report with their sources (section 10)."),
        f"<p>F1 (fixed in revision B). Revision A did not check that the pretensioned pattern balances at zero offset or that the solved offset stays inside the anchor pattern. Four lines at azimuths 0°, 10°, 20° and 30° with the same load return an intact offset of {data['f1_one_sided_offset_m']:.3f} m, past the {data['f1_one_sided_anchor_radius_m']:.3f} m anchor radius, with a smallest safety factor of {data['f1_one_sided_min_safety_factor']:.3f}. The screen now returns <code>pattern_check</code> (zero-offset resultant {data['f1_one_sided_zero_load_residual_N']:.3f} N [H5], balanced: {str(data['f1_one_sided_balanced']).lower()}, tolerance 1e-6 of the summed horizontal pretension) and, per case, <code>lines_past_anchor</code> (intact: {', '.join(data['f1_one_sided_intact_lines_past_anchor'])}), with {data['f1_one_sided_warning_count']} warnings in <code>warnings</code>. The values are still returned, not refused. The balanced spread of section 3 has no warning. The test <code>test_spread_pattern_check_7849.py</code> fails on revision A with <code>KeyError: 'pattern_check'</code>.</p>"
        "<p>F2 (open). <code>calm_buoy_fatigue</code>, <code>environmental_loading</code> (OCIMF), <code>hydrodynamic_coefficients</code>, the FPSO mooring workflow, <code>component_database</code> and <code>visualization</code> are not reviewed; their results are not established by this report.</p>"
        "<p>Input checks probed and found to hold: a NaN heading and a boolean load are refused by name, a pretension below the hanging-line weight is refused, and a pretension above the line's reach is refused.</p>"
        "<p>NOT_EVALUATED: transient overshoot after a line breaks; yaw, wave-frequency and low-frequency motion; seabed friction; code safety-factor conformance (the screen reports MBL/T only); physical validation.</p>",
        "<p>The next revision should extend the report to the other sub-packages one at a time (F2), starting with <code>calm_buoy_fatigue</code>.</p>",
        f"<ul><li>[S] {kit.source_link(PACKAGE + '/' + SCREEN + '.py')}: spread-mooring screen.</li>"
        f"<li>[M] {kit.source_link(CATENARY)}: elastic multi-segment catenary; Jonkman, NREL/TP-500-41958 (2007), Eqs. 2-38 with C_B = 0, and Irvine, <em>Cable Structures</em> (1981), Sec. 2.2, as cited in the module.</li>"
        f"<li>[T] {kit.source_link('tests/marine_ops/marine_engineering/test_spread_mooring_screen.py')} and {kit.source_link('tests/marine_ops/marine_engineering/test_spread_independent.py')}: module tests.</li>"
        f"<li>[K] {kit.source_link(SPEC.report_test)}: hand checks, negative control, links and byte rebuild.</li>"
        f"<li>[F] {kit.source_link('tests/marine_ops/marine_engineering/test_spread_pattern_check_7849.py')}: F1 pattern-check test.</li>"
        "<li>[H1] to [H5]: hand calculations in section 5. [F1]: finding probe in section 8.</li></ul>",
    ]


def build(scratch, output_dir):
    """Write the five deliverables."""
    data = calculate(scratch)
    kit.build(SPEC, data, sections(data), output_dir)


if __name__ == "__main__":
    kit.main(build, __doc__)
