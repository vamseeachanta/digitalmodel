# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the structural_analysis beams and sections module report (#3311) from committed code.

Both --scratch (outside the checkout) and --output-dir must be explicit.
Only public package functions run; no licensed solver is used.
"""
import json
from pathlib import Path
import sys

sys.path.insert(0, str(Path(__file__).resolve().parent))
import module_report_kit as kit  # noqa: E402

PACKAGE = "src/digitalmodel/structural/structural_analysis"
ISSUES = "https://github.com/vamseeachanta/digitalmodel/issues/"

SPEC = kit.ReportSpec(
    slug="structural_analysis_beams",
    title="Structural analysis beam cases and sections module analysis",
    subtitle="Elastic single-span cases, three-moment continuous beams, pinned portals and built-up section properties",
    package=PACKAGE,
    reviewed_revision="a20e243e5b766a138cfeca96ee4bec262eefd655",
    builder="scripts/reports/build_structural_analysis_beams_module_report.py",
    report_test="tests/reporting/test_structural_analysis_beams_module_report.py",
    sources=[f"{PACKAGE}/beam_cases.py", f"{PACKAGE}/beam_sections.py",
             "tests/structural/structural_analysis/test_beam_bool_refusal_3311.py"],
    changes=[{"revision": "A", "date": "2026-12-29", "change":
              "Initial module report for #3311 scope item 3 (routes without a module-report review): "
              "API inventory of beam_cases and beam_sections, six beam cases and four sections worked "
              "by hand, fix F1 (booleans refused as lengths, rigidities, loads and dimensions), "
              "open finding F2 (plate overlap checked against the bounding box)."},
             {"revision": "B", "date": "2026-12-30", "change":
              "Close F2. Require contact with the top element and validate beam and section "
              "inputs before arithmetic. Keep the reviewed baseline and bind the current sources separately."}],
    readme_intro=("inventories the elastic beam-case and section-property API of\n"
                  "`src/digitalmodel/structural/structural_analysis` (`beam_cases`, `beam_sections`),\n"
                  "works six synthetic beam cases and four sections against closed-form hand\n"
                  "calculations, records F1 (booleans refused) and F2 (detached plate refused).\n"
                  "The reviewed revision is the baseline for revision A. The manifest lists\n"
                  "current digests under `sources` and baseline digests under `reviewed_sources`.\n"
                  "Design-code checks are `NOT_EVALUATED`; the buckling report is in\n"
                  "`../structural_analysis_buckling/`."),
)

# Revision A at SPEC.reviewed_revision, independent of the build checkout.
REVIEWED_SOURCES = {
    "src/digitalmodel/structural/structural_analysis/beam_cases.py": "4e4f0a6cba5568b70a49a16e1e2182b9af2dfe1871331a75bccf7ab2d4130ee6",
    "src/digitalmodel/structural/structural_analysis/beam_sections.py": "48390d9c7e5580f80cde2d6d4b15d073648ce2a6619030cde4da3baf324adc9c",
    "tests/structural/structural_analysis/test_beam_bool_refusal_3311.py": "33bf279f0ca9c4d55857737038194541655b3ead0b42d1dbcf53fb0605ff3489"
}

# Synthetic inputs: kN and m for beams, mm for sections.
INPUTS = {
    "beam": {"L_m": 6.0, "EI_kNm2": 36000.0, "w_kN_per_m": 12.0, "P_kN": 10.0},
    "portal": {"h_m": 4.0, "EI_column_kNm2": 24000.0},
    "tee_mm": {"width": 200.0, "depth": 300.0, "web": 10.0, "flange": 20.0},
    "plate_mm": {"spacing": 600.0, "thickness": 12.0, "width_ratio": 40.0},
    "angle_mm": {"width": 100.0, "depth": 150.0, "thickness": 10.0},
    "tube_mm": {"diameter": 323.9, "wall": 12.7},
    "f2_plate_mm": {"spacing": 50.0, "thickness": 12.0, "offset": 70.0},
}


def calculate(scratch):
    """Run the public functions on the synthetic inputs."""
    kit.check_scratch(scratch)
    from digitalmodel.structural.structural_analysis.beam_cases import (
        LineLoad, Span, beam_case, continuous_beam, portal_frame,
    )
    from digitalmodel.structural.structural_analysis.beam_sections import angle, tee, tube

    b = INPUTS["beam"]
    L, EI, w, P = b["L_m"], b["EI_kNm2"], b["w_kN_per_m"], b["P_kN"]
    simple = beam_case("simple.uniform", L, EI, w)
    fixed = beam_case("fixed.uniform", L, EI, w)
    propped = beam_case("propped.uniform", L, EI, w)
    cantilever = beam_case("cantilever.tip", L, EI, P)
    uniform = Span(L, EI, (LineLoad(0, L, w, w),))
    two = continuous_beam([uniform, uniform])
    p = INPUTS["portal"]
    portal = portal_frame(uniform, p["h_m"], p["EI_column_kNm2"])

    t = INPUTS["tee_mm"]
    section = tee(t["width"], t["depth"], t["web"], t["flange"])
    pl = INPUTS["plate_mm"]
    composite = section.with_plate(pl["spacing"], pl["thickness"], width_ratio=pl["width_ratio"])
    a = INPUTS["angle_mm"]
    leg = angle(a["width"], a["depth"], a["thickness"])
    tb = INPUTS["tube_mm"]
    pipe = tube(tb["diameter"], tb["wall"])
    f2 = INPUTS["f2_plate_mm"]
    try:
        section.with_plate(f2["spacing"], f2["thickness"], offset=f2["offset"])
    except ValueError as exc:
        if "overlap" not in str(exc):
            raise
    else:
        raise ValueError("F2 detached plate was accepted")

    refused = []
    for label, probe in (("Span length True", lambda: Span(True, 1.0)),
                         ("beam_case magnitude True", lambda: beam_case("simple.center", L, EI, True)),
                         ("tee width True", lambda: tee(True, 300.0, 0.5, 20.0))):
        try:
            probe()
        except TypeError:
            refused.append(label)
    return kit.canonical({
        "inputs": INPUTS,
        "simple_reactions_kN": list(simple.reactions),
        "simple_mid_moment_kNm": simple.at(L / 2).moment,
        "simple_mid_deflection_m": simple.at(L / 2).deflection,
        "simple_end_slope_rad": simple.at(0).slope,
        "fixed_end_moments_kNm": list(fixed.end_moments),
        "fixed_mid_moment_kNm": fixed.at(L / 2).moment,
        "fixed_mid_deflection_m": fixed.at(L / 2).deflection,
        "propped_reactions_kN": list(propped.reactions),
        "propped_fixed_moment_kNm": propped.end_moments[0],
        "cantilever_root_moment_kNm": cantilever.end_moments[0],
        "cantilever_tip_deflection_m": cantilever.at(L).deflection,
        "cantilever_tip_slope_rad": cantilever.at(L).slope,
        "continuous_reactions_kN": list(two.reactions),
        "continuous_support_moment_kNm": two.spans[0].end_moments[1],
        "portal_knee_moment_kNm": portal.beam.end_moments[0],
        "portal_thrust_kN": portal.horizontal,
        "portal_mid_moment_kNm": portal.beam.at(L / 2).moment,
        "tee_area_mm2": section.area,
        "tee_centroid_mm": section.y,
        "tee_ix_mm4": section.ix,
        "tee_s_top_mm3": section.s_top,
        "composite_area_mm2": composite.area,
        "composite_centroid_mm": composite.y,
        "composite_ix_mm4": composite.ix,
        "angle_x_mm": leg.x,
        "angle_y_mm": leg.y,
        "angle_ix_mm4": leg.ix,
        "angle_iy_mm4": leg.iy,
        "angle_ixy_mm4": leg.ixy,
        "tube_area_mm2": pipe.area,
        "tube_ix_mm4": pipe.ix,
        "f2_detached_plate_refused": True,
        "f1_refused": refused,
    })


def sections(data):
    """Render finite worked results, complete reaction arrays and confirmed refusals."""
    from digitalmodel.common.validate import finite, finite_values, positive

    if not isinstance(data, dict) or data.get("f2_detached_plate_refused") is not True:
        raise ValueError("F2 requires refusal of the detached plate")
    try:
        for key in ("simple_mid_moment_kNm", "simple_mid_deflection_m", "fixed_mid_moment_kNm",
                    "fixed_mid_deflection_m", "cantilever_tip_deflection_m", "portal_thrust_kN",
                    "tee_area_mm2", "tee_centroid_mm", "tee_ix_mm4", "composite_ix_mm4", "tube_ix_mm4"):
            positive(key, data.get(key))
        for key in ("propped_fixed_moment_kNm", "continuous_support_moment_kNm",
                    "portal_knee_moment_kNm", "angle_ixy_mm4"):
            finite(key, data.get(key))
        for key, count in (("fixed_end_moments_kNm", 2), ("propped_reactions_kN", 2),
                           ("continuous_reactions_kN", 3)):
            if finite_values(key, data.get(key)).shape != (count,):
                raise ValueError(f"{key} requires {count} readings")
    except TypeError as exc:
        raise ValueError(str(exc)) from exc
    if data.get("f1_refused") != ["Span length True", "beam_case magnitude True", "tee width True"]:
        raise ValueError("f1_refused must list the three refused boolean probes")
    d = data
    numbers = kit.number_rows([
        ("Simple span: midspan moment", d["simple_mid_moment_kNm"], "kN·m", "[BC, H1]"),
        ("Simple span: midspan deflection", d["simple_mid_deflection_m"] * 1000, "mm", "[BC, H1]"),
        ("Fixed-fixed: end moment", d["fixed_end_moments_kNm"][0], "kN·m", "[BC, H2]"),
        ("Fixed-fixed: midspan moment", d["fixed_mid_moment_kNm"], "kN·m", "[BC, H2]"),
        ("Fixed-fixed: midspan deflection", d["fixed_mid_deflection_m"] * 1000, "mm", "[BC, H2]"),
        ("Propped: fixed-end reaction", d["propped_reactions_kN"][0], "kN", "[BC, H3]"),
        ("Propped: fixed-end moment", d["propped_fixed_moment_kNm"], "kN·m", "[BC, H3]"),
        ("Cantilever: tip deflection", d["cantilever_tip_deflection_m"] * 1000, "mm", "[BC, H4]"),
        ("Two spans: interior reaction", d["continuous_reactions_kN"][1], "kN", "[BC, H5]"),
        ("Two spans: support moment", d["continuous_support_moment_kNm"], "kN·m", "[BC, H5]"),
        ("Portal: knee moment", d["portal_knee_moment_kNm"], "kN·m", "[BC, H6]"),
        ("Portal: horizontal thrust", d["portal_thrust_kN"], "kN", "[BC, H6]"),
        ("Tee: centroid above base", d["tee_centroid_mm"], "mm", "[BS, H7]"),
        ("Tee: I_x", d["tee_ix_mm4"] / 1e6, "10⁶ mm⁴", "[BS, H7]"),
        ("Tee with plate: I_x", d["composite_ix_mm4"] / 1e6, "10⁶ mm⁴", "[BS, H8]"),
        ("Angle: I_xy", d["angle_ixy_mm4"] / 1e6, "10⁶ mm⁴", "[BS, H9]"),
        ("Tube: I", d["tube_ix_mm4"] / 1e6, "10⁶ mm⁴", "[BS, H10]"),
    ])
    inventory = kit.inventory(PACKAGE, [
        ("beam_cases", "span m, EI kN·m², loads kN, kN/m, kN·m (any consistent units) → reactions, shear, moment, slope, deflection"),
        ("beam_sections", "dimensions mm (any consistent length) → area, centroid, I_x, I_y, I_xy, section moduli, radii of gyration"),
    ])
    issue = f'<a href="{ISSUES}3311">#3311</a>'
    return [
        f"<p>The beam-case and section functions of <code>structural/structural_analysis</code> reproduce closed-form hand values for six synthetic beam cases and four sections at relative tolerance 1e-12: simple-span midspan moment {d['simple_mid_moment_kNm']:.3f} kN·m [H1], fixed-end moment {d['fixed_end_moments_kNm'][0]:.3f} kN·m [H2], two-span support moment {d['continuous_support_moment_kNm']:.3f} kN·m [H5], pinned-portal knee moment {d['portal_knee_moment_kNm']:.3f} kN·m by virtual work [H6] and tee I_x {d['tee_ix_mm4'] / 1e6:.3f} × 10⁶ mm⁴ [H7]. Fix F1: a boolean passed the finite-and-positive checks as 1 or 0 and is now refused. Fix F2 requires positive overlap with the top element. Design-code checks are NOT_EVALUATED.</p>",
        f"<p>Reviewed baseline for revision A is <code>{SPEC.reviewed_revision}</code>. Revision B uses the current beam and section files recorded in the manifest. This report covers scope item 3 of {issue} for two of the routes that had tests but no module-report review: <code>beam_cases</code> (single spans, continuous beams, portals) and <code>beam_sections</code> (rectangles combined by the parallel-axis theorem). The panel, grillage, girder, bulkhead, SCF and metal-loss routes remain without a module-report review. The base stress, buckling and capacity modules are in the <a href=\"../structural_analysis_buckling/index.html\">buckling report</a>.</p>{inventory}",
        "<p>All inputs are synthetic.</p>"
        + kit.table(["Input", "Value and units", "Basis"], [
            ("Beam", "L 6 m, EI 36 000 kN·m², uniform w 12 kN/m, tip load P 10 kN", "Synthetic"),
            ("Portal", "beam as above, column height 4 m, column EI 24 000 kN·m², pinned bases", "Synthetic"),
            ("Tee", "width 200 mm, depth 300 mm, web 10.000 mm, flange 20.000 mm (flange at bottom)", "Synthetic"),
            ("Attached plate", "spacing 600 mm, thickness 12.000 mm, width capped at 40 t = 480 mm", "Synthetic"),
            ("Angle", "legs 100 mm (x) and 150 mm (y), thickness 10.000 mm", "Synthetic"),
            ("Tube", "outside diameter 323.9 mm, wall 12.700 mm", "Synthetic"),
        ], "Table 3.1. Synthetic inputs."),
        "<p>[BC] Euler-Bernoulli bending, small rotations, constant EI per span; loads and deflections positive down, moments sagging positive. Single spans integrate the load four times and fix the constants from the support conditions; fixed and propped ends follow from the linear end-moment diagram that cancels the simple-span end rotations. Continuous beams use Clapeyron's three-moment equation; the pinned portal sets the knee moment from equal horizontal knee movement. [BS] Each rectangle contributes b h³/12 about its centroid plus A d² (parallel-axis theorem); the product integral adds A d_x d_y. The tube uses π(D⁴ − d⁴)/64.</p>",
        "<p>[H1] Simple span: R = wL/2 = 36 kN each; M = wL²/8 = 12 × 36/8 = 54 kN·m; δ = 5wL⁴/(384 EI) = 5 × 12 × 1296/(384 × 36 000) = 5.625 mm; end slope wL³/(24 EI) = 0.003 rad.</p>"
        "<p>[H2] Fixed-fixed: M_end = −wL²/12 = −36 kN·m; M_mid = wL²/24 = 18 kN·m; δ = wL⁴/(384 EI) = 1.125 mm.</p>"
        "<p>[H3] Propped (fixed left): R_fixed = 5wL/8 = 45 kN, R_prop = 3wL/8 = 27 kN; M_fixed = −wL²/8 = −54 kN·m.</p>"
        "<p>[H4] Cantilever tip load: M_root = −PL = −60 kN·m; δ = PL³/(3 EI) = 10 × 216/108 000 = 20 mm; θ = PL²/(2 EI) = 0.005 rad.</p>"
        "<p>[H5] Two equal spans, both loaded: three-moment equation 2M(L + L) = −wL³/4 − wL³/4 gives M = −wL²/8 = −54 kN·m; reactions 3wL/8 = 27, 10wL/8 = 90 and 27 kN (sum 144 kN = 2wL).</p>"
        "<p>[H6] Pinned portal by virtual work with the thrust H as redundant: δ₁₀ = −h ∫M₀ dx/EI_b = −h wL³/(12 EI_b); δ₁₁ = 2h³/(3 EI_c) + h²L/EI_b. H = −δ₁₀/δ₁₁ = 0.006/(5/18 000)/4 = 5.4 kN; knee moment −Hh = −21.6 kN·m; beam midspan 54 − 21.6 = 32.4 kN·m.</p>"
        "<p>[H7] Tee: flange 4000 mm² at y 10 mm, web 2800 mm² at y 160 mm; A = 6800 mm², ȳ = 488 000/6800 = 71.765 mm. I_x = 133 333 + 4000 × 61.765² + 18 293 333 + 2800 × 88.235² = 55.485 × 10⁶ mm⁴; S_top = I_x/(300 − ȳ) = 243.107 × 10³ mm³.</p>"
        "<p>[H8] Plate width min(600, 40 × 12) = 480 mm, area 5760 mm² at y 306 mm; A = 12 560 mm², ȳ = 179.185 mm. I_x = I_tee + 6800 × 107.420² + 480 × 12³/12 + 5760 × 126.815² = 226.653 × 10⁶ mm⁴.</p>"
        "<p>[H9] Angle: horizontal leg 100 × 10 at (50, 5), vertical leg 10 × 140 at (5, 80); A = 2400 mm²; x̄ = 23.750 mm, ȳ = 48.750 mm. I_xy = 1000 × 26.250 × (−43.750) + 1400 × (−18.750) × 31.250 = −1.969 × 10⁶ mm⁴.</p>"
        "<p>[H10] Tube: d = 323.9 − 25.4 = 298.5 mm; I = π(323.9⁴ − 298.5⁴)/64 = 150.558 × 10⁶ mm⁴; A = π(323.9² − 298.5²)/4 = 12 416.3 mm².</p>",
        "<p>The report test [Q] compares the delivered results and a fresh run with H1 to H10 at relative tolerance 1e-12, recomputing each value from the closed forms above, never from builder output. It also checks the beam equilibrium (reaction sum equal to the applied load, a conservation comparator) for every case. A negative control regenerates a consistent report with a wrong knee moment and requires the hand checks to fail. Two clean builds must give identical bytes and every manifest digest is read back. Fix F1 has its own test [F]; 37 of its 38 boolean cases fail on the code before the fix, and a generator of loads is kept (the second reader, #9390).</p>",
        "<p>Every cell is formatted from the canonical results; values carry 13 significant digits in <a href=\"results.json\">results.json</a>.</p>"
        + kit.table(["Quantity", "Value", "Unit", "Source"], numbers, "Table 7.1. Numbers in this report with their sources (section 10)."),
        "<p>F1 (corrected). <code>Span</code>, its loads, <code>Beam.at</code>, <code>portal_frame</code>, <code>Portal.column</code> and every section builder accepted <code>True</code> or <code>numpy.bool_</code> as 1 and <code>False</code> as 0: <code>Span(True, 1.0)</code> built a 1 m span and <code>beam_case(\"simple.center\", 6, 36000, True)</code> solved a 1 kN load. They now raise <code>TypeError</code>. Numeric results are unchanged.</p>"
        "<p>F2 (corrected). A 50 mm plate offset 70 mm on this tee starts at (200 − 50)/2 + 70 = 145 mm and ends at 195 mm. The top web runs from (200 − 10)/2 = 95 mm to 105 mm. The 40 mm gap rules out composite action. <code>Section.with_plate</code> rejects this placement and any placement with zero contact width.</p>"
        "<p>NOT_EVALUATED: any design-code check (allowable stress, effective breadth rules for the plate width ratio, shear lag), shear deformation, axial shortening in the portal, lateral-torsional and local buckling of the sections, fillets and welds, and physical validation.</p>",
        "<p>Continual improvement</p><p>The remaining routes of scope item 3 (panel, grillage, girder, bulkhead, SCF and metal-loss) should each receive the same review.</p>",
        f"<ul><li>[BC] {kit.source_link(PACKAGE + '/beam_cases.py')}: beam cases; its docstrings cite AISC (1989) Beam Diagrams and Formulas case 1, Blodgett (1966) §§2.4-2.5, Griffel (1970) cases 1-14 and 71-73, and Clapeyron (1857). Those publications were not opened for this review; H1 to H6 are derived from beam theory and virtual work, independent of them.</li>"
        f"<li>[BS] {kit.source_link(PACKAGE + '/beam_sections.py')}: section properties; its docstring cites Blodgett (1966) §2.2 (not opened for this review); H7 to H10 use the parallel-axis theorem.</li>"
        f"<li>[F] {kit.source_link('tests/structural/structural_analysis/test_beam_bool_refusal_3311.py')}: tests of fix F1.</li>"
        f"<li>[Q] {kit.source_link(SPEC.report_test)}: hand checks, equilibrium, negative control, links and byte rebuild.</li>"
        "<li>[H1] to [H10]: hand calculations in section 5.</li></ul>"
        "<p>The existing tests <code>tests/structural/structural_analysis/test_beam_cases.py</code> and "
        "<code>tests/structural/test_pynite_matched_cases.py</code> compare the beam cases with tabulated "
        "values and with the PyNite frame solver; they were not changed.</p>",
    ]


def build(scratch, output_dir):
    """Write the five deliverables."""
    data = calculate(scratch)
    kit.build(SPEC, data, sections(data), output_dir)
    path = Path(output_dir) / "manifest.json"
    manifest = json.loads(path.read_text(encoding="utf-8"))
    manifest["reviewed_sources"] = REVIEWED_SOURCES
    manifest["changed_since_review"] = sorted(
        name for name, digest in REVIEWED_SOURCES.items() if manifest["sources"][name] != digest
    )
    path.write_text(kit.json_text(manifest), encoding="utf-8", newline="\n")


if __name__ == "__main__":
    kit.main(build, __doc__)
