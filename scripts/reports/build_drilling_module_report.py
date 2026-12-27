# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the well/drilling module report (#7856) from committed code.

Both --scratch (outside the checkout) and --output-dir must be explicit.
Only public package functions run; no licensed solver is used.
"""
from pathlib import Path
import html
import sys

sys.path.insert(0, str(Path(__file__).resolve().parent))
import module_report_kit as kit  # noqa: E402

PACKAGE = "src/digitalmodel/well/drilling"
SPEC = kit.ReportSpec(
    slug="drilling",
    title="Drilling module analysis",
    subtitle="Static maximum anticipated surface pressure (MASP) screens for a vertical well",
    package=PACKAGE,
    reviewed_revision="b36466aa8ee07ef084ae8f84c81bc572328459f9",
    builder="scripts/reports/build_drilling_module_report.py",
    report_test="tests/reporting/test_drilling_module_report.py",
    sources=[f"{PACKAGE}/{name}.py" for name in ("__init__", "masp", "casing_seats")]
            + ["tests/well/drilling/test_masp.py",
               "tests/well/drilling/test_masp_revision_b_7856.py"],
    changes=[{"revision": "A", "date": "2026-12-25", "change":
              "Initial module report for #7856: API inventory of the static MASP screens in "
              "masp; a synthetic deepwater well worked by hand through pore pressure, shut-in "
              "and mudline pressures, the evacuation and shoe cases and the annular volumes; "
              "open findings F1 (shoe case below the mud weight returned unflagged), F2 "
              "(overbalance above the mud weight gives a negative pore pressure) and F3 (the "
              "other eleven modules outside the report)."},
             {"revision": "B", "date": "2026-12-26", "change":
              "Fix F1: MaspScreen.shoe_broken_down flags a shoe-limited case below zero (mud "
              "weight above FG + dFG); the signed value is kept. Fix F2: bottom_hole_pressure, "
              "and every case that uses it, refuses an overbalance dMW_ob of MW or more with "
              "ValueError. F3 stays open."},
             {"revision": "B.1", "date": "2026-12-26", "change":
              "Correct F1 for nonzero dFG. The breakdown flag compares MW with FG. "
              "The signed shoe pressure retains the workbook offset."}],
    readme_intro=("inventories the static MASP screens of\n"
                  "`src/digitalmodel/well/drilling/masp.py` (pore pressure, shut-in and mudline\n"
                  "pressures, partial and full evacuation, the shoe-limited case and annular\n"
                  "volumes), works a synthetic vertical well against hand calculations and records\n"
                  "F1 (fixed in B.1), F2 (fixed in B) and F3 (open). The other modules of the package are outside this\n"
                  "revision. Well-control approval and code conformance are `NOT_EVALUATED`."),
)
INPUTS = {"WD": 5000.0, "TD": 20000.0, "D_shoe": 15000.0, "MW": 14.0, "FG": 16.0,
          "h_i": 500.0, "D_h": 8.5, "D_p": 5.0, "rho_i": 2.0, "rho_sw": 8.6,
          "dMW_ob": 0.5, "dFG": 0.0, "f_hc": 0.33, "P_app": 0.0}


def calculate(scratch):
    """Run the public functions on the synthetic inputs."""
    kit.check_scratch(scratch)
    from dataclasses import asdict

    from digitalmodel.well.drilling.masp import bottom_hole_pressure, masp_screen, masp_shoe

    def refusal(call):
        try:
            call()
        except ValueError as exc:
            return f"ValueError: {exc}"
        return "accepted"

    screen = asdict(masp_screen(**INPUTS))
    screen.pop("basis")
    return kit.canonical({
        "inputs": INPUTS,
        **screen,
        "f1_shoe_fg_below_mw_psi": masp_shoe(INPUTS["D_shoe"], 13.0, INPUTS["MW"]),
        "f1_shoe_broken_down": masp_screen(**{**INPUTS, "FG": 13.0}).shoe_broken_down,
        "f2_overbalance_refusal": refusal(
            lambda: bottom_hole_pressure(10.0, 10000.0, dMW_ob=12.0)),
    })


def _f(value, digits=3):
    return f"{value:,.{digits}f}".replace(",", " ").replace("-", "−")


def sections(data):
    """The ten section bodies."""
    numbers = kit.number_rows([
        ("Pore pressure at TD", data["bottom_hole_psi"], "psi", "[M, H1]"),
        ("Shut-in surface pressure (signed)", data["shut_in_surface_psi"], "psi", "[M, H1]"),
        ("Mudline differential, riser in sea water", data["mudline_differential_psi"], "psi", "[M, H2]"),
        ("Partial evacuation, f_hc 0.33", data["masp_partial_psi"], "psi", "[M, H3]"),
        ("Full evacuation", data["masp_full_psi"], "psi", "[M, H3]"),
        ("Shoe-limited", data["masp_shoe_psi"], "psi", "[M, H3]"),
        ("Governing MASP", data["masp_psi"], "psi", "[M, H3]"),
        ("Influx volume, 500 ft", data["influx_volume_bbl"], "bbl", "[M, H4]"),
        ("Annulus below mudline", data["annulus_below_mudline_bbl"], "bbl", "[M, H4]"),
        ("F1: shoe case at FG 13 ppg", data["f1_shoe_fg_below_mw_psi"], "psi", "[M, section 8]"),
    ])
    inventory = kit.inventory(PACKAGE, [
        ("masp", "TVD ft, densities ppg, diameters in → static MASP cases in psi and annular volumes in bbl; MaspScreen names the governing case"),
    ])
    vol = data["influx_volume_bbl"]
    return [
        f"<p>The static MASP screens of <code>well/drilling/masp.py</code> reproduce independent hand values for a synthetic vertical well in 5000 ft of water: pore pressure {_f(data['bottom_hole_psi'])} psi at 20 000 ft [H1]; a signed shut-in surface pressure of {_f(data['shut_in_surface_psi'])} psi, so the mud column holds the 500 ft influx [H1]; a mudline differential of {_f(data['mudline_differential_psi'])} psi [H2]; and a governing full-evacuation MASP of {_f(data['masp_psi'])} psi against {_f(data['masp_shoe_psi'])} psi at the shoe [H3]. The influx occupies {_f(vol)} bbl [H4]. No defect changes a reported value. Revision B.1 flags static shoe breakdown when MW exceeds FG regardless of the offset (F1). Revision B rejects overbalance at or above MW (F2). F3 is open: the other eleven modules of the package are not covered. Well-control approval is NOT_EVALUATED.</p>",
        f"<p>Reviewed source revision: <code>{SPEC.reviewed_revision}</code>. <code>well/drilling</code> holds twelve modules: casing seats, cementing, dual gradient, dysfunction detection, hydraulics, MASP, pore pressure, rig calculations, ROP models, swab and surge, well-bore design and wellbore stability. This revision covers <code>masp</code>, which takes its 0.052 psi/ft/ppg constant from <code>casing_seats</code>. The rest are follow-ups (F3).</p>{inventory}",
        "<p>All inputs are synthetic and describe no particular well. Densities are typical values, not well data.</p>"
        + kit.table(["Input", "Value and units", "Basis"], [
            ("Depths (TVD from one datum)", "water depth 5000 ft, TD 20 000 ft, shoe 15 000 ft", "Synthetic"),
            ("Mud and formation", "MW 14.0 ppg, overbalance 0.5 ppg, FG 16.0 ppg, FG margin 0 ppg", "Synthetic"),
            ("Influx", "height 500 ft at the bit, 2.0 ppg; evacuated fraction 0.33", "Synthetic"),
            ("Sea water", "8.6 ppg", "Synthetic"),
            ("Geometry", "hole 8.500 in, pipe 5.000 in", "Synthetic"),
            ("Applied surface pressure", "0 psi", "Synthetic"),
        ], "Table 3.1. Synthetic inputs."),
        "<p>[M] Static hydrostatics for a vertical well, g = 0.052 psi/ft/ppg. Pore pressure P_bh = g(MW − dMW_ob)TD. Shut-in with influx height h_i at the bit: P_s = P_bh − g ρ_i h_i − g MW (TD − h_i) + P_app. Mudline differential with the riser displaced to sea water: P_ml = P_bh − g ρ_i h_i − g MW (TD − h_i − WD) − g ρ_sw WD + P_app. Partial evacuation: P_bh − g TD (f_hc ρ_i + (1 − f_hc) MW). Full evacuation: P_bh − g ρ_i TD. Shoe-limited: g D_shoe (FG + dFG − MW). Annular volume: (π/4)(D_h² − D_p²)/144 × L/5.615 bbl. The governing MASP is the largest of the four surface cases, uncapped by the shoe. There is no gas expansion, temperature or circulation term.</p>",
        f"<p>[H1] P_bh = 0.052 × 13.5 × 20 000 = 14 040.000 psi. P_s = 14 040 − 0.052 × 2.0 × 500 − 0.052 × 14.0 × 19 500 = 14 040 − 52 − 14 196 = {_f(data['shut_in_surface_psi'])} psi.</p>"
        f"<p>[H2] P_ml = 14 040 − 52 − 0.052 × 14.0 × 14 500 − 0.052 × 8.6 × 5000 = 14 040 − 52 − 10 556 − 2236 = {_f(data['mudline_differential_psi'])} psi.</p>"
        f"<p>[H3] Partial: 14 040 − 0.052 × 20 000 × (0.33 × 2.0 + 0.67 × 14.0) = 14 040 − 1040 × 10.04 = {_f(data['masp_partial_psi'])} psi. Full: 14 040 − 0.052 × 2.0 × 20 000 = {_f(data['masp_full_psi'])} psi. Shoe: 0.052 × 15 000 × (16.0 − 14.0) = {_f(data['masp_shoe_psi'])} psi. The full-evacuation case governs.</p>"
        f"<p>[H4] (π/4)(8.5² − 5.0²)/144 = 0.785398 × 47.25/144 = 0.257709 ft²; × 500/5.615 = {_f(vol)} bbl; over the 15 000 ft below the mudline, {_f(data['annulus_below_mudline_bbl'])} bbl.</p>",
        "<p>The report test [Q] compares the delivered results and a fresh run with H1 to H4 at relative tolerance 1e-12. A negative control regenerates a consistent report with a wrong full-evacuation MASP and requires the hand checks to fail. Two clean builds must give identical bytes, and every manifest digest is read back. The module tests [T] hold the golden cases of the legacy workbook from issue #7826 and the input refusals.</p>",
        "<p>Every cell is formatted from the canonical results; values carry 13 significant digits in <a href=\"results.json\">results.json</a>.</p>"
        + kit.table(["Quantity", "Value", "Unit", "Source"], numbers, "Table 7.1. Numbers in this report with their sources (section 10)."),
        f"<p>F1 (fixed, revision B.1). <code>masp_shoe</code> returns g D_shoe (FG + dFG − MW) signed: with FG 13 ppg below MW 14 ppg it returns {_f(data['f1_shoe_fg_below_mw_psi'])} psi. A negative value means MW exceeds the adjusted limit FG + dFG. The static breakdown flag <code>MaspScreen.shoe_broken_down</code> tests MW &gt; FG directly ({data['f1_shoe_broken_down']} here) [T]. An offset can reverse the sign of the adjusted pressure without changing the fracture gradient.</p>"
        f"<p>F2 (fixed, revision B). <code>bottom_hole_pressure</code> checked MW and dMW_ob separately, so dMW_ob 12 ppg with MW 10 ppg returned a pore pressure of −1 040.000 psi in revision A. The function, and every case that uses it, now refuses dMW_ob ≥ MW: <code>{html.escape(data['f2_overbalance_refusal'])}</code> [T].</p>"
        "<p>F3 (open). Casing seats, cementing, dual gradient, dysfunction detection, hydraulics, pore pressure, rig calculations, ROP models, swab and surge, well-bore design and wellbore stability are not reviewed here. Their results are not established by this report.</p>"
        "<p>NOT_EVALUATED: gas expansion and migration, temperature and deviation; the influx density and evacuated fraction of a real well (f_hc 0.33 is a legacy workbook choice, not a code value); API Std 53 conformance; well-control approval.</p>",
        "<p>The next revision should extend the report to <code>rig_calcs</code> and <code>casing_seats</code>, one module at a time (F3).</p>",
        f"<ul><li>[M] {kit.source_link(PACKAGE + '/masp.py')}: static MASP screens; the module cites Bourgoyne et al., <em>Applied Drilling Engineering</em>, SPE Textbook vol. 2 (1986), ch. 4, API Std 53 and the IADC <em>Drilling Manual</em>, editions not confirmed.</li>"
        f"<li>[K] {kit.source_link(PACKAGE + '/casing_seats.py')}: the constant PPG_TO_PSI_PER_FT = 0.052.</li>"
        f"<li>[T] {kit.source_link('tests/well/drilling/test_masp.py')}: module tests with the issue #7826 golden cases; {kit.source_link('tests/well/drilling/test_masp_revision_b_7856.py')}: the F1 flag and F2 refusals.</li>"
        f"<li>[Q] {kit.source_link(SPEC.report_test)}: hand checks, negative control, links and byte rebuild.</li>"
        "<li>[H1] to [H4]: hand calculations in section 5.</li></ul>",
    ]


def build(scratch, output_dir):
    """Write the five deliverables."""
    data = calculate(scratch)
    kit.build(SPEC, data, sections(data), output_dir)


if __name__ == "__main__":
    kit.main(build, __doc__)
