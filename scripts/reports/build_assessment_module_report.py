# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the asset_integrity/assessment module report (#7851) from committed code.

Both --scratch (outside the checkout) and --output-dir must be explicit.
Only public package functions run; no licensed solver is used.
"""
from pathlib import Path
import sys

sys.path.insert(0, str(Path(__file__).resolve().parent))
import module_report_kit as kit  # noqa: E402

PACKAGE = "src/digitalmodel/asset_integrity/assessment"
SPEC = kit.ReportSpec(
    slug="assessment",
    title="Asset integrity assessment module analysis",
    subtitle="Exact Paris-law integration of a supplied piecewise-linear ΔK(a) history",
    package=PACKAGE,
    reviewed_revision="e0161057e85cc044c559e530e0b22702a069544b",
    builder="scripts/reports/build_assessment_module_report.py",
    report_test="tests/reporting/test_assessment_module_report.py",
    sources=[f"{PACKAGE}/{name}.py" for name in ("__init__", "fe_crack_growth")]
            + ["tests/asset_integrity/test_fe_crack_screen.py"],
    changes=[{"revision": "A", "date": "2026-12-25", "change":
              "Initial module report for #7851: API inventory of fe_crack_growth; a synthetic "
              "ΔK(a) history worked by hand through growth life, the ΔK multiplier, the m = 1 "
              "limit and threshold arrest; open finding F1 (the other sixteen modules outside "
              "the report)."}],
    readme_intro=("inventories `fe_crack_growth` in\n"
                  "`src/digitalmodel/asset_integrity/assessment` (exact Paris-law integration of a\n"
                  "supplied piecewise-linear ΔK(a) table, with threshold arrest), works a synthetic\n"
                  "history against hand calculations and records open finding F1. The fitness-for-\n"
                  "service modules of the package are outside this revision. Material data and code\n"
                  "acceptance are `NOT_EVALUATED`."),
)
LAW = {"c": 1e-11, "m": 3.0, "threshold": 2.0, "e_ratio": 1.0,
       "threshold_rule": "unchanged", "basis": "synthetic report input"}
INPUTS = {"law": LAW,
          "rising_table": [[0.001, 10.0], [0.005, 20.0], [0.010, 20.0]],
          "falling_table": [[0.001, 4.0], [0.003, 1.0]],
          "multiplier": 2.0}


def calculate(scratch):
    """Run the public functions on the synthetic inputs."""
    kit.check_scratch(scratch)
    from digitalmodel.asset_integrity.assessment.fe_crack_growth import growth_life, interpolate

    rising = [tuple(row) for row in INPUTS["rising_table"]]
    base = growth_life(rising, LAW)
    arrest = growth_life([tuple(row) for row in INPUTS["falling_table"]], LAW)
    try:
        interpolate(rising, 0.02)
        refused = False
    except ValueError:
        refused = True
    return kit.canonical({
        "inputs": INPUTS,
        "base_status": base["status"],
        "base_cycles": base["cycles"],
        "base_minimum_threshold_ratio": base["minimum_threshold_ratio"],
        "doubled_cycles": growth_life(rising, LAW, multiplier=INPUTS["multiplier"])["cycles"],
        "m1_cycles": growth_life(rising, dict(LAW, m=1.0))["cycles"],
        "arrest_status": arrest["status"],
        "arrest_a_m": arrest["arrest_a_m"],
        "arrest_cycles_to_arrest": arrest["cycles_to_arrest"],
        "arrest_cycles": arrest["cycles"],
        "interpolated_k_at_3mm": interpolate(rising, 0.003),
        "extrapolation_refused": refused,
    })


def _n(value, digits=0):
    return f"{value:,.{digits}f}".replace(",", " ")


def sections(data):
    """The ten section bodies."""
    numbers = kit.number_rows([
        ("Growth life, m = 3", data["base_cycles"], "cycles", "[G, H1]"),
        ("Minimum ΔK/threshold", data["base_minimum_threshold_ratio"], "dimensionless", "[G, H1]"),
        ("Growth life, ΔK × 2", data["doubled_cycles"], "cycles", "[G, H2]"),
        ("Growth life, m = 1", data["m1_cycles"], "cycles", "[G, H3]"),
        ("Arrest depth", data["arrest_a_m"], "m", "[G, H4]"),
        ("Cycles to arrest", data["arrest_cycles_to_arrest"], "cycles", "[G, H4]"),
        ("ΔK interpolated at 3 mm", data["interpolated_k_at_3mm"], "MPa√m", "[G, H1]"),
    ])
    inventory = kit.inventory(PACKAGE, [
        ("fe_crack_growth", "ΔK(a) table (m, MPa√m), Paris law C, m, threshold, E ratio → cycles to the last depth or the arrest depth and cycles"),
    ])
    return [
        f"<p><code>fe_crack_growth.growth_life</code> integrates a supplied piecewise-linear ΔK(a) history exactly and reproduces independent hand values: {_n(data['base_cycles'])} cycles for a rising-then-constant history with C = 1e-11 and m = 3 [H1]; {_n(data['doubled_cycles'], 1)} cycles with ΔK doubled, a factor of 2³ [H2]; {_n(data['m1_cycles'], 1)} cycles in the m = 1 logarithmic limit [H3]; and arrest at {data['arrest_a_m']:.6f} m after {_n(data['arrest_cycles_to_arrest'])} cycles where a falling ΔK reaches the threshold [H4]. Extrapolation beyond the table is refused. No defect was found in this module. Open finding F1: the other sixteen modules of the package are not covered. Material data and code acceptance are NOT_EVALUATED.</p>",
        f"<p>Reviewed source revision: <code>{SPEC.reviewed_revision}</code>. <code>asset_integrity/assessment</code> holds seventeen modules: the API 579-style fitness-for-service screeners and router (<code>level1_screener</code>, <code>level2_engine</code>, <code>level3_escalation</code>, <code>ffs_*</code>), pitting, the crack FAD, the FE crack screen, grid parsing, measurement sufficiency, the screening report and <code>fe_crack_growth</code>. This revision covers <code>fe_crack_growth</code>, which takes no licensed table value. The rest are follow-ups (F1).</p>{inventory}",
        "<p>All inputs are synthetic. The Paris constants are illustrative magnitudes, not material data for any steel.</p>"
        + kit.table(["Input", "Value and units", "Basis"], [
            ("Paris law", "C 1e-11 m/cycle/(MPa√m)^m, m 3 (and 1 for H3), threshold 2 MPa√m, E ratio 1, threshold unchanged", "Synthetic"),
            ("Rising history", "a 0.001, 0.005, 0.010 m; ΔK 10, 20, 20 MPa√m", "Synthetic"),
            ("Falling history", "a 0.001, 0.003 m; ΔK 4, 1 MPa√m", "Synthetic"),
            ("ΔK multiplier", "2", "Synthetic"),
        ], "Table 3.1. Synthetic inputs."),
        "<p>[G] Paris law da/dN = C ΔK^m (AFGROW Handbook for Damage Tolerant Design, 2002, section 2.2.5, Eq. 2.2.7). With ΔK linear in a on each segment, slope s = (K1 − K0)/Δa, the cycles are N = (K1^(1−m) − K0^(1−m))/(C s (1 − m)), ln(K1/K0)/(C s) for m = 1 and Δa/(C K^m) for constant ΔK. The multiplier and the E ratio scale every ΔK. ΔK at or below the threshold arrests growth; on a linear segment the arrest depth is a0 + Δa (K0 − K_th)/(K0 − K1). No near-threshold law, retardation or load interaction is modelled.</p>",
        "<p>[H1] Segment 1: s = (20 − 10)/0.004 = 2500 MPa√m/m; N1 = (20⁻² − 10⁻²)/(1e-11 × 2500 × (−2)) = 0.0075/5e-8 = 150 000 cycles. Segment 2, constant ΔK: N2 = 0.005/(1e-11 × 20³) = 62 500 cycles. N = 212 500 cycles. The minimum ΔK/threshold is 10/2 = 5. ΔK at 3 mm interpolates to 15 MPa√m.</p>"
        "<p>[H2] Doubling ΔK multiplies every ΔK^m by 2³: 212 500/2³ = 26 562.5 cycles.</p>"
        f"<p>[H3] m = 1: ln 2/(1e-11 × 2500) + 0.005/(1e-11 × 20) = 27 725 887.2 + 25 000 000 = {_n(data['m1_cycles'], 1)} cycles.</p>"
        f"<p>[H4] ΔK falls from 4 to 1 over 0.002 m and reaches the 2 MPa√m threshold at a = 0.001 + 0.002 × (4 − 2)/(4 − 1) = 0.002333 m. s = −1500 MPa√m/m; N = (2⁻² − 4⁻²)/(1e-11 × (−1500) × (−2)) = 0.1875/3e-8 = {_n(data['arrest_cycles_to_arrest'])} cycles. The last depth is not reached, so the life to it is left empty.</p>",
        "<p>The report test [Q] compares the delivered results and a fresh run with H1 to H4 at relative tolerance 1e-12. A negative control regenerates a consistent report with a wrong growth life and requires the hand checks to fail. Two clean builds must give identical bytes, and every manifest digest is read back. The module tests [T] cover input refusal, threshold equality and divergent arrest.</p>",
        "<p>Every cell is formatted from the canonical results; values carry 13 significant digits in <a href=\"results.json\">results.json</a>.</p>"
        + kit.table(["Quantity", "Value", "Unit", "Source"], numbers, "Table 7.1. Numbers in this report with their sources (section 10)."),
        "<p>F1 (open). The fitness-for-service screeners and router, pitting, the crack FAD, the FE crack screen, grid parsing, measurement sufficiency and the screening report are not reviewed here. Their results are not established by this report.</p>"
        "<p>NOT_EVALUATED: Paris constants and thresholds for any material; the ΔK(a) history, which the caller supplies from FE or handbook solutions; near-threshold and short-crack behaviour; code acceptance under API 579-1/ASME FFS-1, BS 7910 or DNV-RP-C210.</p>",
        "<p>The next revision should extend the report to <code>crack_fad</code> and <code>fe_crack_screen</code>, then to the fitness-for-service modules one at a time (F1).</p>",
        f"<ul><li>[G] {kit.source_link(PACKAGE + '/fe_crack_growth.py')}: piecewise-linear Paris integration; AFGROW Handbook for Damage Tolerant Design (2002), section 2.2.5, Eq. 2.2.7, as cited in the module.</li>"
        f"<li>[T] {kit.source_link('tests/asset_integrity/test_fe_crack_screen.py')}: module tests.</li>"
        f"<li>[Q] {kit.source_link(SPEC.report_test)}: hand checks, negative control, links and byte rebuild.</li>"
        "<li>[H1] to [H4]: hand calculations in section 5.</li></ul>",
    ]


def build(scratch, output_dir):
    """Write the five deliverables."""
    data = calculate(scratch)
    kit.build(SPEC, data, sections(data), output_dir)


if __name__ == "__main__":
    kit.main(build, __doc__)
