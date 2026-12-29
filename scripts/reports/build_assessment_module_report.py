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
    subtitle="Paris-law crack growth integration and the Level 1 wall-thickness screen",
    package=PACKAGE,
    reviewed_revision="a6bc338f4ff61d15e9df569c12f0dd19148b6d93",
    builder="scripts/reports/build_assessment_module_report.py",
    report_test="tests/reporting/test_assessment_module_report.py",
    sources=[f"{PACKAGE}/{name}.py" for name in ("__init__", "fe_crack_growth", "level1_screener")]
            + ["src/digitalmodel/common/limits.py",
               "tests/asset_integrity/test_fe_crack_screen.py",
               "tests/asset_integrity/test_fail_open_assessment_3279.py"],
    changes=[{"revision": "A", "date": "2026-12-25", "change":
              "Initial module report for #7851: API inventory of fe_crack_growth; a synthetic "
              "ΔK(a) history worked by hand through growth life, the ΔK multiplier, the m = 1 "
              "limit and threshold arrest; open finding F1 (the other sixteen modules outside "
              "the report)."},
             {"revision": "B", "date": "2026-12-26", "change":
              "Adds level1_screener: B31.8, B31.4 and ASME VIII Div 1 UG-27(c)(1) minimum "
              "thickness worked by hand (H5 to H7), the ACCEPT boundary at equality, input "
              "refusals (H8) and finding F2 (UG-27 with R = OD/2 instead of the inside radius). "
              "F1 narrows to fifteen modules."},
             {"revision": "C", "date": "2026-12-26", "change":
              "Audit 011 preserves threshold equality at supplied knots and after scaling. "
              "The eight hand checks retain their values."},
             {"revision": "D", "date": "2026-12-27", "change":
              "Solve UG-27 with the inside radius expressed as OD/2 minus wall thickness. Show six decimals for arrest depth in metres."},
             {"revision": "E", "date": "2026-12-28", "change":
              "Check the UG-27 pressure limit before calculating a vessel wall or issuing a verdict."},
             {"revision": "F", "date": "2026-12-28", "change":
              "Use the same relative tolerance for pressure and wall thickness so rounding "
              "of the joint efficiency preserves equality at the UG-27 limit."},
             {"revision": "G", "date": "2026-12-28", "change":
              "Pin the reviewed package on main and record the shared limit checks used to rebuild it. Worked values are unchanged."}],
    readme_intro=("inventories `fe_crack_growth` (exact Paris-law integration of a\n"
                  "supplied piecewise-linear ΔK(a) table, with threshold arrest) and\n"
                  "`level1_screener` (Level 1 minimum measured thickness against the B31.8, B31.4\n"
                  "or ASME VIII Div 1 minimum) in `src/digitalmodel/asset_integrity/assessment`. It\n"
                  "works synthetic inputs against hand calculations and records findings F1 and F2.\n"
                  "The other fifteen modules of the package are outside this revision. Material data\n"
                  "and code acceptance are `NOT_EVALUATED`."),
)
LAW = {"c": 1e-11, "m": 3.0, "threshold": 2.0, "e_ratio": 1.0,
       "threshold_rule": "unchanged", "basis": "synthetic report input"}
INPUTS = {"law": LAW,
          "rising_table": [[0.001, 10.0], [0.005, 20.0], [0.010, 20.0]],
          "falling_table": [[0.001, 4.0], [0.003, 1.0]],
          "multiplier": 2.0,
          "level1": {
              "b31_8": {"design_code": "B31.8", "nominal_od_in": 12.75, "design_pressure_psi": 1000.0,
                        "smys_psi": 52000.0, "tmm_in": 0.250},
              "b31_4_equal": {"design_code": "B31.4", "nominal_od_in": 10.0, "design_pressure_psi": 1800.0,
                              "smys_psi": 50000.0, "tmm_in": 0.250},
              "asme_viii": {"design_code": "ASME_VIII_DIV1", "nominal_od_in": 48.0,
                            "design_pressure_psi": 150.0, "allowable_stress_psi": 20000.0,
                            "weld_joint_efficiency": 0.85, "tmm_in": 0.200}}}


def _refused(call):
    try:
        call()
    except ValueError:
        return True
    return False


def level1(cases):
    """Level 1 screens of the synthetic cases and the refusal probes."""
    from digitalmodel.asset_integrity.assessment.level1_screener import Level1Screener

    out = {}
    for name, case in cases.items():
        kwargs = {k: v for k, v in case.items() if k != "tmm_in"}
        result = Level1Screener(**kwargs).evaluate(case["tmm_in"])
        out[name] = {k: result[k] for k in ("verdict", "t_min_in", "margin_in")}
    vessel = cases["asme_viii"]
    p, ro = vessel["design_pressure_psi"], vessel["nominal_od_in"] / 2.0
    se = vessel["allowable_stress_psi"] * vessel["weld_joint_efficiency"]
    out["asme_viii_inside_radius_t_in"] = p * ro / (se + 0.4 * p)
    out["refused"] = {
        "asme_viii_without_allowable": _refused(
            lambda: Level1Screener("ASME_VIII_DIV1", 48.0, 150.0).t_min()),
        "se_not_above_0_6p": _refused(lambda: Level1Screener(
            "ASME_VIII_DIV1", 48.0, 1000.0, allowable_stress_psi=1000.0,
            weld_joint_efficiency=0.6).t_min()),
        "b31_8_without_smys": _refused(lambda: Level1Screener("B31.8", 12.75, 1000.0).t_min()),
        "factor_above_one": _refused(lambda: Level1Screener(
            "B31.8", 12.75, 1000.0, smys_psi=52000.0, b31_design_factor=1.1)),
    }
    return out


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
        "level1": level1(INPUTS["level1"]),
    })


def _n(value, digits=0):
    return f"{value:,.{digits}f}".replace(",", " ")


def sections(data):
    """The ten section bodies."""
    l1 = data["level1"]
    numbers = kit.number_rows([
        ("Growth life, m = 3", data["base_cycles"], "cycles", "[G, H1]"),
        ("Minimum ΔK/threshold", data["base_minimum_threshold_ratio"], "dimensionless", "[G, H1]"),
        ("Growth life, ΔK × 2", data["doubled_cycles"], "cycles", "[G, H2]"),
        ("Growth life, m = 1", data["m1_cycles"], "cycles", "[G, H3]"),
        ("Arrest depth", f"{data['arrest_a_m']:.6f}", "m", "[G, H4]"),
        ("Cycles to arrest", data["arrest_cycles_to_arrest"], "cycles", "[G, H4]"),
        ("ΔK interpolated at 3 mm", data["interpolated_k_at_3mm"], "MPa√m", "[G, H1]"),
        ("B31.8 t_min", l1["b31_8"]["t_min_in"], "in", "[L, H5]"),
        ("B31.8 margin, t_mm 0.250 in", l1["b31_8"]["margin_in"], "in", "[L, H5]"),
        ("B31.4 t_min", l1["b31_4_equal"]["t_min_in"], "in", "[L, H6]"),
        ("B31.4 margin, t_mm 0.250 in", l1["b31_4_equal"]["margin_in"], "in", "[L, H6]"),
        ("UG-27(c)(1) t_min, Ro = OD/2", l1["asme_viii"]["t_min_in"], "in", "[L, H7]"),
        ("UG-27(c)(1) margin, t_mm 0.200 in", l1["asme_viii"]["margin_in"], "in", "[L, H7]"),
        ("UG-27(c)(1) t, R = OD/2 − t", l1["asme_viii_inside_radius_t_in"], "in", "[H7]"),
    ])
    inventory = kit.inventory(PACKAGE, [
        ("fe_crack_growth", "ΔK(a) table (m, MPa√m), Paris law C, m, threshold, E ratio → cycles to the last depth or the arrest depth and cycles"),
        ("level1_screener", "design code, OD (in), pressure (psi), SMYS or allowable stress (psi), design and joint factors, t_mm (in) → t_min (in), margin (in), ACCEPT or FAIL_LEVEL_1"),
    ])
    return [
        f"<p><code>fe_crack_growth.growth_life</code> integrates a supplied piecewise-linear ΔK(a) history exactly and reproduces independent hand values: {_n(data['base_cycles'])} cycles for a rising-then-constant history with C = 1e-11 and m = 3 [H1]; {_n(data['doubled_cycles'], 1)} cycles with ΔK doubled, a factor of 2³ [H2]; {_n(data['m1_cycles'], 1)} cycles in the m = 1 logarithmic limit [H3]; and arrest at {data['arrest_a_m']:.6f} m after {_n(data['arrest_cycles_to_arrest'])} cycles where a falling ΔK reaches the threshold [H4]. Extrapolation beyond the table is refused. <code>level1_screener</code> reproduces the hand minimum thicknesses: {l1['b31_8']['t_min_in']:.3f} in for B31.8 (ACCEPT at t_mm 0.250 in) [H5], {l1['b31_4_equal']['t_min_in']:.3f} in for B31.4, which accepts a t_mm equal to it [H6], and {l1['asme_viii']['t_min_in']:.3f} in for ASME VIII Div 1 UG-27(c)(1) (FAIL_LEVEL_1 at t_mm 0.200 in) [H7]. It refuses a missing SMYS or allowable stress, pressure beyond the UG-27 limit and a factor above 1 [H8]. The corrected pressure screen uses the inside radius (F2). Open finding F1: the other fifteen modules of the package are not covered. Material data and code acceptance are NOT_EVALUATED.</p>",
        f"<p>Reviewed baseline: <code>{SPEC.reviewed_revision}</code>. The manifest records the updated Level 1 screener and shared limit checks used for this build. <code>asset_integrity/assessment</code> holds seventeen modules: the API 579-style fitness-for-service screeners and router (<code>level1_screener</code>, <code>level2_engine</code>, <code>level3_escalation</code>, <code>ffs_*</code>), pitting, the crack FAD, the FE crack screen, grid parsing, measurement sufficiency, the screening report and <code>fe_crack_growth</code>. This revision covers <code>fe_crack_growth</code> and <code>level1_screener</code>; neither takes a licensed table value, and the design factors are caller inputs. The rest are follow-ups (F1).</p>{inventory}",
        "<p>All inputs are synthetic. The Paris constants are illustrative magnitudes, not material data for any steel. The pipe and vessel strengths are illustrative inputs, not values taken from a material specification.</p>"
        + kit.table(["Input", "Value and units", "Basis"], [
            ("Paris law", "C 1e-11 m/cycle/(MPa√m)^m, m 3 (and 1 for H3), threshold 2 MPa√m, E ratio 1, threshold unchanged", "Synthetic"),
            ("Rising history", "a 0.001, 0.005, 0.010 m; ΔK 10, 20, 20 MPa√m", "Synthetic"),
            ("Falling history", "a 0.001, 0.003 m; ΔK 4, 1 MPa√m", "Synthetic"),
            ("ΔK multiplier", "2", "Synthetic"),
            ("B31.8 pipe (H5)", "OD 12.75 in, P 1000 psi, SMYS 52 000 psi, F 0.72 (module default), E 1.0, T 1.0, t_mm 0.250 in", "Synthetic"),
            ("B31.4 pipe (H6)", "OD 10 in, P 1800 psi, SMYS 50 000 psi, F 0.72 (module default), E 1.0, t_mm 0.250 in", "Synthetic"),
            ("ASME VIII vessel (H7)", "OD 48 in, P 150 psi, S 20 000 psi, E 0.85, t_mm 0.200 in", "Synthetic"),
        ], "Table 3.1. Synthetic inputs."),
        "<p>[G] Paris law da/dN = C ΔK^m (AFGROW Handbook for Damage Tolerant Design, 2002, section 2.2.5, Eq. 2.2.7). With ΔK linear in a on each segment, slope s = (K1 − K0)/Δa, the cycles are N = (K1^(1−m) − K0^(1−m))/(C s (1 − m)), ln(K1/K0)/(C s) for m = 1 and Δa/(C K^m) for constant ΔK. The multiplier and the E ratio scale every ΔK. ΔK at or below the threshold arrests growth; on a linear segment the arrest depth is a0 + Δa (K0 − K_th)/(K0 − K1). No near-threshold law, retardation or load interaction is modelled.</p>"
        "<p>[L] Level 1 accepts when t_mm ≥ t_min, with equality judged to 1e-9 relative (<code>common.limits.within_limit</code>), and reports the margin t_mm − t_min. t_min is P D/(2 SMYS F E T) for B31.8 (§841.1.1, T = 1 and E = 1 fixed), P D/(2 SMYS F E) for B31.4 (§403.2.1, E = 1 fixed) and P R/(S E − 0.6 P) for ASME VIII Div 1 UG-27(c)(1) with inside radius R = OD/2 − t. Solving gives t = P (OD/2)/(S E + 0.4 P). The vessel screen requires P ≤ 0.385 S E [P]. The same relative tolerance applies at this boundary, with zero absolute tolerance. If P exceeds the limit by more than this tolerance, the vessel requires a separate thick-cylinder assessment. The screen excludes corrosion allowance, mill tolerance, future corrosion and the other API 579-1 Level 1 criteria (for example the averaged thickness and the remaining strength factor).</p>",
        "<p>[H1] Segment 1: s = (20 − 10)/0.004 = 2500 MPa√m/m; N1 = (20⁻² − 10⁻²)/(1e-11 × 2500 × (−2)) = 0.0075/5e-8 = 150 000 cycles. Segment 2, constant ΔK: N2 = 0.005/(1e-11 × 20³) = 62 500 cycles. N = 212 500 cycles. The minimum ΔK/threshold is 10/2 = 5. ΔK at 3 mm interpolates to 15 MPa√m.</p>"
        "<p>[H2] Doubling ΔK multiplies every ΔK^m by 2³: 212 500/2³ = 26 562.5 cycles.</p>"
        f"<p>[H3] m = 1: ln 2/(1e-11 × 2500) + 0.005/(1e-11 × 20) = 27 725 887.2 + 25 000 000 = {_n(data['m1_cycles'], 1)} cycles.</p>"
        f"<p>[H4] ΔK falls from 4 to 1 over 0.002 m and reaches the 2 MPa√m threshold at a = 0.001 + 0.002 × (4 − 2)/(4 − 1) = 0.002333 m. s = −1500 MPa√m/m; N = (2⁻² − 4⁻²)/(1e-11 × (−1500) × (−2)) = 0.1875/3e-8 = {_n(data['arrest_cycles_to_arrest'])} cycles. The last depth is not reached, so the life to it is left empty.</p>"
        f"<p>[H5] B31.8: t = 1000 × 12.75/(2 × 52 000 × 0.72) = 12 750/74 880 = 0.170 in. Margin = 0.250 − {l1['b31_8']['t_min_in']:.6f} = {l1['b31_8']['margin_in']:.3f} in; ACCEPT.</p>"
        "<p>[H6] B31.4: t = 1800 × 10/(2 × 50 000 × 0.72) = 0.250 in. t_mm = t_min, margin 0.000 in; equality is ACCEPT.</p>"
        f"<p>[H7] UG-27(c)(1), Ro = 48/2 = 24 in gives t = 150 × 24/(20 000 × 0.85 + 0.4 × 150) = 3600/17 060 = 0.211 in. Margin = 0.200 − {l1['asme_viii']['t_min_in']:.6f} = {l1['asme_viii']['margin_in']:.3f} in; FAIL_LEVEL_1.</p>"
        "<p>[H8] The vessel probe uses P = 1000 psi, above 0.385 × 1000 × 0.6 = 231 psi. It raises ValueError, as do missing vessel allowable stress, missing B31.8 SMYS and a design factor of 1.1.</p>",
        "<p>The report test [Q] checks equality at 0.385 × 10 400 × 0.70 = 2802.8 psi and verifies rejection at 1.00000001 times the limit. It compares the delivered results and a fresh run with H1 to H8 at relative tolerance 1e-12. A negative control regenerates a consistent report with a wrong growth life and requires the hand checks to fail. Two clean builds must give identical bytes, and every manifest digest is read back. The module tests [T] cover input refusal, threshold equality and divergent arrest; [T2] covers the Level 1 input refusals of #3279.</p>",
        "<p>Every cell is formatted from the canonical results; values carry 13 significant digits in <a href=\"results.json\">results.json</a>.</p>"
        + kit.table(["Quantity", "Value", "Unit", "Source"], numbers, "Table 7.1. Numbers in this report with their sources (section 10)."),
        "<p>F1 (open). The Level 2 engine, Level 3 escalation, the fitness-for-service router, coordinator, decision, report and workflow, pitting, the crack FAD, the FE crack screen, grid parsing, measurement sufficiency and the screening report are not reviewed here. Their results are not established by this report.</p>"
        "<p>F2 (fixed). The pressure screen now accounts for the wall thickness when deriving the inside radius from the nominal OD [L, H7].</p>"
        "<p>NOT_EVALUATED: Paris constants and thresholds for any material; SMYS, allowable stresses, design factors, location class and joint factors for any real pipe or vessel; the ΔK(a) history, which the caller supplies from FE or handbook solutions; near-threshold and short-crack behaviour; code acceptance under API 579-1/ASME FFS-1, BS 7910 or DNV-RP-C210.</p>",
        "<p>The next revision should extend the report to <code>level2_engine</code>, then <code>crack_fad</code> and <code>fe_crack_screen</code>, then the other fitness-for-service modules one at a time (F1).</p>",
        f"<ul><li>[G] {kit.source_link(PACKAGE + '/fe_crack_growth.py')}: piecewise-linear Paris integration; AFGROW Handbook for Damage Tolerant Design (2002), section 2.2.5, Eq. 2.2.7, as cited in the module.</li>"
        f"<li>[L] {kit.source_link(PACKAGE + '/level1_screener.py')} and {kit.source_link('src/digitalmodel/common/limits.py')}: ASME B31.8-2022 §841.1.1, ASME B31.4-2022 §403.2.1 and ASME BPVC Section VIII Div 1-2023 UG-27(c)(1), as cited in the module. The 2023 edition is assumed.</li>"
        '<li>[P] The pressure criterion follows the 2021 UG-27(c)(1) excerpt in '
        '<a href="https://info.ornl.gov/sites/publications/Files/Pub183042.pdf#page=17">Oak Ridge National Laboratory, Appendix A</a>.</li>'
        f"<li>[T] {kit.source_link('tests/asset_integrity/test_fe_crack_screen.py')}: module tests.</li>"
        f"<li>[T2] {kit.source_link('tests/asset_integrity/test_fail_open_assessment_3279.py')}: Level 1 input refusals.</li>"
        f"<li>[Q] {kit.source_link(SPEC.report_test)}: hand checks, negative control, links and byte rebuild.</li>"
        "<li>[H1] to [H8]: hand calculations in section 5.</li></ul>"
        "<h3>Continual improvement</h3><p>Extend the boundary checks to worked examples from each applicable code edition as they become available.</p>",
    ]


def build(scratch, output_dir):
    """Write the five deliverables."""
    data = calculate(scratch)
    kit.build(SPEC, data, sections(data), output_dir)


if __name__ == "__main__":
    kit.main(build, __doc__)
