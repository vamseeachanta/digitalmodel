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
METAL_LOSS = "examples/workflows/ffs-metal-loss/input.yml"
AUDIT = "docs/domains/asset-integrity/uniform-loss-source-audit-2026-10-06.md"
REVIEW_TEST = "tests/asset_integrity/test_level2_review_7851.py"
SPEC = kit.ReportSpec(
    slug="assessment",
    title="Asset integrity assessment module analysis",
    subtitle="Paris-law crack growth and Level 1 and 2 wall-thickness screens",
    package=PACKAGE,
    reviewed_revision="3818d08ec30fb68db6ecd7cf8b27f4c915cc28f6",
    builder="scripts/reports/build_assessment_module_report.py",
    report_test="tests/reporting/test_assessment_module_report.py",
    sources=[f"{PACKAGE}/{name}.py" for name in (
        "__init__", "fe_crack_growth", "level1_screener", "level2_engine",
        "grid_parser", "screening_report")]
            + [METAL_LOSS, AUDIT, REVIEW_TEST, "src/digitalmodel/asset_integrity/applicability.py",
               "src/digitalmodel/common/limits.py",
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
              "Adds Level 2 general and local metal loss (H9 to H12). F3 fixes false "
              "acceptance from averaging, at nonpositive net wall and beyond the Folias limit. "
              "F4 corrects projection bounds and input checks. F1 leaves fourteen modules."}],
    readme_intro=("inventories `fe_crack_growth` (exact Paris-law integration of a\n"
                  "supplied piecewise-linear ΔK(a) table, with threshold arrest),\n"
                  "`level1_screener` (Level 1 minimum measured thickness against the B31.8, B31.4\n"
                  "or ASME VIII Div 1 minimum) and `level2_engine` (general and local metal loss)\n"
                  "in `src/digitalmodel/asset_integrity/assessment`. Hand checks H1 to H12 include\n"
                  "the public synthetic example from PR #5453. Fourteen modules remain outside\n"
                  "this revision (F1). The Part 4 local minimum check, material data,\n"
                  "independent published-case qualification and code acceptance are\n"
                  "`NOT_EVALUATED`."),
)
LAW = {"c": 1e-11, "m": 3.0, "threshold": 2.0, "e_ratio": 1.0,
       "threshold_rule": "unchanged", "basis": "synthetic report input"}
INPUTS = {"law": LAW,
          "rising_table": [[0.001, 10.0], [0.005, 20.0], [0.010, 20.0]],
          "falling_table": [[0.001, 4.0], [0.003, 1.0]],
          "multiplier": 2.0,
          "level2": {
              "equal": {"nominal_od_in": 12.0, "nominal_wt_in": 0.5, "t_min_in": 0.25,
                        "rsf_a": 0.9, "fca_in": 0.0, "grid": [[0.2, 0.25]]},
              "consumed": {"nominal_od_in": 12.0, "nominal_wt_in": 0.5, "t_min_in": 0.25,
                           "rsf_a": 0.9, "fca_in": 0.02, "grid": [[0.02, 0.5], [0.5, 0.5]]},
              "long": {"nominal_od_in": 12.75, "nominal_wt_in": 0.55, "rsf_a": 0.9,
                       "fca_in": 0.0, "flaw_length_in": 25.0, "grid": [[0.50, 0.47]]}},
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


def level2_inputs(required_wall):
    """Use the public synthetic lattice and H5 pressure wall at full precision."""
    import yaml

    example = yaml.safe_load((kit.ROOT / METAL_LOSS).read_text(encoding="utf-8"))["ffs_assessment"]
    component = example["component"]
    return {
        **INPUTS["level2"],
        "local": {**{k: component[k] for k in ("nominal_od_in", "nominal_wt_in", "rsf_a")},
                  "t_min_in": required_wall, "fca_in": 0.0,
                  "row_spacing_in": example["row_spacing_in"], "grid": example["grid"]},
        "long": dict(INPUTS["level2"]["long"], t_min_in=required_wall),
    }


def level2(cases):
    """Keep screening decisions separate from diagnostic strength factors."""
    import pandas as pd

    from digitalmodel.asset_integrity.assessment.level2_engine import Level2Engine

    out = {}
    for name, case in cases.items():
        grid = pd.DataFrame(case["grid"])
        kind = "LML" if name in ("local", "long") else "GML"
        engine = Level2Engine(kind, **{k: v for k, v in case.items() if k != "grid"})
        result = engine.evaluate(grid)
        fields = ["verdict", "rsf", "rsf_a", "t_am_in", "t_mm_in", "not_evaluated"]
        if kind == "LML":
            fields.extend(["flaw_length_in", "lambda", "folias_factor", "rt", "t_c_in",
                           "t_c_basis", "rsf_by_t_c_basis"])
            result["projection_in"] = engine.local_loss_projection_domain(grid)
            fields.append("projection_in")
        out[name] = {key: result[key] for key in fields}
        out[name]["flags"] = result["applicability"].flags
        out[name]["rsf_minus_limit"] = result["rsf"] - result["rsf_a"]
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
    l1 = level1(INPUTS["level1"])
    cases = level2_inputs(l1["b31_8"]["t_min_in"])
    return kit.canonical({
        "inputs": dict(INPUTS, level2=cases),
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
        "level1": l1,
        "level2": level2(cases),
    })


def _n(value, digits=0):
    return f"{value:,.{digits}f}".replace(",", " ")


def sections(data):
    """The ten section bodies."""
    l1 = data["level1"]
    l2 = data["level2"]
    local, long = l2["local"], l2["long"]
    numbers = kit.number_rows([
        ("Growth life, m = 3", data["base_cycles"], "cycles", "[G, H1]"),
        ("Minimum ΔK/threshold", data["base_minimum_threshold_ratio"], "dimensionless", "[G, H1]"),
        ("Growth life, ΔK × 2", data["doubled_cycles"], "cycles", "[G, H2]"),
        ("Growth life, m = 1", data["m1_cycles"], "cycles", "[G, H3]"),
        ("Arrest depth", data["arrest_a_m"], "m", "[G, H4]"),
        ("Cycles to arrest", data["arrest_cycles_to_arrest"], "cycles", "[G, H4]"),
        ("ΔK interpolated at 3 mm", data["interpolated_k_at_3mm"], "MPa√m", "[G, H1]"),
        ("B31.8 t_min", l1["b31_8"]["t_min_in"], "in", "[L, H5]"),
        ("B31.8 margin, t_mm 0.250 in", l1["b31_8"]["margin_in"], "in", "[L, H5]"),
        ("B31.4 t_min", l1["b31_4_equal"]["t_min_in"], "in", "[L, H6]"),
        ("B31.4 margin, t_mm 0.250 in", l1["b31_4_equal"]["margin_in"], "in", "[L, H6]"),
        ("UG-27(c)(1) t_min, R = OD/2", l1["asme_viii"]["t_min_in"], "in", "[L, H7]"),
        ("UG-27(c)(1) margin, t_mm 0.200 in", l1["asme_viii"]["margin_in"], "in", "[L, H7]"),
        ("UG-27(c)(1) t, R = OD/2 − t", l1["asme_viii_inside_radius_t_in"], "in", "[H7]"),
    ])
    for ref, name in enumerate(("equal", "consumed", "local", "long"), start=9):
        case = l2[name]
        source = f"[S, H{ref}]"
        quantities = [("Net mean", "t_am_in", "in"), ("Net minimum", "t_mm_in", "in"),
                      ("RSF", "rsf", "1"), ("RSFa", "rsf_a", "1"),
                      ("RSF − RSFa", "rsf_minus_limit", "1")]
        if "lambda" in case:
            quantities.extend([("Length", "flaw_length_in", "in"), ("λ", "lambda", "1"),
                               ("Mt", "folias_factor", "1"), ("Rt", "rt", "1"),
                               ("Reference wall", "t_c_in", "in")])
        if name in ("equal", "long", "consumed"):
            quantities = [(f"Diagnostic {label}" if key in ("rsf", "rsf_minus_limit") else label,
                           key, unit) for label, key, unit in quantities]
        numbers.extend(kit.number_rows([
            (f"H{ref} {label}", case[key], unit, source) for label, key, unit in quantities
        ]))
        numbers.append((f"H{ref} screen", case["verdict"], "—", source))
    inventory = kit.inventory(PACKAGE, [
        ("fe_crack_growth", "ΔK(a) table (m, MPa√m), Paris law C, m, threshold, E ratio → cycles to the last depth or the arrest depth and cycles"),
        ("level1_screener", "design code, OD (in), pressure (psi), SMYS or allowable stress (psi), design and joint factors, t_mm (in) → t_min (in), margin (in), ACCEPT or FAIL_LEVEL_1"),
        ("level2_engine", "GML or LML, diameter, nominal and required walls, grid, allowance and pitch or flaw length (in), RSFa → net walls (in), RSF, applicability and screen or projection interval (in)"),
    ])
    return [
        "<p>Escalate the local loss in H11 for review. Its longitudinal remaining strength "
        f"factor (RSF) is {local['rsf']:.3f} against {local['rsf_a']:.3f} "
        f"(margin {local['rsf_minus_limit']:.3f}, {local['verdict']}). "
        f"The separate long flaw in H12 is {long['verdict']} because λ = {long['lambda']:.3f} "
        "exceeds the assumed limit of 20 [S]. Screening result. Verify with a qualified engineer before use.</p>"
        f"<p><code>fe_crack_growth.growth_life</code> integrates a supplied piecewise-linear ΔK(a) history exactly and reproduces independent hand values: {_n(data['base_cycles'])} cycles for a rising-then-constant history with C = 1e-11 and m = 3 [H1]; {_n(data['doubled_cycles'], 1)} cycles with ΔK doubled, a factor of 2³ [H2]; {_n(data['m1_cycles'], 1)} cycles in the m = 1 logarithmic limit [H3]; and arrest at {data['arrest_a_m']:.6f} m after {_n(data['arrest_cycles_to_arrest'])} cycles where a falling ΔK reaches the threshold [H4]. Extrapolation beyond the table is refused. <code>level1_screener</code> reproduces the hand minimum thicknesses: {l1['b31_8']['t_min_in']:.3f} in for B31.8 (ACCEPT at t_mm 0.250 in) [H5], {l1['b31_4_equal']['t_min_in']:.3f} in for B31.4, which accepts a t_mm equal to it [H6], and {l1['asme_viii']['t_min_in']:.3f} in for ASME VIII Div 1 UG-27(c)(1) (FAIL_LEVEL_1 at t_mm 0.200 in) [H7]. It refuses a missing SMYS or allowable stress, S E ≤ 0.6 P and a factor above 1 [H8]. Finding F2: UG-27(c)(1) is evaluated with R = OD/2, not the inside radius; for the H7 vessel this gives {(l1['asme_viii']['t_min_in'] / l1['asme_viii_inside_radius_t_in'] - 1) * 100:.1f} % more thickness than R = OD/2 − t. Open finding F1: the other fourteen modules of the package are not covered. Material data and code acceptance are NOT_EVALUATED.</p>",
        f"<p>Reviewed source revision: <code>{SPEC.reviewed_revision}</code>. <code>asset_integrity/assessment</code> holds seventeen modules: the API 579-style fitness-for-service screeners and router (<code>level1_screener</code>, <code>level2_engine</code>, <code>level3_escalation</code>, <code>ffs_*</code>), pitting, the crack FAD, the FE crack screen, grid parsing, measurement sufficiency, the screening report and <code>fe_crack_growth</code>. This revision covers <code>fe_crack_growth</code>, <code>level1_screener</code> and <code>level2_engine</code>. Design factors are caller inputs. The rest are follow-ups (F1).</p>{inventory}",
        "<p>All inputs are synthetic. The Paris constants are illustrative magnitudes, not material data for any steel. The pipe and vessel strengths are illustrative inputs, not values taken from a material specification.</p>"
        + kit.table(["Input", "Value and units", "Basis"], [
            ("Paris law", "C 1e-11 m/cycle/(MPa√m)^m, m 3 (and 1 for H3), threshold 2 MPa√m, E ratio 1, threshold unchanged", "Synthetic"),
            ("Rising history", "a 0.001, 0.005, 0.010 m; ΔK 10, 20, 20 MPa√m", "Synthetic"),
            ("Falling history", "a 0.001, 0.003 m; ΔK 4, 1 MPa√m", "Synthetic"),
            ("ΔK multiplier", "2", "Synthetic"),
            ("B31.8 pipe (H5)", "OD 12.75 in, P 1000 psi, SMYS 52 000 psi, F 0.72 (module default), E 1.0, T 1.0, t_mm 0.250 in", "Synthetic"),
            ("B31.4 pipe (H6)", "OD 10 in, P 1800 psi, SMYS 50 000 psi, F 0.72 (module default), E 1.0, t_mm 0.250 in", "Synthetic"),
            ("ASME VIII vessel (H7)", "OD 48 in, P 150 psi, S 20 000 psi, E 0.85, t_mm 0.200 in", "Synthetic"),
            ("General metal loss (H9, H10)", "OD 12 in, nominal wall 0.500 in, required wall "
             "0.250 in, RSFa 0.900. H9 readings 0.200 and 0.250 in with zero allowance. H10 "
             "one 0.020 and three 0.500 in readings with 0.020 in allowance.", "Synthetic, assumed"),
            ("Local metal loss (H11)", "H5 pipe, nominal wall 0.500 in, 6 × 6 grid of 0.500 in "
             "with 0.300 and 0.320 in in adjacent axial rows at 1 in pitch. RSFa 0.900, zero allowance.",
             "Public synthetic grid [P], required wall [H5]"),
            ("Long flaw (H12)", "H5 diameter and required wall, nominal wall 0.550 in, "
             "readings 0.500 and 0.470 in, length 25 in, RSFa 0.900, zero allowance.", "Synthetic, assumed"),
        ], "Table 3.1. Synthetic inputs."),
        "<p>[G] Paris law da/dN = C ΔK^m (AFGROW Handbook for Damage Tolerant Design, 2002, section 2.2.5, Eq. 2.2.7). With ΔK linear in a on each segment, slope s = (K1 − K0)/Δa, the cycles are N = (K1^(1−m) − K0^(1−m))/(C s (1 − m)), ln(K1/K0)/(C s) for m = 1 and Δa/(C K^m) for constant ΔK. The multiplier and the E ratio scale every ΔK. ΔK at or below the threshold arrests growth; on a linear segment the arrest depth is a0 + Δa (K0 − K_th)/(K0 − K1). No near-threshold law, retardation or load interaction is modelled.</p>"
        "<p>[L] Level 1 accepts when t_mm ≥ t_min, with equality judged to 1e-9 relative (<code>common.limits.within_limit</code>), and reports the margin t_mm − t_min. t_min is P D/(2 SMYS F E T) for B31.8 (§841.1.1, T = 1 and E = 1 fixed), P D/(2 SMYS F E) for B31.4 (§403.2.1, E = 1 fixed) and P R/(S E − 0.6 P) for ASME VIII Div 1 UG-27(c)(1) with R = OD/2, as cited in the module. The pressure equations only: corrosion allowance, mill tolerance, future corrosion and the other API 579-1 Level 1 criteria (for example the averaged thickness and the remaining strength factor) are not part of this screen.</p>"
        "<p>[S] Level 2 requires positive minimum wall after future corrosion allowance (FCA) "
        "and RSF ≥ RSFa with the same comparison tolerance [L]. For general loss, divide the "
        "equal-area mean less FCA by the required wall and bound the ratio between zero and unity. "
        "A nonpositive net minimum fails. If the mean passes but the positive net minimum "
        "divided by the required wall is below RSFa, "
        "the screen returns NOT_EVALUATED. This comparison identifies dependence on averaging. "
        "The 2021 Part 4 local limit is not established [S]. For local loss, use the "
        "smaller longitudinal RSF from the required wall and the remote mean less FCA when present. "
        "Remote readings are at least 0.9 times nominal wall. Rt is net minimum divided by the "
        "respective reference wall, capped at unity. RSF = Rt Mt / (Mt − 1 + Rt) for Rt &gt; 0.</p>"
        "<p>Length L spans all rows from the first through the last below that cutoff, times "
        "pitch, unless supplied directly. Both bases use λ = 1.285 L / √((OD − 2 t_min) t_min). "
        "The assumed approximation sets Mt = 1 up to λ = 0.354, then √(1 + 0.48 λ²) up to 20. "
        "Above 20, a frozen Mt is diagnostic only when Rt &lt; 1. Projection reduces only the "
        "current minimum cells and checks the λ range. An interval gives no remaining-life or "
        "minimum-wall qualification.</p>",
        "<p>[H1] Segment 1: s = (20 − 10)/0.004 = 2500 MPa√m/m; N1 = (20⁻² − 10⁻²)/(1e-11 × 2500 × (−2)) = 0.0075/5e-8 = 150 000 cycles. Segment 2, constant ΔK: N2 = 0.005/(1e-11 × 20³) = 62 500 cycles. N = 212 500 cycles. The minimum ΔK/threshold is 10/2 = 5. ΔK at 3 mm interpolates to 15 MPa√m.</p>"
        "<p>[H2] Doubling ΔK multiplies every ΔK^m by 2³: 212 500/2³ = 26 562.5 cycles.</p>"
        f"<p>[H3] m = 1: ln 2/(1e-11 × 2500) + 0.005/(1e-11 × 20) = 27 725 887.2 + 25 000 000 = {_n(data['m1_cycles'], 1)} cycles.</p>"
        f"<p>[H4] ΔK falls from 4 to 1 over 0.002 m and reaches the 2 MPa√m threshold at a = 0.001 + 0.002 × (4 − 2)/(4 − 1) = 0.002333 m. s = −1500 MPa√m/m; N = (2⁻² − 4⁻²)/(1e-11 × (−1500) × (−2)) = 0.1875/3e-8 = {_n(data['arrest_cycles_to_arrest'])} cycles. The last depth is not reached, so the life to it is left empty.</p>"
        f"<p>[H5] B31.8: t = 1000 × 12.75/(2 × 52 000 × 0.72) = 12 750/74 880 = 0.170 in. Margin = 0.250 − {l1['b31_8']['t_min_in']:.6f} = {l1['b31_8']['margin_in']:.3f} in; ACCEPT.</p>"
        "<p>[H6] B31.4: t = 1800 × 10/(2 × 50 000 × 0.72) = 0.250 in. t_mm = t_min, margin 0.000 in; equality is ACCEPT.</p>"
        f"<p>[H7] UG-27(c)(1), R = 48/2 = 24 in: t = 150 × 24/(20 000 × 0.85 − 0.6 × 150) = 3600/16 910 = 0.213 in. Margin = 0.200 − {l1['asme_viii']['t_min_in']:.6f} = {l1['asme_viii']['margin_in']:.3f} in; FAIL_LEVEL_1. With the inside radius R = Ro − t, t = P (Ro − t)/(S E − 0.6 P) solves to t = P Ro/(S E + 0.4 P) = 3600/17 060 = 0.211 in.</p>"
        "<p>[H8] Each probe raises ValueError: ASME VIII with no allowable stress; S E − 0.6 P = 1000 × 0.6 − 0.6 × 1000 = 0; B31.8 with no SMYS; a design factor of 1.1.</p>"
        f"<p>[H9] Mean = (0.200 + 0.250)/2 = 0.225 in. RSF = 0.225/0.250 = "
        f"{l2['equal']['rsf']:.3f} at the 0.900 limit, margin 0.000. The minimum gives "
        f"0.200/0.250 = 0.800, below 0.900. {l2['equal']['verdict']}. "
        "Verify the Part 4 local minimum before relying on the average.</p>"
        "<p>[H10] Net mean = (0.020 + 3 × 0.500)/4 − 0.020 = 0.360 in. The ratio "
        "0.360/0.250 caps at unity, but the minimum is 0.020 − 0.020 = 0.000 in. "
        f"The consumed ligament governs. {l2['consumed']['verdict']}.</p>"
        "<p>[H11] Keep t_min = 12 750/74 880 in [H5] unrounded. Two rows give L = 2 in. "
        f"Substitution in [S] gives λ = {local['lambda']:.6f} and Mt = {local['folias_factor']:.6f}. "
        "The required-wall basis gives unity. The 34 remote readings average 0.500 in, "
        "so Rt = 0.300/0.500 = 0.600. The remote basis governs with RSF = 0.6 Mt / (Mt − 0.4) "
        f"= {local['rsf']:.6f}, below 0.900 by {-local['rsf_minus_limit']:.6f}. "
        f"{local['verdict']}. Further loss at the minimum leaves L unchanged. The λ interval "
        "covers 0.000 to 0.300 in, including a mathematical endpoint at zero.</p>"
        "<p>[H12] At L = 25 in, λ is 25/2 times H11, or "
        f"{long['lambda']:.6f} &gt; 20. Rt = 0.470/0.500 = 0.940. With Mt frozen at "
        f"√193, the diagnostic RSF is 0.94 √193 / (√193 − 0.06) = {long['rsf']:.6f}. "
        f"The remote wall stays thicker as the minimum falls, so no projection interval exists. "
        f"{long['verdict']}. Obtain a long-flaw assessment.</p>",
        "<p>The report test [Q] compares the delivered results and a fresh run with H1 to H12 at relative tolerance 1e-12. A negative control regenerates a consistent report with a wrong growth life and requires the hand checks to fail. Two clean builds must give identical bytes, and every manifest digest is read back. The module tests [T] cover input refusal, threshold equality and divergent arrest; [T2] covers the Level 1 input refusals of #3279.</p>"
        f"<p>H11 rounds to {local['rsf']:.3f} against the published synthetic RSF of 0.803 [P] "
        "(absolute tolerance 0.0005 for rounding). This checks reproducibility. Independent "
        "published-case validation is NOT_EVALUATED because no verified matching case is "
        "established for the simplified method [S].</p>",
        "<p>Every cell is formatted from the canonical results; values carry 13 significant digits in <a href=\"results.json\">results.json</a>.</p>"
        + kit.table(["Quantity", "Value", "Unit", "Source"], numbers, "Table 7.1. Numbers in this report with their sources (section 10)."),
        "<p>F1 (open). Level 3 escalation, the fitness-for-service router, coordinator, decision, report and workflow, pitting and its workflow, package exports, the crack FAD, the FE crack screen, grid parsing, measurement sufficiency and the screening report are not reviewed here. Their results are not established by this report.</p>"
        "<p>F2 (recorded, no change). <code>level1_screener</code> evaluates UG-27(c)(1) with R = OD/2, as its docstring states, where the equation takes the inside radius. The H7 result is 0.9 % thicker than the inside-radius value. A caller holding the inside radius cannot pass it. Whether to take an inside radius or the outside-radius form is a design decision for the module owner.</p>"
        "<p>F3 (fixed). The average alone could mask a thin cell [H9] or a consumed wall "
        "[H10]. A measured wall at or below FCA now fails the screen. A frozen factor "
        "could support a favourable verdict beyond the model range [H12]. Both screens now "
        "withhold acceptance. A failing RSF keeps its failure verdict.</p>"
        "<p>F4 (fixed). Projection now checks both wall bases and FCA, and requires a complete "
        "grid with physical pitch or length. Text and boolean readings are refused. Missing "
        "cells, including an entirely missing column, are reported as unmeasured and "
        "cannot establish a favourable screen. Circumferential extent, supplemental "
        "loads and complete Part 5 qualification remain NOT_EVALUATED [S].</p>"
        "<p>NOT_EVALUATED: Paris constants and thresholds for any material; SMYS, allowable stresses, design factors, location class and joint factors for any real pipe or vessel; the ΔK(a) history, which the caller supplies from FE or handbook solutions; near-threshold and short-crack behaviour; code acceptance under API 579-1/ASME FFS-1, BS 7910 or DNV-RP-C210.</p>",
        "<p>The next revision should extend the report to <code>level3_escalation</code>, then <code>crack_fad</code> and <code>fe_crack_screen</code>, then the other fitness-for-service modules one at a time (F1).</p>",
        f"<ul><li>[G] {kit.source_link(PACKAGE + '/fe_crack_growth.py')}: piecewise-linear Paris integration; AFGROW Handbook for Damage Tolerant Design (2002), section 2.2.5, Eq. 2.2.7, as cited in the module.</li>"
        f"<li>[L] {kit.source_link(PACKAGE + '/level1_screener.py')} and {kit.source_link('src/digitalmodel/common/limits.py')}: ASME B31.8-2022 §841.1.1, ASME B31.4-2022 §403.2.1 and ASME BPVC Section VIII Div 1-2023 UG-27(c)(1), as cited in the module; equality tolerance.</li>"
        f"<li>[S] {kit.source_link(PACKAGE + '/level2_engine.py')} and {kit.source_link(REVIEW_TEST)}. "
        "API 579-1/ASME FFS-1 (2021), Part 4 §4.4.3 and Part 5 §5.4.3 (Level 2), Eq. (5.13), as cited "
        "by the engine. Clause correspondence, mask, wall bases, simplified Folias model "
        f"and limits are assumed. See the {kit.source_link(AUDIT, 'public qualification audit')}.</li>"
        f'<li>[P] {kit.source_link(METAL_LOSS, "Synthetic metal-loss input")} and '
        '<a href="https://github.com/vamseeachanta/digitalmodel/pull/5453">PR #5453</a>, '
        'section 1, ffs-metal-loss example.</li>'
        f"<li>[T] {kit.source_link('tests/asset_integrity/test_fe_crack_screen.py')}: module tests.</li>"
        f"<li>[T2] {kit.source_link('tests/asset_integrity/test_fail_open_assessment_3279.py')}: Level 1 input refusals.</li>"
        f"<li>[Q] {kit.source_link(SPEC.report_test)}: hand checks, negative control, links and byte rebuild.</li>"
        "<li>[H1] to [H12]: hand calculations in section 5.</li></ul>",
    ]


def build(scratch, output_dir):
    """Write the five deliverables."""
    data = calculate(scratch)
    kit.build(SPEC, data, sections(data), output_dir)


if __name__ == "__main__":
    kit.main(build, __doc__)
