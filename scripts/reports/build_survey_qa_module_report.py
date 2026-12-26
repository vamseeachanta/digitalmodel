# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the subsea survey_qa module report from committed code.

Revision A covers the planar MBES patch-test geometry in ``patch_test``: roll
from reciprocal flat-bottom profiles, pitch, yaw and latency from measured
feature shifts. Both --scratch (outside the checkout) and --output-dir must be
explicit.
"""
from pathlib import Path
import sys

sys.path.insert(0, str(Path(__file__).resolve().parent))
import module_report_kit as kit  # noqa: E402

PACKAGE = "src/digitalmodel/subsea/survey_qa"
SPEC = kit.ReportSpec(
    slug="survey_qa",
    title="Subsea survey QA module analysis",
    subtitle="Planar MBES patch-test geometry: roll, pitch, yaw and latency biases on synthetic data",
    package=PACKAGE,
    reviewed_revision="df44b175633c5dba1d584c8cc4b9e700e49a73d2",
    builder="scripts/reports/build_survey_qa_module_report.py",
    report_test="tests/reporting/test_survey_qa_module_report.py",
    sources=[f"{PACKAGE}/{name}.py" for name in ("__init__", "patch_test")]
            + ["docs/domains/subsea/survey_qa/patch_test_example.md",
               "tests/subsea/survey_qa/test_patch_test.py"],
    changes=[{"revision": "A", "date": "2026-12-26", "change":
              "Initial module report: public API inventory; a synthetic five-beam roll fit with a "
              "datum offset and residuals, the roll correction, the generator and the pitch, yaw "
              "and latency inverses worked by hand; open findings F1 to F3 (booleans and text "
              "accepted as numbers, pitch overflow returned as 90 degrees) and limit F4 "
              "(ill-conditioned roll fit). The module is unchanged."}],
    readme_intro=("inventories the public API of `src/digitalmodel/subsea/survey_qa`,\n"
                  "checks the roll fit, roll correction, swath generator and the pitch, yaw and\n"
                  "latency inverses against hand calculations on one synthetic patch test and\n"
                  "records open findings F1 to F3 and limit F4. Real survey data, sonar ray\n"
                  "tracing and IHO S-44 acceptance are `NOT_EVALUATED`."),
)
# Synthetic inputs chosen for clean hand arithmetic; not field recommendations.
# Roll: dz = 0.10 + 0.04 y + e, with e summing to zero and orthogonal to y.
INPUTS = {
    "across_track_m": [-20.0, -10.0, 0.0, 10.0, 20.0],
    "forward_depth_m": [29.31, 29.68, 30.10, 30.52, 30.89],
    "reverse_depth_m": [30.0, 30.0, 30.0, 30.0, 30.0],
    "generator": {"depth_m": 30.0, "tan_roll": 0.02},
    "pitch": {"shift_m": 1.6, "depth_m": 40.0},
    "yaw": {"shift_m": 0.9, "first_across_track_m": -15.0, "second_across_track_m": 15.0},
    "latency": {"shift_m": 0.25, "first_speed_m_s": 5.0, "second_speed_m_s": 2.5},
}


def _outcome(call):
    """Observed result of a probe call: a value or the exception class."""
    try:
        value = call()
    except Exception as exc:  # noqa: BLE001 - the class is the observation
        return {"raises": type(exc).__name__}
    if hasattr(value, "across_track_m"):
        return {"across_track_m": list(value.across_track_m)}
    if hasattr(value, "roll_deg"):
        return {"roll_deg": value.roll_deg, "roll_below_90_deg": 90.0 - value.roll_deg,
                "vertical_offset_m": value.vertical_offset_m}
    return {"value": value}


def calculate(scratch):
    """Run the public functions on the synthetic inputs."""
    kit.check_scratch(scratch)
    import math
    from digitalmodel.subsea.survey_qa import (
        ReciprocalSwaths, correct_roll, estimate_latency, estimate_pitch, estimate_roll,
        estimate_yaw, synthetic_roll_swaths,
    )

    i = INPUTS
    pair = ReciprocalSwaths(i["across_track_m"], i["forward_depth_m"], i["reverse_depth_m"])
    roll = estimate_roll(pair)
    corrected = correct_roll(pair, roll.roll_deg)
    g = i["generator"]
    generated = synthetic_roll_swaths(i["across_track_m"], depth_m=g["depth_m"],
                                      roll_deg=math.degrees(math.atan(g["tan_roll"])))
    p, y, t = i["pitch"], i["yaw"], i["latency"]
    probes = {
        "F1 latency with boolean shift and speed": lambda: estimate_latency(
            True, first_speed_m_s=True, second_speed_m_s=0.5),
        "F1 pitch with boolean depth": lambda: estimate_pitch(1.0, depth_m=True),
        "F2 swaths from text '13', '57', '75'": lambda: ReciprocalSwaths("13", "57", "75"),
        "F3 pitch shift 1e300 m at depth 1e-10 m": lambda: estimate_pitch(1e300, depth_m=1e-10),
        "F3 yaw shift 1e300 m over 1e-10 m": lambda: estimate_yaw(
            1e300, first_across_track_m=0.0, second_across_track_m=1e-10),
        "F3 latency shift 1e300 m, speed gap 1e-20 m/s": lambda: estimate_latency(
            1e300, first_speed_m_s=1e-10 + 1e-20, second_speed_m_s=1e-10),
        "F4 roll fit over 2.2e-16 m spread": lambda: estimate_roll(
            ReciprocalSwaths((1.0, 1.0 + 2.220446049250313e-16), (20.0, 20.1), (20.0, 20.0))),
    }
    return kit.canonical({
        "inputs": INPUTS,
        "roll": {"roll_deg": roll.roll_deg, "vertical_offset_m": roll.vertical_offset_m,
                 "fit_rmse_m": roll.fit_rmse_m, "sample_count": roll.sample_count},
        "corrected": {"forward_depth_m": list(corrected.forward_depth_m),
                      "reverse_depth_m": list(corrected.reverse_depth_m),
                      "mismatch_m": [a - b for a, b in zip(corrected.forward_depth_m,
                                                           corrected.reverse_depth_m)]},
        "generated": {"forward_depth_m": list(generated.forward_depth_m),
                      "reverse_depth_m": list(generated.reverse_depth_m),
                      "recovered_roll_deg": estimate_roll(generated).roll_deg},
        "pitch_deg": estimate_pitch(p["shift_m"], depth_m=p["depth_m"]),
        "yaw_deg": estimate_yaw(y["shift_m"], first_across_track_m=y["first_across_track_m"],
                                second_across_track_m=y["second_across_track_m"]),
        "latency_s": estimate_latency(t["shift_m"], first_speed_m_s=t["first_speed_m_s"],
                                      second_speed_m_s=t["second_speed_m_s"]),
        "probes": {label: _outcome(call) for label, call in probes.items()},
    })


def _fmt(values, digits=3):
    return ", ".join(f"{v:.{digits}f}" for v in values)


def sections(data):
    """The ten section bodies."""
    i, r, c, g = data["inputs"], data["roll"], data["corrected"], data["generated"]
    pr = data["probes"]
    numbers = kit.number_rows([
        ("Roll bias r", f'{r["roll_deg"]:.6f}', "deg", "[M, H1]"),
        ("Vertical offset a", f'{r["vertical_offset_m"]:.6f}', "m", "[M, H1]"),
        ("Fit RMS of dz about the line", f'{r["fit_rmse_m"]:.6f}', "m", "[M, H1]"),
        ("Corrected mismatch z_f − z_r", _fmt(c["mismatch_m"]), "m", "[M, H2]"),
        ("Generated forward depths", _fmt(g["forward_depth_m"]), "m", "[M, H3]"),
        ("Roll recovered from the generator", f'{g["recovered_roll_deg"]:.6f}', "deg", "[M, H3]"),
        ("Pitch bias p", f'{data["pitch_deg"]:.6f}', "deg", "[M, H4]"),
        ("Yaw bias h", f'{data["yaw_deg"]:.6f}', "deg", "[M, H5]"),
        ("Latency t", f'{data["latency_s"]:.6f}', "s", "[M, H6]"),
    ])
    inventory = kit.inventory(PACKAGE, [
        ("__init__", "re-exports the eight public names of patch_test (__all__)"),
        ("patch_test", "across-track coordinates m, depths m positive down, roll deg; shifts m, depths m, "
                       "speeds m/s → roll, pitch and yaw biases deg, vertical offset m, fit RMS m, latency s"),
    ])
    probe_rows = []
    for label, outcome in pr.items():
        if "raises" in outcome:
            shown = f"raises <code>{outcome['raises']}</code>"
        elif "across_track_m" in outcome:
            shown = f"accepted; across-track coordinates {_fmt(outcome['across_track_m'], 1)} m"
        elif "roll_deg" in outcome:
            shown = (f"accepted; roll 90° − {outcome['roll_below_90_deg']:.2g}°, vertical offset "
                     f"{outcome['vertical_offset_m']:.4g} m")
        else:
            shown = f"accepted; returns {outcome['value']:.6g}"
        probe_rows.append((kit.html.escape(label), shown))
    return [
        f"<p>The six public functions of <code>survey_qa</code> reproduce independent hand values for one synthetic patch test. On five reciprocal beams with a 0.10 m datum offset and ±0.02 m residuals, <code>estimate_roll</code> returns a roll bias of {r['roll_deg']:.6f}° (atan 0.02), a vertical offset of {r['vertical_offset_m']:.6f} m and a fit RMS of {r['fit_rmse_m']:.6f} m [H1]. <code>correct_roll</code> leaves only the offset and the residuals [H2], and the generator and the pitch ({data['pitch_deg']:.6f}°), yaw ({data['yaw_deg']:.6f}°) and latency ({data['latency_s']:.6f} s) inverses match their closed forms [H3 to H6]. The review records three open input defects: booleans and text are accepted as numbers (F1, F2), and <code>estimate_pitch</code> returns 90° when its tangent overflows (F3). Limit F4: a near-degenerate roll fit is not refused. The module is not changed by this report. Real survey data, sonar ray tracing and IHO S-44 acceptance are NOT_EVALUATED.</p>",
        f"<p>Reviewed source revision: <code>{SPEC.reviewed_revision}</code>. The package holds a planar model of the MBES patch-test line geometries of the NOAA Field Procedures Manual (2020), section 1.5.6.2 [N]; the equations are derived in the module's worked example [W], not quoted from the manual. Every result is an estimated bias in the package's sign convention, not an instrument corrector. There is no feature matching, no acquisition-metadata check and no accuracy limit. This revision covers the whole package.</p>{inventory}",
        "<p>All inputs are synthetic, chosen so that the hand arithmetic is exact; they are not field recommendations. The roll profiles are built as dz = z<sub>f</sub> − z<sub>r</sub> = 0.10 + 0.04 y + e with e = (0.01, −0.02, 0, 0.02, −0.01) m, which sums to zero and is orthogonal to y.</p>"
        + kit.table(["Input", "Value and units", "Basis"], [
            ("Across-track coordinates y (common frame)", _fmt(i["across_track_m"], 1) + " m", "Synthetic"),
            ("Forward depths z<sub>f</sub>", _fmt(i["forward_depth_m"], 2) + " m", "Synthetic"),
            ("Reverse depths z<sub>r</sub>", _fmt(i["reverse_depth_m"], 2) + " m", "Synthetic"),
            ("Generator: depth; tan r", f'{i["generator"]["depth_m"]:.1f} m; {i["generator"]["tan_roll"]}', "Synthetic"),
            ("Pitch: reciprocal nadir shift; depth", f'{i["pitch"]["shift_m"]} m; {i["pitch"]["depth_m"]:.1f} m', "Synthetic"),
            ("Yaw: shift; reported feature y on the first and second line",
             f'{i["yaw"]["shift_m"]} m; {i["yaw"]["first_across_track_m"]:.1f} m and {i["yaw"]["second_across_track_m"]:.1f} m', "Synthetic"),
            ("Latency: shift; first and second speed",
             f'{i["latency"]["shift_m"]} m; {i["latency"]["first_speed_m_s"]} and {i["latency"]["second_speed_m_s"]} m/s', "Synthetic"),
        ], "Table 3.1. Synthetic inputs of the worked example."),
        "<p>[M] Roll: z<sub>f</sub> = d + y tan r and z<sub>r</sub> = d − y tan r, so dz = a + 2 y tan r. Ordinary least squares with an intercept [L] gives b = Σ(y − ȳ)(dz − d̄z) / Σ(y − ȳ)², a = d̄z − b ȳ, and r = atan(b/2); the fit RMS is √(Σ residual² / n). <code>correct_roll</code> subtracts y tan r from z<sub>f</sub> and adds it to z<sub>r</sub>. Pitch: reciprocal nadir shift dx = 2 d tan p, so p = atan(dx / 2d). Yaw: dx = (y<sub>2</sub> − y<sub>1</sub>) tan h on reported coordinates. Latency: dx = (v<sub>1</sub> − v<sub>2</sub>) t. All shifts are x<sub>first</sub> − x<sub>second</sub> [W].</p>",
        "<p>[H1] ȳ = 0 and Σy² = 400 + 100 + 0 + 100 + 400 = 1000 m². dz = (−0.69, −0.32, 0.10, 0.52, 0.89) m, d̄z = 0.50/5 = 0.10 m. Σ y dz = 13.8 + 3.2 + 0 + 5.2 + 17.8 = 40.0 m², so b = 40.0/1000 = 0.04 and a = 0.10 m. r = atan(0.02) = 1.145763°. Residuals are e, so RMS = √((0.0001 + 0.0004 + 0 + 0.0004 + 0.0001)/5) = √0.0002 = 0.014142 m.</p>"
        "<p>[H2] With tan r = 0.02 the correction removes 2 × 0.02 y from dz: mismatch = 0.10 + e = (0.11, 0.08, 0.10, 0.12, 0.09) m; the datum offset is kept.</p>"
        "<p>[H3] Generator at d = 30 m, tan r = 0.02: z<sub>f</sub> = 30 + 0.02 y = (29.6, 29.8, 30.0, 30.2, 30.4) m and z<sub>r</sub> = (30.4, 30.2, 30.0, 29.8, 29.6) m; the fit returns r = atan(0.02) again.</p>"
        "<p>[H4] p = atan(1.6 / (2 × 40)) = atan(0.02) = 1.145763°.</p>"
        "<p>[H5] h = atan(0.9 / (15 − (−15))) = atan(0.03) = 1.718358°.</p>"
        "<p>[H6] t = 0.25 / (5.0 − 2.5) = 0.1 s.</p>",
        "<p>The report test [Q] compares the delivered results and a fresh run with H1 to H6: the roll fit by an independent normal-equation solution in the test, the others from their closed forms, at relative 1e-12. A negative control regenerates a consistent report with a wrong roll and requires the hand checks to fail. Two clean builds must give identical bytes, every manifest digest is read back, and every bound source must be byte-identical at the reviewed revision. The module's own tests [T] check the same relations on other inputs. The comparator is a closed-form hand calculation on synthetic geometry; no measured survey data or third-party patch-test tool is compared.</p>",
        "<p>Every cell is formatted from the canonical results; values carry 13 significant digits in <a href=\"results.json\">results.json</a>.</p>"
        + kit.table(["Quantity", "Value", "Unit", "Source"], numbers, "Table 7.1. Worked-example results with their sources (section 10).")
        + kit.table(["Probe", "Observed"], probe_rows, "Table 7.2. Input probes behind findings F1 to F4, run on the reviewed code."),
        "<p>F1 (open). Booleans pass the finite and positive checks as 1 and 0: <code>estimate_latency(True, first_speed_m_s=True, second_speed_m_s=0.5)</code> returns 2 s, and <code>estimate_pitch(1.0, depth_m=True)</code> returns 26.565°. A flag passed in the wrong argument therefore gives a bias instead of an error (Table 7.2).</p>"
        "<p>F2 (open). <code>ReciprocalSwaths</code> and <code>synthetic_roll_swaths</code> iterate any iterable, so a string of digits is read character by character: <code>ReciprocalSwaths('13', '57', '75')</code> holds across-track coordinates 1 and 3 m (Table 7.2).</p>"
        "<p>F3 (open). <code>estimate_pitch</code> does not check its tangent: a shift of 1e300 m at a depth of 1e-10 m overflows to infinity and returns exactly 90°, while <code>estimate_yaw</code> and <code>estimate_latency</code> raise <code>ValueError</code> for the same overflow (Table 7.2).</p>"
        "<p>F4 (limit). The roll fit refuses only an exactly zero spread. Two coordinates one unit in the last place apart give a roll 5.1e-13° below 90° and a vertical offset of −2.3e14 m without a warning. The module documents conditioning as a caller responsibility and sets no threshold, so this is recorded as a limit, not a defect.</p>"
        "<p>NOT_EVALUATED: real or noisy survey data, sloping or feature swath generation, automatic feature matching, coupled biases and order dependence, sound-velocity and refraction effects, lever arms and the instrument correction signs, acquisition-metadata checks, uncertainty of the estimates, and IHO S-44 acceptance (no order, edition or uncertainty inputs are held).</p>",
        "<p>F1 to F3 should be corrected in the module with refusal tests: booleans and text refused as numbers, and the pitch tangent checked as finite like the yaw tangent. A later revision should add a sloping-seabed generator with jointly injected biases so that pitch, yaw and latency are estimated from generated swaths, not from supplied shifts, and a conditioning measure for the roll fit.</p>",
        f"<ul><li>[M] {kit.source_link(PACKAGE + '/patch_test.py')}: the planar patch-test geometry.</li>"
        f"<li>[W] {kit.source_link('docs/domains/subsea/survey_qa/patch_test_example.md')}: derivations, sign conventions and the module's own example.</li>"
        "<li>[N] NOAA Office of Coast Survey, <a href=\"https://nauticalcharts.noaa.gov/publications/docs/standards-and-requirements/fpm/field_procedures_manual_2020.pdf\">Field Procedures Manual (2020)</a>, section 1.5.6.2, pp. 26–28: patch-test line geometries; no equation or value is taken from it.</li>"
        "<li>[L] NIST/SEMATECH e-Handbook of Statistical Methods, <a href=\"https://www.itl.nist.gov/div898/handbook/pmd/section4/pmd431.htm\">section 4.4.3.1, Least Squares</a>.</li>"
        f"<li>[T] {kit.source_link('tests/subsea/survey_qa/test_patch_test.py')}: the module tests.</li>"
        f"<li>[Q] {kit.source_link(SPEC.report_test)}: hand checks, negative control, links and byte rebuild.</li>"
        "<li>[H1] to [H6]: hand calculations in section 5.</li></ul>",
    ]


def build(scratch, output_dir):
    """Write the five deliverables."""
    data = calculate(scratch)
    kit.build(SPEC, data, sections(data), output_dir)


if __name__ == "__main__":
    kit.main(build, __doc__)
