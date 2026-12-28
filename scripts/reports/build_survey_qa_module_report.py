# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the survey_qa module report from committed code.

Revision D covers ``patch_test`` (synthetic MBES patch-test geometry): public
inventory, one synthetic worked example of the roll fit and correction and the
pitch, yaw and latency inverses checked by hand, open findings F2 and F3, and
the NOT_EVALUATED limits. F1 is fixed.
Both --scratch (outside the checkout) and --output-dir must be explicit.
"""
import json
from pathlib import Path
import sys

sys.path.insert(0, str(Path(__file__).resolve().parent))
import module_report_kit as kit  # noqa: E402

PACKAGE = "src/digitalmodel/subsea/survey_qa"
SPEC = kit.ReportSpec(
    slug="survey_qa",
    title="Survey QA (MBES patch test) module analysis",
    subtitle="Synthetic reciprocal-line roll fit and correction, pitch, yaw and latency inverses",
    package=PACKAGE,
    reviewed_revision="f20f55701c1194f46b8d461a9362f83caafd90c9",
    builder="scripts/reports/build_survey_qa_module_report.py",
    report_test="tests/reporting/test_survey_qa_module_report.py",
    sources=[f"{PACKAGE}/patch_test.py"]
            + ["docs/domains/subsea/survey_qa/patch_test_example.md",
               "tests/subsea/survey_qa/test_patch_test.py"],
    changes=[{"revision": "A", "date": "2026-12-26", "change":
              "Initial module report for survey_qa: public inventory of patch_test, one synthetic "
              "worked example (roll fit with one noisy sounding, roll correction, pitch, yaw and "
              "latency) checked by hand, open findings F1 (text and boolean inputs are coerced to "
              "numbers) and F2 (a generated non-positive apparent depth is reported as an invalid "
              "depth_m), and the NOT_EVALUATED limits. The module is unchanged."},
             {"revision": "B", "date": "2026-12-26", "change":
              "Record F3, the exact 90° pitch returned when the shift-to-depth ratio overflows. "
              "List each observed refusal separately. The calculation module is unchanged."},
             {"revision": "C", "date": "2026-12-27", "change":
              "Stop binding __init__, which #2955 made re-export the beam-by-beam, slope-matching and "
              "overlap functions that this report does not review; patch_test, its tests and the "
              "worked-example page stay bound at the same main revision. No reported value changes."},
             {"revision": "D", "date": "2026-12-27", "change":
              "Reject byte-string profiles, mapping keys, text and Boolean observations. Correct the NOAA manual date to "
              "February 2021. The valid synthetic results are unchanged."}],
    readme_intro=("inventories the public functions of `src/digitalmodel/subsea/survey_qa`,\n"
                  "checks the reciprocal-line roll fit and correction and the pitch, yaw and latency\n"
                  "inverses of `patch_test` against hand calculations on one synthetic example, and\n"
                  "records the F1 refusals and open findings F2 and F3. Real-survey calibration and IHO S-44 acceptance are `NOT_EVALUATED`."),
)
INPUTS = {
    "roll": {"across_track_m": [-10.0, -5.0, 0.0, 5.0, 10.0], "depth_m": 20.0, "roll_deg": 0.5,
             "forward_noise_m": [0.01, 0.0, 0.0, 0.0, 0.0]},
    "pitch": {"along_track_shift_m": 0.7, "depth_m": 20.0},
    "yaw": {"along_track_shift_m": 0.5, "first_across_track_m": -10.0, "second_across_track_m": 10.0},
    "latency": {"along_track_shift_m": 0.32, "first_speed_m_s": 6.0, "second_speed_m_s": 2.0},
}


def calculate(scratch):
    """Run the public functions on the synthetic inputs."""
    kit.check_scratch(scratch)
    import math
    from digitalmodel.subsea.survey_qa import (
        ReciprocalSwaths, correct_roll, estimate_latency, estimate_pitch, estimate_roll,
        estimate_yaw, synthetic_roll_swaths,
    )

    ri = INPUTS["roll"]
    pair = synthetic_roll_swaths(ri["across_track_m"], depth_m=ri["depth_m"], roll_deg=ri["roll_deg"],
                                 forward_noise_m=ri["forward_noise_m"])
    roll = estimate_roll(pair)
    corrected = correct_roll(pair, roll.roll_deg)
    wrong_sign = correct_roll(pair, -roll.roll_deg)
    pi, yi, li = INPUTS["pitch"], INPUTS["yaw"], INPUTS["latency"]
    pitch = estimate_pitch(pi["along_track_shift_m"], depth_m=pi["depth_m"])
    yaw = estimate_yaw(yi["along_track_shift_m"], first_across_track_m=yi["first_across_track_m"],
                       second_across_track_m=yi["second_across_track_m"])
    latency = estimate_latency(li["along_track_shift_m"], first_speed_m_s=li["first_speed_m_s"],
                               second_speed_m_s=li["second_speed_m_s"])
    refused = []
    for label, call in (
            ("ReciprocalSwaths mapping keys", lambda: ReciprocalSwaths({1: -10, 2: 10}, (19.9, 20.1), (20.1, 19.9))),
            ("ReciprocalSwaths text profiles", lambda: ReciprocalSwaths("10", "21", "21")),
            ("ReciprocalSwaths byte-string profile", lambda: ReciprocalSwaths((-10, 10), b"20", (20, 20))),
            ("estimate_pitch text shift", lambda: estimate_pitch("0.7", depth_m=20)),
            ("estimate_pitch Boolean depth", lambda: estimate_pitch(0.7, depth_m=True)),
            ("estimate_pitch depth = nan", lambda: estimate_pitch(0.7, depth_m=math.nan)),
            ("estimate_latency equal speeds", lambda: estimate_latency(0.3, first_speed_m_s=2.0,
                                                                         second_speed_m_s=2.0)),
            ("estimate_yaw equal coordinates", lambda: estimate_yaw(0.5, first_across_track_m=3.0,
                                                                     second_across_track_m=3.0)),
            ("ReciprocalSwaths one coordinate", lambda: ReciprocalSwaths((1.0, 1.0), (20.0, 20.0),
                                                                          (20.0, 20.0))),
            ("synthetic_roll_swaths roll = 90", lambda: synthetic_roll_swaths((-1.0, 1.0), depth_m=20.0,
                                                                               roll_deg=90.0))):
        try:
            call()
        except ValueError:
            refused.append(label)
    # F2: a valid depth_m and roll_deg whose apparent depth y*tan(r) exceeds depth.
    try:
        synthetic_roll_swaths((-10.0, 10.0), depth_m=20.0, roll_deg=89.99)
        f2 = "accepted"
    except ValueError as exc:
        f2 = str(exc)
    # F3: both inputs are finite, but shift / depth overflows before division by two.
    f3_inputs = {"along_track_shift_m": 1e308, "depth_m": 1e-308}
    return kit.canonical({
        "inputs": INPUTS,
        "roll": {"roll_deg": roll.roll_deg, "vertical_offset_m": roll.vertical_offset_m,
                 "fit_rmse_m": roll.fit_rmse_m, "sample_count": roll.sample_count,
                 "forward_depth_m": pair.forward_depth_m, "reverse_depth_m": pair.reverse_depth_m},
        "corrected": {"forward_depth_m": corrected.forward_depth_m,
                      "reverse_depth_m": corrected.reverse_depth_m,
                      "max_abs_mismatch_m": max(abs(a - b) for a, b in zip(
                          corrected.forward_depth_m, corrected.reverse_depth_m))},
        "wrong_sign_max_abs_mismatch_m": max(abs(a - b) for a, b in zip(
            wrong_sign.forward_depth_m, wrong_sign.reverse_depth_m)),
        "pitch_deg": pitch,
        "yaw_deg": yaw,
        "latency_s": latency,
        "refused": refused,
        "f2_message": f2,
        "f3": {**f3_inputs, "pitch_deg": estimate_pitch(**f3_inputs)},
    })


def sections(data):
    """The ten section bodies."""
    import math

    ro, co = data["roll"], data["corrected"]
    tan_r = math.tan(math.radians(0.5))
    numbers = kit.number_rows([
        ("Fitted roll bias", f'{ro["roll_deg"]:.6f}', "deg", "[P, H1]"),
        ("Fitted vertical offset a", f'{ro["vertical_offset_m"]:.6f}', "m", "[P, H1]"),
        ("Fit RMS of dz about the line", f'{ro["fit_rmse_m"]:.6f}', "m", "[P, H1]"),
        ("Sample count", str(ro["sample_count"]), "dimensionless", "[P, H1]"),
        ("Largest forward − reverse mismatch after correction", f'{co["max_abs_mismatch_m"]:.6f}', "m", "[P, H2]"),
        ("Same with the wrong-sign correction", f'{data["wrong_sign_max_abs_mismatch_m"]:.6f}', "m", "[P, H2]"),
        ("Pitch bias, 0.7 m shift at 20 m", f'{data["pitch_deg"]:.6f}', "deg", "[P, H3]"),
        ("Yaw bias, 0.5 m shift, y −10 and +10 m", f'{data["yaw_deg"]:.6f}', "deg", "[P, H4]"),
        ("Latency, 0.32 m shift, 6 and 2 m/s", f'{data["latency_s"]:.6f}', "s", "[P, H5]"),
    ])
    inv = kit.inventory(PACKAGE, [
        ("patch_test", "across-track m, depths m positive down, roll deg; shifts m, depth m, speeds m/s "
                       "→ roll, pitch, yaw deg, vertical offset and fit RMS m, latency s"),
    ])
    f3 = data["f3"]
    corrected_rows = [(f"{y:g}", f"{zf:.6f}", f"{zr:.6f}", f"{zf - zr:.6f}") for y, zf, zr in zip(
        INPUTS["roll"]["across_track_m"], co["forward_depth_m"], co["reverse_depth_m"])]
    return [
        f"<p>The public functions of <code>survey_qa.patch_test</code> reproduce independent hand values for one synthetic patch test. With one 0.010 m sounding error on the forward line, the roll fit returns {ro['roll_deg']:.6f}° against the injected 0.5°, a vertical offset of {ro['vertical_offset_m']:.6f} m and a fit RMS of {ro['fit_rmse_m']:.6f} m [H1]; the shift of the roll value is the least-squares effect of that error, not a fitting fault. <code>correct_roll</code> removes the opposing roll terms and leaves a largest mismatch of {co['max_abs_mismatch_m']:.6f} m, while the wrong sign leaves {data['wrong_sign_max_abs_mismatch_m']:.6f} m [H2]. Pitch {data['pitch_deg']:.6f}° [H3], yaw {data['yaw_deg']:.6f}° [H4] and latency {data['latency_s']:.6f} s [H5] match the closed-form inverses at relative 1e-12.</p>"
        "<p>F1 is fixed. Two findings remain open. "
        "F2 concerns an error message that attributes a non-positive apparent depth to the input depth. "
        f"F3 shows that an overflowing shift-to-depth ratio gives a pitch of exactly {f3['pitch_deg']}°."
        " Real-survey calibration, feature matching and IHO S-44 acceptance are NOT_EVALUATED.</p>",
        f"<p>The reviewed baseline for revisions A to C is <code>{SPEC.reviewed_revision}</code>. The source register binds the revised inputs and code for revision D. The package estimates multibeam echo-sounder (MBES) patch-test biases from a planar model of the line geometries of the NOAA Field Procedures Manual (February 2021), section 1.5.6.2, as cited by the module [N]; the manual itself is not re-read in this report. The relations are the module's own derivations, documented in [W]. This revision covers every public function and class of <code>patch_test</code>; <code>__init__</code> [I] re-exports them and the public names of <code>survey</code>, <code>contours</code>, <code>overlap</code>, <code>swath</code> and <code>yaw_lines</code>, which this revision does not review, so the manifest does not bind it.</p>{inv}",
        "<p>All inputs are synthetic; none is a field recommendation or an acquisition limit.</p>"
        + kit.table(["Input", "Value and units", "Basis"], [
            ("Roll profiles", "across-track y = −10, −5, 0, 5, 10 m in one shared frame; flat bottom at 20 m; injected roll 0.5°", "Synthetic, as in [W]"),
            ("Roll sounding error", "forward line +0.010 m at y = −10 m, all other soundings exact", "Synthetic"),
            ("Pitch", "reciprocal nadir shift 0.7 m at a common depth of 20 m", "Synthetic"),
            ("Yaw", "shift x_first − x_second = 0.5 m; reported y_first = −10 m, y_second = +10 m", "Synthetic"),
            ("Latency", "shift 0.32 m; first speed 6 m/s, second speed 2 m/s, same heading", "Synthetic"),
        ], "Table 3.1. Synthetic inputs of the worked example."),
        "<p>[P] Roll: z_f = d + y tan r + n_f and z_r = d − y tan r + n_r; dz = z_f − z_r is fitted by ordinary least squares to dz = a + b y [L], b = Σ(y − ȳ)(dz − mean dz)/Σ(y − ȳ)², a = mean dz − b ȳ, and r̂ = atan(b/2). The fit RMS is √(Σ e²/n) of the residuals e = dz − a − b y. <code>correct_roll</code> sets z_f − y tan r̂ and z_r + y tan r̂ and keeps the offset a. Pitch: dx = 2 d tan p, p = atan(dx/(2 d)). Yaw: dx = (y_second − y_first) tan h. Latency: dx = (v_first − v_second) t. Angles in degrees, principal tangent branch [W].</p>",
        f"<p>[H1] ȳ = 0 and Σy² = 100 + 25 + 0 + 25 + 100 = 250 m². dz = 2 y tan 0.5° + n with n = (0.010, 0, 0, 0, 0) m. Then b = 2 tan 0.5° + Σ y n/250 = 2 × {tan_r:.10f} − 0.100/250 = {2 * tan_r - 0.0004:.10f}, so r̂ = atan({tan_r - 0.0002:.10f}) = {math.degrees(math.atan(tan_r - 0.0002)):.6f}°. a = mean dz = 0.010/5 = 0.002000 m. The residuals e = n − 0.002 + 0.0004 y are 0.004, −0.004, −0.002, 0, 0.002 m; Σe² = 40 × 10⁻⁶ m², and the RMS is √(8 × 10⁻⁶) = 0.002828 m. With n = 5 and two fitted parameters, the RMS has three residual degrees of freedom; it describes the fit, not survey accuracy.</p>"
        f"<p>[H2] tan r̂ = tan 0.5° − 0.0002, so the corrected depths are z_f = 20 + n + 0.0002 y and z_r = 20 − 0.0002 y; their difference is a + e = n + 0.0004 y, largest 0.010 − 0.004 = 0.006000 m at y = −10 m. The wrong sign leaves 4 y tan 0.5° − 0.0004 y + n, largest in magnitude at y = 10 m: 40 × {tan_r:.10f} − 0.004 = {40 * tan_r - 0.004:.6f} m.</p>"
        + kit.table(["y (m)", "Corrected z_f (m)", "Corrected z_r (m)", "z_f − z_r (m)"], corrected_rows,
                    "Table 5.1. Roll-corrected profiles; z_f − z_r equals a + e of H1.")
        + f"<p>[H3] p = atan(0.7/(2 × 20)) = atan(0.0175) = {math.degrees(math.atan(0.0175)):.6f}°.</p>"
        f"<p>[H4] h = atan(0.5/(10 − (−10))) = atan(0.025) = {math.degrees(math.atan(0.025)):.6f}°.</p>"
        "<p>[H5] t = 0.32/(6 − 2) = 0.080000 s.</p>",
        "<p>The report test [Q] compares the delivered results and a fresh run with H1 to H5 at relative 1e-12 (absolute 1e-15 m for the near-zero mismatch). A negative control regenerates a consistent report with a wrong roll value and requires the hand checks to fail. Two clean builds must give identical bytes, every manifest digest is read back, and the checks bind both the reviewed baseline and the revised sources [T, Q].</p>"
        "<p>The builder observed refusals for these inputs.</p><ul>"
        + "".join(f"<li>{html_escape(label)}</li>" for label in data["refused"])
        + "</ul>",
        "<p>Every cell is formatted from the canonical results; values carry 13 significant digits in <a href=\"results.json\">results.json</a>.</p>"
        + kit.table(["Quantity", "Value", "Unit", "Source"], numbers, "Table 7.1. Numbers in this report with their sources (section 10)."),
        "<p>F1 (fixed). Each profile must be a one-dimensional sequence of finite real observations. "
        "The patch test rejects mappings and byte strings before iteration. Text and Boolean observations "
        "also raise <code>ValueError</code> before the geometry calculation [P, T].</p>"
        f"<p>F2 (open, message only). <code>synthetic_roll_swaths((-10, 10), depth_m=20, roll_deg=89.99)</code> raises <code>ValueError(\"{html_escape(data['f2_message'])}\")</code>: depth_m = 20 m is valid, and the non-positive value is the generated apparent depth d − y tan r. The refusal is correct; the message names the wrong quantity. The same message comes from <code>correct_roll</code> when a correction drives a depth to zero or below.</p>"
        f"<p>F3 (open). For a synthetic shift of {f3['along_track_shift_m']:g} m and depth of "
        f"{f3['depth_m']:g} m, <code>estimate_pitch</code> returns exactly {f3['pitch_deg']}° [P, Q]. "
        "Both inputs are finite and the depth is positive. In <code>shift / depth / 2</code>, "
        "the first division overflows to positive infinity. Halving infinity leaves infinity, "
        "so <code>atan</code> returns π/2 without raising an error. For a finite ratio the "
        "principal pitch lies strictly between −90° and 90° [W]. The endpoint gives no usable "
        "pitch estimate. The calculation should reject a non-finite tangent before taking "
        "the inverse, as <code>estimate_yaw</code> does.</p>"
        "<p>Observation, not a defect: <code>estimate_latency</code> divides by v_first − v_second without a conditioning check, so speeds of 2 and 2.0000000000000004 m/s give a latency of order 10¹⁵ s. The module documents that near-identical speeds or lever arms amplify noise and sets no threshold [W].</p>"
        "<p>NOT_EVALUATED in this patch_test report: real or recorded survey data, automatic feature matching, sloping or feature swath generation, jointly injected or coupled offsets and the order of the calibration steps, ray tracing, sound velocity, heave, time synchronisation and acquisition metadata, instrument corrector signs, and IHO S-44 acceptance (no order, edition or total propagated uncertainty input is present). The NOAA manual and the NIST least-squares page are cited as the module cites them and are not re-read here.</p>",
        "<p>A later revision should recheck F2 and F3 after changes to apparent-depth "
        "diagnostics and pitch overflow handling. The coupled survey example [W] covers "
        "slope contours, matched targets and coupled offsets separately.</p>",
        f"<ul><li>[P] {kit.source_link(PACKAGE + '/patch_test.py')}: swaths, roll fit and correction, pitch, yaw and latency.</li>"
        f"<li>[I] {kit.source_link(PACKAGE + '/__init__.py')}: public re-exports, linked but not bound by the manifest.</li>"
        f"<li>[W] {kit.source_link('docs/domains/subsea/survey_qa/patch_test_example.md')}: derivations, sign conventions and limits.</li>"
        "<li>[N] NOAA, Field Procedures Manual (February 2021), section 1.5.6.2, pp. 26–28, as cited by [P]: <a href=\"https://nauticalcharts.noaa.gov/publications/docs/standards-and-requirements/fpm/field_procedures_manual_2020.pdf\">nauticalcharts.noaa.gov</a>.</li>"
        "<li>[L] NIST/SEMATECH e-Handbook of Statistical Methods, section 4.4.3.1, Least Squares, as cited by [P]: <a href=\"https://www.itl.nist.gov/div898/handbook/pmd/section4/pmd431.htm\">itl.nist.gov</a>.</li>"
        f"<li>[T] {kit.source_link('tests/subsea/survey_qa/test_patch_test.py')}: the module's own tests.</li>"
        f"<li>[Q] {kit.source_link(SPEC.report_test)}: hand checks, negative control, links and byte rebuild.</li>"
        "<li>[H1] to [H5]: hand calculations in section 5.</li></ul>",
    ]


def html_escape(text):
    import html

    return html.escape(text)


def build(scratch, output_dir):
    """Write the five deliverables."""
    data = calculate(scratch)
    kit.build(SPEC, data, sections(data), output_dir)
    # The reviewed main commit holds revisions A–C. Keep its source hashes
    # separate from the files delivered alongside revision D after a squash.
    path = Path(output_dir) / "manifest.json"
    manifest = json.loads(path.read_text(encoding="utf-8"))
    manifest["reviewed_source_revision_role"] = "baseline for revisions A to C"
    manifest["baseline_sources"] = {
        f"{PACKAGE}/patch_test.py": "82323456528d332026429508585b250e34ae3c16fb379c8a26d39e1087a36d17",
        "docs/domains/subsea/survey_qa/patch_test_example.md":
            "21e3b205a148fcc539894927c9f6d1c415bdf162a204d235e18128069270c31e",
        "tests/subsea/survey_qa/test_patch_test.py":
            "e1fdab1f600945bfd7e2020b23067bb3b38636f3ad9c53e497e5ffd38235ad35",
    }
    path.write_text(kit.json_text(manifest), encoding="utf-8", newline="\n")


if __name__ == "__main__":
    kit.main(build, __doc__)
