# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Build the revision A survey_qa HTML report from synthetic reciprocal lines."""

from dataclasses import asdict
from pathlib import Path
import sys

sys.path.insert(0, str(Path(__file__).resolve().parent))
import module_report_kit as kit  # noqa: E402

PACKAGE = "src/digitalmodel/subsea/survey_qa"
GEOMETRY = "docs/domains/subsea/survey_qa/patch_test_example.md"
TESTS = "tests/subsea/survey_qa/test_patch_test.py"
SPEC = kit.ReportSpec(
    slug="survey_qa",
    title="Subsea survey QA module analysis",
    subtitle="Multibeam echo sounder patch test · Synthetic reciprocal lines · Revision A",
    package=PACKAGE,
    reviewed_revision="82b4d98fd3ae8d0f1003076ec9d3987c0761ae9b",
    builder="scripts/reports/build_survey_qa_module_report.py",
    report_test="tests/reporting/test_survey_qa_module_report.py",
    sources=[f"{PACKAGE}/__init__.py", f"{PACKAGE}/patch_test.py", GEOMETRY, TESTS],
    changes=[{
        "revision": "A", "date": "2026-12-26",
        "change": "Inventory the public API and check a synthetic roll fit by hand "
                  "to separate angular bias from a persistent depth offset.",
    }],
    readme_intro=(
        "covers the public API of `digitalmodel.subsea.survey_qa` and checks a\n"
        "three-station roll estimate and correction against hand calculations.\n"
        "The vertical offset remains after correction. Finding F1 on Boolean inputs\n"
        "is open. Field calibration and IHO S-44 acceptance are `NOT_EVALUATED`."
    ),
)


def calculate(scratch):
    """Use literal depths so that the swath generator cannot cancel a fit error."""
    work = kit.check_scratch(scratch)
    from digitalmodel.subsea.survey_qa import ReciprocalSwaths, correct_roll, estimate_roll

    pair = ReciprocalSwaths(
        across_track_m=(-8, 0, 8),
        forward_depth_m=(19.95, 20.02, 20.15),
        reverse_depth_m=(20.05, 19.98, 19.85),
    )
    fit = estimate_roll(pair)
    corrected = correct_roll(pair, fit.roll_deg)
    data = {
        "synthetic_swaths": asdict(pair),
        "estimate": asdict(fit),
        "corrected_swaths": asdict(corrected),
        "iho_s44_acceptance": "NOT_EVALUATED",
    }
    (work / "calculation.json").write_text(kit.json_text(data), encoding="utf-8")
    return kit.canonical(data)


def profiles(pair, caption):
    rows = [
        (f"{y:g}", f"{forward:.3f}", f"{reverse:.3f}", f"{forward - reverse:.3f}")
        for y, forward, reverse in zip(
            pair["across_track_m"], pair["forward_depth_m"], pair["reverse_depth_m"], strict=True
        )
    ]
    return kit.table(["Across track y (m)", "Forward (m)", "Reverse (m)", "Forward − reverse (m)"],
                     rows, caption)


def sections(data):
    fit = data["estimate"]
    inventory = kit.inventory(PACKAGE, [(
        "patch_test",
        "ReciprocalSwaths holds y and both depth arrays in m. The generator takes depth and "
        "optional noise in m and roll in degrees. Correction takes swaths and roll in degrees. "
        "Both return swaths. The roll fit returns RollEstimate (degrees, offset and RMS in m, "
        "sample count). Feature shifts in m with speeds in m/s give latency in s. With depth "
        "or signed transverse positions in m they give pitch or yaw in degrees.",
    )])
    results = kit.number_rows([
        ("Roll bias", fit["roll_deg"], "°", "estimate_roll / H1"),
        ("Vertical offset", fit["vertical_offset_m"], "m", "estimate_roll / H1"),
        ("Fit RMSE", fit["fit_rmse_m"], "m", "estimate_roll / H2"),
        ("Matched stations", fit["sample_count"], "count", "Table 3.1"),
    ], digits=6)
    return [
        f"<p>Keep the datum check open. Removing the fitted {fit['roll_deg']:.6f}° roll bias "
        f"from the synthetic lines leaves a mean depth difference of {fit['vertical_offset_m']:.3f} m. "
        f"The {fit['fit_rmse_m']:.6f} m root mean square error (RMSE) describes scatter around "
        "the fitted line. Survey acceptance and margin are not established because the survey "
        "order and uncertainty budget are missing.</p>"
        "<p>Screening result. Verify with a qualified engineer before use.</p>",

        f"<p>Reviewed revision <code>{SPEC.reviewed_revision}</code>. "
        f"The {kit.source_link(PACKAGE + '/__init__.py', 'package exports')} cover planar "
        "patch tests. Only the roll estimate and profile correction are exercised here. "
        "Parameter names below omit defaults and keyword-only markers.</p>"
        + inventory + '<p class="caption">Table 2.1. Public API and source lines.</p>'
        "<p>Latency uses same-heading passes at different positive speeds. Pitch uses reciprocal "
        "nadir passes after timing correction. Yaw uses adjacent parallel lines at equal speed "
        "after pitch and roll correction. All three require a matched feature and signed "
        "along-track shift x₁ − x₂ [G].</p>",

        "<p>Assume equal speeds, reciprocal headings and a flat bed. Both passes use one "
        "across-track axis and positive-down depths relative to a common datum. The three "
        "synthetic pairs include a vertical discrepancy and a centre departure.</p>"
        + profiles(data["synthetic_swaths"], "Table 3.1. Prescribed depths and signed differences."),

        "<p>Opposing apparent slopes give Δz = a + 2y tan(r), where a is the vertical offset "
        "and r the roll bias [G]. Ordinary least squares fits an intercept and slope b [L]. "
        "The correction subtracts y tan(r) from forward depths and adds it to reverse depths. "
        "The estimate uses the common frame. A sensor correction needs a separate sign convention.</p>",

        "<p>[H1] The stations are equally spaced about zero, so the centre observation has "
        "zero leverage on the slope. The end differences give b = (0.30 − (−0.10))/16 = 0.025. "
        "Hence r = atan(0.025/2) = 0.716160°. The intercept is the mean difference "
        "(−0.10 + 0.04 + 0.30)/3 = 0.080 m.</p>"
        "<p>[H2] Fitted differences are −0.12, 0.08 and 0.28 m. Residuals are 0.02, −0.04 "
        "and 0.02 m. RMSE = √((0.02² + 0.04² + 0.02²)/3) = 0.028284 m.</p>"
        "<p>[H3] The angular terms y × 0.0125 are −0.10, 0 and 0.10 m. At −8 m the corrected "
        "depths are 19.95 + 0.10 = 20.05 m and 20.05 − 0.10 = 19.95 m. The opposite end "
        "gives the same pair. The centre stays fixed. The gaps average (0.10 + 0.04 + 0.10)/3 "
        "= 0.080 m.</p>",

        "<p>The report test [Q] checks the fresh and delivered values against H1–H3 within "
        "1 × 10⁻¹² absolute in degrees or metres, with an exact count. This tolerance covers "
        "rounding only. A reversed roll sign in a regenerated report must fail the hand check.</p>",

        kit.table(["Quantity", "Value", "Unit", "Basis"], results,
                  "Table 7.1. Fit to forward minus reverse depths.")
        + profiles(data["corrected_swaths"], "Table 7.2. Corrected profiles from correct_roll [H3]."),

        "<p>F1 (open). The scalar conversion in <code>patch_test._finite</code> treats a Boolean "
        "as a measurement. <code>estimate_latency(True, first_speed_m_s=6, second_speed_m_s=2)</code> "
        "returns 0.25 s because True becomes 1 m. A flag in a shift column can therefore "
        "produce a plausible timing bias.</p>"
        "<p>F2 (open). The remaining depth gap has no established cause. The fit cannot "
        "separate a datum difference from a constant measurement bias. Two distinct stations "
        "suffice for a fit but leave no residual degrees of freedom.</p>"
        f"<p>IHO S-44 acceptance is <strong>{data['iho_s44_acceptance']}</strong>. No edition, "
        "order or propagated uncertainty is supplied. Field calibration, feature matching, "
        "sound-speed effects and coupled timing and attitude errors are NOT_EVALUATED.</p>",

        "<p>Reject Boolean measurements before conversion and add a regression check for F1. "
        "For field use, verify time alignment, line orientation, datum and environmental "
        "corrections against acquisition records. Establish the governing survey order and "
        "uncertainty budget before comparing with an accuracy limit.</p>",

        f"<ul><li>[G] {kit.source_link(GEOMETRY, 'Patch-test geometry and sign conventions')}, "
        "revision 1. NOAA Field Procedures Manual (2020), §1.5.6.2, pp. 26–28 supplies the line "
        "geometry. The repository derives the planar equations.</li>"
        f"<li>[L] {kit.source_link(PACKAGE + '/patch_test.py', 'Roll fit')} cites NIST/SEMATECH "
        "e-Handbook §4.4.3.1, Least Squares (online edition accessed 2026-10-19). "
        "Both source locators follow repository records.</li>"
        f"<li>{kit.source_link(TESTS, 'Existing geometry tests')}</li>"
        f"<li>[Q] {kit.source_link(SPEC.report_test, 'Independent arithmetic and delivery tests')}</li></ul>",
    ]


def build(scratch, output_dir):
    data = calculate(scratch)
    kit.build(SPEC, data, sections(data), output_dir)


if __name__ == "__main__":
    kit.main(build, __doc__)
