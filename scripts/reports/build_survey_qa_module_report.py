# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the survey_qa HTML module report from synthetic reciprocal swaths."""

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
    title="Survey QA module analysis",
    subtitle="Revision A · Multibeam echo sounder patch test on synthetic reciprocal lines",
    package=PACKAGE,
    reviewed_revision="df44b175633c5dba1d584c8cc4b9e700e49a73d2",
    builder="scripts/reports/build_survey_qa_module_report.py",
    report_test="tests/reporting/test_survey_qa_module_report.py",
    sources=[f"{PACKAGE}/__init__.py", f"{PACKAGE}/patch_test.py", GEOMETRY, TESTS],
    changes=[{
        "revision": "A",
        "date": "2026-12-26",
        "change": "Inventory the public API and check the roll fit and correction by hand "
                  "to distinguish angular bias from a vertical offset. Record open finding F1.",
    }],
    readme_intro=(
        "lists the public API of `src/digitalmodel/subsea/survey_qa` and checks\n"
        "a synthetic roll fit against three pairs of depths worked by hand. The correction\n"
        "leaves a vertical offset. Finding F1 on Boolean depth input remains open.\n"
        "Real survey acceptance is `NOT_EVALUATED`."
    ),
    inventory_modules=[(
        "patch_test",
        "ReciprocalSwaths holds matched positions and depths (m). synthetic_roll_swaths "
        "takes positions, depth and optional noise (m) plus roll (°). estimate_roll returns "
        "a RollEstimate with bias (°), offset and fit RMSE (m), and sample count. "
        "correct_roll takes the swaths and bias (°) and returns adjusted swaths. "
        "A signed shift (m) with speeds (m/s), depth (m) or across-track positions (m) "
        "gives latency (s), pitch (°) or yaw (°), respectively.",
    )],
)


def calculate(scratch):
    """Fit literal profiles so the swath generator cannot determine the answer."""
    from digitalmodel.subsea.survey_qa import (
        ReciprocalSwaths, correct_roll, estimate_pitch, estimate_roll,
    )

    kit.check_scratch(scratch)
    pair = ReciprocalSwaths(
        across_track_m=(-5, 5, 15),
        forward_depth_m=(20, 20.875, 21),
        reverse_depth_m=(20.25, 19.75, 19.25),
    )
    fit = estimate_roll(pair)
    corrected = correct_roll(pair, fit.roll_deg)
    return kit.canonical({
        "synthetic_swaths": asdict(pair),
        "fit": asdict(fit),
        "corrected_swaths": asdict(corrected),
        "boolean_depth_probe_deg": estimate_pitch(1.0, depth_m=True),
        "survey_acceptance": "NOT_EVALUATED",
    })


def profiles(pair, caption):
    """Show signed depth differences in the same frame before and after correction."""
    rows = [
        (f"{y:g}", f"{f:.3f}", f"{r:.3f}", f"{f - r:+.3f}")
        for y, f, r in zip(
            pair["across_track_m"], pair["forward_depth_m"], pair["reverse_depth_m"],
            strict=True,
        )
    ]
    return kit.table(
        ["Across track y (m)", "Forward depth (m)", "Reverse depth (m)", "Forward − reverse (m)"],
        rows, caption,
    )


def sections(data):
    fit = data["fit"]
    results = kit.number_rows([
        ("Matched pairs", fit["sample_count"], "count", "Table 3.1"),
        ("Roll bias", fit["roll_deg"], "°", "[H1]"),
        ("Vertical offset at y = 0", fit["vertical_offset_m"], "m", "[H2]"),
        ("Fit RMSE", fit["fit_rmse_m"], "m", "[H2]"),
    ], digits=6)
    return [
        f"<p>The synthetic roll bias is <strong>{fit['roll_deg']:+.6f}°</strong>. Removing it "
        f"leaves a fitted vertical offset of {fit['vertical_offset_m']:.3f} m. "
        "The hand calculation reproduces both values. The remaining depth differences "
        "require separate review before the two profiles can be combined. "
        f"Survey acceptance is <strong>{data['survey_acceptance']}</strong>.</p>"
        "<p>Screening result. Verify with a qualified engineer before use.</p>",

        f"<p>Revision A reviews <code>digitalmodel.subsea.survey_qa</code> at "
        f"<code>{SPEC.reviewed_revision}</code>. The package estimates biases in a planar "
        "model. Only the roll fit and its profile correction are worked below. "
        "The other estimators use feature shifts supplied by the caller.</p>"
        + kit.inventory(SPEC.package, SPEC.inventory_modules)
        + '<p class="caption">Table 2.1. Public API exported by the package. '
          'The source link gives the keyword-only arguments and defaults.</p>',

        "<p>Assume equal speeds, opposite headings and a flat bottom. Depths increase "
        "downwards from a common datum. Both runs use the same signed across-track axis. "
        "The three matched pairs are synthetic inputs chosen to leave a visible mismatch "
        "after correction. They were entered directly without the swath generator.</p>"
        + profiles(data["synthetic_swaths"], "Table 3.1. Synthetic depths before correction."),

        "<p>Let Δz be forward depth minus reverse depth. Opposite headings give angular "
        "terms +y tan(r) and −y tan(r). Their difference doubles the slope. "
        "<code>estimate_roll</code> uses least squares to fit Δz = a + b × y, where a is the "
        "vertical offset and b = 2 tan(r). The fit error is the root mean square of "
        "the residuals about this line, with one term per pair.</p>"
        "<p><code>correct_roll</code> subtracts y tan(r) from forward depth and adds it "
        "to reverse depth. The estimated sign applies in this common frame [G].</p>",

        "<p>[H1] The three y values are equally spaced. Relative to their mean of 5 m, "
        "the centre point contributes zero to the slope numerator. The outer differences give "
        "b = (1.75 − (−0.25)) / 20 = 0.10. Thus r = atan(0.10 / 2) = +2.862405°.</p>"
        "<p>[H2] The mean difference is (−0.25 + 1.125 + 1.75) / 3 = 0.875 m. "
        "The intercept is a = 0.875 − 0.10 × 5 = 0.375 m. The fitted differences "
        "are (−0.125, 0.875, 1.875) m. Subtracting them from the observations gives "
        "(−1, 2, −1) / 8 m, so RMSE = √((1 + 4 + 1) / 3) / 8 = 0.176777 m.</p>"
        "<p>[H3] With tan(r) = 0.05, the forward corrections are (+0.25, −0.25, −0.75) m. "
        "The reverse corrections have the opposite signs. The reverse depths become "
        "20 m throughout. The forward depths become (20.25, 20.625, 20.25) m.</p>",

        "<p>The report test [Q] checks the stored results and a fresh run against [H1] "
        "to [H3] with relative tolerance 10⁻¹² for numerical rounding and exact counts. "
        "A second build with the roll sign reversed must fail the hand check, even when "
        "its page and manifest agree. Two unmodified builds must match the delivered bytes.</p>",

        kit.table(["Quantity", "Value", "Unit", "Hand check"], results,
                  "Table 7.1. RollEstimate from the three raw pairs.")
        + profiles(data["corrected_swaths"], "Table 7.2. Depths after angular correction [H3].")
        + "<p>The outer differences now match. The centre difference still exceeds the "
          "fitted offset by 0.250 m. A single vertical shift cannot remove this residual.</p>",

        "<p><strong>F1 (open).</strong> The scalar validator converts inputs to float. "
        "A Boolean flag therefore counts as a measurement. The diagnostic call "
        "<code>estimate_pitch(1.0, depth_m=True)</code> treats True as 1 m and returns "
        f"{data['boolean_depth_probe_deg']:.6f}° instead of rejecting the flag. "
        "Callers should exclude Boolean observations before estimation.</p>"
        "<p><strong>NOT_EVALUATED</strong> covers acquisition metadata, feature matching, "
        "sound velocity, instrument correction signs and field accuracy. The fit RMSE "
        "measures scatter about the fitted line. Two distinct points alone would fit "
        "exactly without any residual degrees of freedom. Survey acceptance under IHO S-44 "
        "and any margin are not established because no survey order, applicable edition "
        "or propagated uncertainties are supplied.</p>",

        "<p>Review the scalar input contract and add rejection tests for flags across "
        "the estimators. Resolve the vertical datum independently before interpreting "
        "a remaining depth difference as a survey error.</p>",

        f"<ul><li>[G] {kit.source_link(GEOMETRY, 'Patch-test geometry and sign conventions')}, "
        "revision 1, Basis and geometry. The synthetic observations and [H1] to [H3] "
        "originate in this report.</li>"
        f"<li>{kit.source_link(PACKAGE + '/patch_test.py', 'Planar model and input validation')} "
        f"and {kit.source_link(TESTS, 'package tests')}.</li>"
        f"<li>[Q] {kit.source_link(SPEC.report_test, 'Independent checks and delivery tests')}.</li></ul>"
        "<h3>Continual improvement</h3><p>Extend the synthetic study to coupled timing "
        "and angular biases with known uncertainty, then compare recovered biases with "
        "independent calibration observations.</p>",
    ]


def build(scratch, output_dir):
    data = calculate(scratch)
    kit.build(SPEC, data, sections(data), output_dir)


if __name__ == "__main__":
    kit.main(build, __doc__)
