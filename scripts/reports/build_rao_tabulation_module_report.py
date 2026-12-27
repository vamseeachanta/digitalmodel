# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the hydrodynamics/rao_tabulation module report (#8003) from committed code.

Both --scratch (outside the checkout) and --output-dir must be explicit.
Only public package functions run; no diffraction solver is run.
"""
import html
from pathlib import Path
import sys

sys.path.insert(0, str(Path(__file__).resolve().parent))
import module_report_kit as kit  # noqa: E402

PACKAGE = "src/digitalmodel/hydrodynamics/rao_tabulation"
SPEC = kit.ReportSpec(
    slug="rao_tabulation",
    title="RAO tabulation module analysis",
    subtitle="Bilinear RAO lookup by period or frequency and heading, and the low-frequency screen",
    package=PACKAGE,
    reviewed_revision="99c38bcff69f26bfd14245033500eebc3655d697",
    builder="scripts/reports/build_rao_tabulation_module_report.py",
    report_test="tests/reporting/test_rao_tabulation_module_report.py",
    sources=[f"{PACKAGE}/{name}.py" for name in ("__init__", "reliability", "workflow")]
            + ["src/digitalmodel/hydrodynamics/interpolator.py",
               "tests/hydrodynamics/test_rao_tabulation_workflow.py",
               "tests/hydrodynamics/rao_tabulation/test_reliability.py",
               "tests/hydrodynamics/rao_tabulation/test_query_validation_8003.py",
               "src/digitalmodel/base_configs/modules/rao_tabulation/rao_tabulation.yml"],
    changes=[{"revision": "A", "date": "2026-12-25", "change":
              "Initial module report for #8003: API inventory, a synthetic two-by-two RAO table "
              "interpolated by hand (amplitude bilinear, phase through its unit phasor), the router "
              "peak, the low-frequency screen, fix F1 (booleans refused as periods, frequencies, "
              "headings and axis values) and open findings F2 to F4."},
             {"revision": "B", "date": "2026-12-26", "change":
              "Reject booleans in single-element NumPy arrays (F1) and preserve existing "
              "CSV results unless the caller enables replacement, also through the packaged "
              "engine default (F3)."}],
    readme_intro=("inventories the public API of\n"
                  "`src/digitalmodel/hydrodynamics/rao_tabulation`, checks the workflow lookup and\n"
                  "the low-frequency screen against hand calculations and records fixes F1 and F3. Open\n"
                  "findings cover heading wrap (F2) and local paths (F4). All inputs are synthetic.\n"
                  "Diffraction results and physical validation are `NOT_EVALUATED`."),
)
TWO_PI = 6.283185307179586
DATABASE = {
    "vessel_name": "Synthetic",
    "frequencies_rad_s": [0.5, 1.0],
    "headings_deg": [0.0, 90.0],
    # [frequency][heading][surge, sway, heave, roll, pitch, yaw]
    "amplitudes": [[[0, 0, 1.0, 0, 0, 0], [0, 0, 2.0, 0, 0, 0]],
                   [[0, 0, 3.0, 0, 0, 0], [0, 0, 4.0, 0, 0, 0]]],
    "phases_deg": [[[0, 0, 0.0, 0, 0, 0], [0, 0, 0.0, 0, 0, 0]],
                   [[0, 0, 90.0, 0, 0, 0], [0, 0, 90.0, 0, 0, 0]]],
}
QUERIES = [
    {"frequency_rad_s": 0.75, "heading_deg": 45.0},
    {"period_s": TWO_PI / 0.6, "heading_deg": 30.0},
]
WRAP_HEADINGS = [45.0 * k for k in range(8)]
WRAP_QUERY_DEG = 350.0
SCREEN = {"minimum_frequency_rad_s": 0.3, "basis": "synthetic dataset policy (report #8003)",
          "frequencies_rad_s": [0.2, 0.3, 0.5]}
INPUTS = {"database": DATABASE, "queries": QUERIES, "wrap_headings_deg": WRAP_HEADINGS,
          "wrap_query_deg": WRAP_QUERY_DEG, "screen": SCREEN}


def _refused(call):
    try:
        call()
    except ValueError as exc:
        return str(exc)
    return "accepted"


def calculate(scratch):
    """Run the public functions on the synthetic inputs."""
    import csv
    import copy

    import numpy as np

    from digitalmodel.hydrodynamics.interpolator import CoefficientsInterpolator
    from digitalmodel.hydrodynamics.models import MatrixDOF, RAOData
    from digitalmodel.hydrodynamics.rao_tabulation import workflow
    from digitalmodel.hydrodynamics.rao_tabulation.reliability import ScreeningPolicy, annotate_rows

    run_dir = kit.check_scratch(scratch)
    cfg = {"basename": "report", "_config_dir_path": str(run_dir),
           "rao_tabulation": {"rao_database": copy.deepcopy(DATABASE), "query_points": copy.deepcopy(QUERIES),
                              "interpolation_method": "linear", "output_dir": "out"}}
    summary = workflow.router(cfg)["rao_tabulation"]
    with (run_dir / "out" / "report_rao.csv").open(newline="", encoding="utf-8") as stream:
        rows = list(csv.DictReader(stream))
    table = [{"period_s": float(r["period_s"]), "heading_deg": float(r["heading_deg"]),
              "heave": float(r["heave"]), "heave_phase_deg": float(r["heave_phase_deg"])} for r in rows]

    # F2: headings 0..315 deg; the interpolator wraps 350 deg onto 315..360, the workflow refuses it.
    n = len(WRAP_HEADINGS)
    amps = np.zeros((2, n, 6))
    amps[:, :, MatrixDOF.HEAVE.value] = [[1.0 + k for k in range(n)]] * 2
    wrap = RAOData(frequencies=np.array([0.5, 1.0]), directions=np.array(WRAP_HEADINGS),
                   amplitudes=amps, phases=np.zeros((2, n, 6)), vessel_name="Synthetic")
    interpolator = CoefficientsInterpolator()
    interpolator.load_raos(wrap)
    wrapped = interpolator.interpolate_all_dofs(np.array([0.75]), np.array([WRAP_QUERY_DEG]))
    wrap_query = workflow._query_points({"query_points": [{"frequency_rad_s": 0.75, "heading_deg": WRAP_QUERY_DEG}]})

    one = {"rao_database": DATABASE}
    refusals = {
        "boolean heading": _refused(lambda: workflow._query_points(
            {"query_points": [{"frequency_rad_s": 0.75, "heading_deg": True}]})),
        "boolean frequency": _refused(lambda: workflow._query_points(
            {"query_points": [{"frequency_rad_s": True, "heading_deg": 45.0}]})),
        "boolean heading axis": _refused(lambda: workflow._rao_data(
            {"rao_database": dict(DATABASE, headings_deg=[False, True])})),
        "period and frequency disagree": _refused(lambda: workflow._query_points(
            {"query_points": [{"period_s": 10.0, "frequency_rad_s": 0.75, "heading_deg": 45.0}]})),
        "frequency above the table": _refused(lambda: workflow._interpolated_rows(
            workflow._rao_data(one), workflow._query_points(
                {"query_points": [{"frequency_rad_s": 1.2, "heading_deg": 45.0}]}), "linear")),
        "heading 350 on a 0 to 315 deg table": _refused(lambda: workflow._check_query_bounds(wrap, wrap_query[0])),
    }

    policy = ScreeningPolicy(SCREEN["minimum_frequency_rad_s"], SCREEN["basis"])
    screen_rows = [{"frequency_rad_s": f, "heave": 1.0} for f in SCREEN["frequencies_rad_s"]]
    screen_rows[2]["reliability"] = "irregular_frequency"
    screened = annotate_rows(screen_rows, policy=policy)
    unscreened = annotate_rows(screen_rows[:1])
    return kit.canonical({
        "inputs": INPUTS,
        "table": table,
        "summary": {k: summary[k] for k in ("frequency_convention", "interpolation_method", "n_query_points",
                                            "peak_heave_amplitude", "peak_heave_period_s",
                                            "peak_heave_heading_deg")},
        "wrap_heave_350": float(wrapped.amplitudes[0, 0, MatrixDOF.HEAVE.value]),
        "refusals": refusals,
        "screen": [{"frequency_rad_s": r["frequency_rad_s"], "status": r["frequency_screening_status"],
                    "reliability": r["reliability"]} for r in screened],
        "screen_without_policy": unscreened[0]["frequency_screening_status"],
    })


def sections(data):
    """The ten section bodies."""
    t, s, r = data["table"], data["summary"], data["refusals"]
    numbers = kit.number_rows([
        ("Q1 heave amplitude, ω = 0.75 rad/s, 45°", f'{t[0]["heave"]:.6f}', "m/m", "[W, H1]"),
        ("Q1 heave phase", f'{t[0]["heave_phase_deg"]:.6f}', "deg", "[I, H1]"),
        ("Q1 period", f'{t[0]["period_s"]:.6f}', "s", "[W, H1]"),
        ("Q2 heave amplitude, T = 2π/0.6 s, 30°", f'{t[1]["heave"]:.6f}', "m/m", "[W, H2]"),
        ("Q2 heave phase", f'{t[1]["heave_phase_deg"]:.6f}', "deg", "[I, H2]"),
        ("Router peak heave amplitude", f'{s["peak_heave_amplitude"]:.6f}', "m/m", "[W, H3]"),
        ("Router peak heave period", f'{s["peak_heave_period_s"]:.6f}', "s", "[W, H3]"),
        ("Interpolator heave at 350° on a 0 to 315° table", f'{data["wrap_heave_350"]:.6f}', "m/m", "[I, H4]"),
        *[(f"Screen status at ω = {row['frequency_rad_s']} rad/s", row["status"], "—", "[R, H5]")
          for row in data["screen"]],
        ("Screen status without a policy", data["screen_without_policy"], "—", "[R, H5]"),
    ])
    inventory = kit.inventory(PACKAGE, [
        ("workflow", "cfg mapping: RAO table by periods_s (s) or frequencies_rad_s (rad/s), headings_deg (deg), "
                     "amplitudes and phases_deg [freq × heading × 6]; query points → CSV of six amplitudes and "
                     "phases (deg) and a peak-heave summary"),
        ("reliability", "rows with frequency_rad_s (rad/s) and an explicit lower bound with its basis → "
                        "copies with frequency_screening_status and kept reliability labels; CSV command line"),
    ])
    refusal_rows = [(name.capitalize(), f"<code>{html.escape(msg)}</code>") for name, msg in r.items()]
    return [
        f"<p>The <code>hydrodynamics/rao_tabulation</code> lookup reproduces independent hand values on a synthetic two-by-two RAO table: heave {t[0]['heave']:.6f} m/m at phase {t[0]['heave_phase_deg']:.6f}° mid-cell [H1] and {t[1]['heave']:.6f} m/m at {t[1]['heave_phase_deg']:.6f}° at ω = 0.6 rad/s, 30° [H2]; the router reports the larger, at {s['peak_heave_period_s']:.6f} s [H3]. The low-frequency screen marks only frequencies strictly below its bound and keeps earlier labels [H5]. Fix F1 refuses booleans as periods, frequencies, headings and table axes; before it, <code>heading_deg: True</code> was read as 1°. The router preserves existing results by default [F3]. F2 and F4 remain open. The workflow refuses a heading the interpolator could answer (350° on a 0 to 315° table, {data['wrap_heave_350']:.6f} m/m by wrapping) [H4]. Diffraction results and physical validation are NOT_EVALUATED.</p>",
        f"<p>Reviewed source revision: <code>{SPEC.reviewed_revision}</code> with the correction of this report. The package tabulates six-degree-of-freedom RAOs from a supplied table at query periods or frequencies and headings, through <code>CoefficientsInterpolator</code> [I], and screens raw diffraction rows against a dataset-specific lower frequency bound. It runs no solver.</p>"
        + inventory,
        "<p>All inputs are synthetic.</p>"
        + kit.table(["Input", "Value and units", "Basis"], [
            ("Frequency axis", "0.5 and 1.0 rad/s", "Synthetic"),
            ("Heading axis", "0° and 90°", "Synthetic"),
            ("Heave amplitude", "1, 2 (ω = 0.5 at 0°, 90°); 3, 4 (ω = 1.0 at 0°, 90°) m/m", "Synthetic"),
            ("Heave phase", "0° at ω = 0.5; 90° at ω = 1.0", "Synthetic"),
            ("Other degrees of freedom", "amplitude 0 (phase carries no weight)", "Synthetic"),
            ("Q1", "ω = 0.75 rad/s, 45°", "Synthetic, mid-cell"),
            ("Q2", "T = 2π/0.6 = 10.471976 s, 30°", "Synthetic, given as a period"),
            ("Wrap table (F2)", "headings 0 to 315° at 45°; heave 1 + k at heading 45k°", "Synthetic"),
            ("Screen", "bound 0.3 rad/s; rows at 0.2, 0.3 and 0.5 rad/s, the last already labelled irregular_frequency", "Synthetic"),
        ], "Table 3.1. Synthetic inputs."),
        "<p>[W] A period T converts to ω = 2π/T. Amplitudes are interpolated linearly in frequency and heading on the sorted grid (scipy <code>RegularGridInterpolator</code>); a query outside either axis range is refused. [I] Phases are interpolated through their unit phasor (cos φ, sin φ), with zero-amplitude samples given no weight and every other sample equal weight, and returned as atan2 in the source convention, here [0°, 360°). Headings are wrapped modulo 360° inside the interpolator. [R] A row with ω strictly below the bound is <code>low_freq_artifact</code>; equality is inside <code>screening_range</code>; without a policy every row is <code>NOT_EVALUATED</code>. The comparison follows issue 1548, Recommendation section.</p>",
        "<p>[H1] Q1 lies at the cell centre: heave = (1 + 2 + 3 + 4)/4 = 2.5 m/m. The phasor is cos = (1 + 1 + 0 + 0)/4 = 0.5, sin = (0 + 0 + 1 + 1)/4 = 0.5, so φ = atan2(0.5, 0.5) = 45°. T = 2π/0.75 = 8.377580 s.</p>"
        "<p>[H2] Q2: ω = 0.6 rad/s, so t_ω = (0.6 − 0.5)/0.5 = 0.2 and t_β = 30/90 = 1/3. Heave = 0.8·(2/3)·1 + 0.8·(1/3)·2 + 0.2·(2/3)·3 + 0.2·(1/3)·4 = 0.533333 + 0.533333 + 0.4 + 0.266667 = 1.733333 m/m. The phasor is cos = 0.8, sin = 0.2, so φ = atan2(0.2, 0.8) = 14.036243°.</p>"
        "<p>[H3] The router picks the largest heave of the queries: 2.5 m/m at T = 8.377580 s and 45°.</p>"
        "<p>[H4] On the wrap table, 350° lies between 315° (heave 8) and 360° = 0° (heave 1): 8 + (1 − 8)·35/45 = 2.555556 m/m.</p>"
        "<p>[H5] Bound 0.3 rad/s: 0.2 &lt; 0.3 is <code>low_freq_artifact</code>; 0.3 and 0.5 are <code>screening_range</code>; the row at 0.5 keeps <code>irregular_frequency</code>.</p>",
        "<p>The report test [Q] compares the delivered results and a fresh run with H1 to H5 to a relative 1e-12 (1e-9 for the phases, which pass through atan2). A negative control regenerates a consistent report with a wrong Q1 heave and requires the hand checks to fail. Two clean builds must give identical bytes, and every manifest digest is read back. Tests [T] exercise F1 and F3 at the router and through the file-based engine, and check the CSV on disk.</p>"
        + kit.table(["Case", "Message"], refusal_rows, "Table 6.1. Inputs the workflow refuses, with the message raised."),
        "<p>Every cell is formatted from the canonical results; values carry 13 significant digits in <a href=\"results.json\">results.json</a>.</p>"
        + kit.table(["Quantity", "Value", "Unit", "Source"], numbers, "Table 7.1. Numbers in this report with their sources (section 10)."),
        "<p>F1 (corrected). <code>float()</code> accepted booleans, so a query <code>heading_deg: True</code> returned the RAO at 1° and <code>frequency_rad_s: True</code> at 1 rad/s, and a heading axis <code>[False, True]</code> became 0° and 1°, all without an error. A NaN period or frequency was refused only later, by the interpolator, with a message that did not name the query. Query values and axis values now refuse booleans, and query values refuse non-finite numbers, with a <code>ValueError</code> that names the field. The check includes single-element NumPy arrays [T].</p>"
        f"<p>F2 (open). <code>_check_query_bounds</code> refuses any heading outside the tabulated minimum and maximum, although the interpolator wraps headings modulo 360° when the closing gap is no wider than the table spacing. On a 0 to 315° table a query at 350° is refused, while the interpolator gives {data['wrap_heave_350']:.6f} m/m [H4]; a query at −10° is refused likewise. Whether the workflow should accept wrapped headings is a scope decision; it is not changed here.</p>"
        "<p>F3 (corrected). A rerun previously replaced <code>&lt;stem&gt;_rao.csv</code> silently. The router now raises <code>FileExistsError</code> and preserves the file unless <code>default.config.overwrite.output</code> is explicitly true. The packaged default in <code>base_configs/modules/rao_tabulation/rao_tabulation.yml</code> is false, so a file-based engine run that omits the setting also preserves the file [T].</p>"
        "<p>F4 (open). The summary key <code>rao_csv</code> is the absolute path of the CSV when the output lies outside the repository, so a configuration result can carry a local path. The report therefore leaves it out of results.json.</p>"
        "<p>NOT_EVALUATED: the RAO values of any real vessel, the diffraction solver that would produce them, the physical validity of rows above the screening bound, the choice of a screening bound for a given dataset, nearest-neighbour interpolation and physical validation.</p>",
        "<p>F2 should be settled together with the operability consumers: if wrapped headings are accepted, the bounds check should defer to the interpolator's own wrap rule. A published diffraction RAO table for a benchmark hull would be the next validation case.</p>",
        f"<ul><li>[W] {kit.source_link(PACKAGE + '/workflow.py')}: router, period conversion, bounds check, CSV.</li>"
        f"<li>[R] {kit.source_link(PACKAGE + '/reliability.py')}: low-frequency screen; issue 1548 (2026), Recommendation section, https://github.com/vamseeachanta/digitalmodel/issues/1548.</li>"
        f"<li>[I] {kit.source_link('src/digitalmodel/hydrodynamics/interpolator.py')}: bilinear amplitude, phasor phase, heading wrap.</li>"
        f"<li>[P] {kit.source_link('tests/hydrodynamics/test_rao_tabulation_workflow.py')} and {kit.source_link('tests/hydrodynamics/rao_tabulation/test_reliability.py')}: package tests.</li>"
        f"<li>[T] {kit.source_link('tests/hydrodynamics/rao_tabulation/test_query_validation_8003.py')}: tests of fixes F1 and F3.</li>"
        f"<li>[Q] {kit.source_link(SPEC.report_test)}: hand checks, negative control, links and byte rebuild.</li>"
        "<li>[H1] to [H5]: hand calculations in section 5.</li></ul>",
    ]


def build(scratch, output_dir):
    """Write the five deliverables."""
    data = calculate(scratch)
    kit.build(SPEC, data, sections(data), output_dir)


if __name__ == "__main__":
    kit.main(build, __doc__)
