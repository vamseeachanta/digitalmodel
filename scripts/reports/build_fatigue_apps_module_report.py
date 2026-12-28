# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the structural/fatigue_apps module report (#3322) from committed code.

Both --scratch (outside the checkout) and --output-dir must be explicit.
Only public package functions run; synthetic inputs are written to scratch.
"""
from pathlib import Path
import sys

sys.path.insert(0, str(Path(__file__).resolve().parent))
import module_report_kit as kit  # noqa: E402

PACKAGE = "src/digitalmodel/structural/fatigue_apps"
SPEC = kit.ReportSpec(
    slug="fatigue_apps",
    title="Fatigue applications module analysis",
    subtitle="Reference sea-state load scaling, tension-stress conversion, rainflow and Miner damage",
    package=PACKAGE,
    reviewed_revision="7b434eb4ded08a52c121bd37975f2119a723cb2c",
    builder="scripts/reports/build_fatigue_apps_module_report.py",
    report_test="tests/reporting/test_fatigue_apps_module_report.py",
    sources=[f"{PACKAGE}/{name}.py" for name in
             ("load_scaling", "tension_stress_conversion", "rainflow_counter",
              "fatigue_damage_calculator", "integrated_processor", "reference_seastate_processor")]
            + [f"{PACKAGE}/docs/agent-pack.md",
               "tests/structural/fatigue_apps/test_load_scaling.py",
               "tests/structural/fatigue_apps/test_review_fixes_3322.py",
               "tests/structural/fatigue_apps/test_scf_extrapolation_units_6750.py",
               "tests/structural/fatigue_apps/test_after_merge_read_6511.py",
               "tests/structural/fatigue_apps/test_batch_stress_table_6749.py"],
    changes=[{"revision": "A", "date": "2026-12-22", "change":
              "Initial module report for #3322: public API inventory, a synthetic load-scaling to "
              "damage chain checked against hand calculations, review fix F1 (no invented "
              "tension-stress table) and open findings F2 and F3."},
             {"revision": "B", "date": "2026-12-24", "change":
              "Review fix F3 (#6750): the converter refuses a location missing from the SCF "
              "file and a lookup header whose unit is not kN or MPa, matches numeric locations such as 0 and 3.0 to their SCF, and records the SCF "
              "applied and the extrapolated ranges in each output. Open finding F2."},
             {"revision": "C", "date": "2026-12-25", "change":
              "Open finding F2 linked to issue #6749; the ASTM E1049 reference names the 2017 "
              "edition with its historical status, and its clause number is marked assumed (not "
              "confirmed against the standard text)."},
             {"revision": "D", "date": "2026-12-25", "change":
              "Review fix F2 (#6749): the batch-processor converters need an explicit "
              "tension-stress table and refuse tension ranges outside it instead of clamping. "
              "No finding stays open."},
             {"revision": "E", "date": "2026-12-27", "change":
              "Document wave scoring and factor clipping, require supplied SCF mappings "
              "to match and sum cycle weights in exports."}],
    readme_intro=("inventories the load-scaling, conversion, counting and damage API of\n"
                  "`src/digitalmodel/structural/fatigue_apps`, works one synthetic chain from\n"
                  "reference tensions to Miner damage against hand calculations and records\n"
                  "review findings F1, F2 and F3 (all corrected). All inputs are\n"
                  "synthetic; physical validation is `NOT_EVALUATED`."),
)
# Synthetic inputs; the reference set mirrors the load-scaling test fixture [T].
REFERENCES = [
    {"env reference": "wind01", "Vw [m/s]": 10.0, "Wind Dir [deg]": 0.0, "Hs [m]": None, "Tp [s]": None, "Wave Dir [deg]": None},
    {"env reference": "wind02", "Vw [m/s]": 10.0, "Wind Dir [deg]": 90.0, "Hs [m]": None, "Tp [s]": None, "Wave Dir [deg]": None},
    {"env reference": "wave01", "Vw [m/s]": None, "Wind Dir [deg]": None, "Hs [m]": 0.5, "Tp [s]": 2.0, "Wave Dir [deg]": 0.0},
    {"env reference": "wave02", "Vw [m/s]": None, "Wind Dir [deg]": None, "Hs [m]": 0.5, "Tp [s]": 8.0, "Wave Dir [deg]": 0.0},
]
SEASTATE = {"Wind Speed (m/s)": 20.0, "Wind Dir (deg)": 80.0, "Hs (m)": 1.0, "Tp (s)": 7.0,
            "Wave Dir (deg)": 0.0, "Occurrence (%)": 100.0}
TENSIONS_KN = {"wind01": [100.0, 110.0, 90.0], "wind02": [200.0, 220.0, 180.0],
               "wave01": [50.0, 40.0, 60.0], "wave02": [30.0, 20.0, 10.0]}
# Uniform bar of 2500 mm²: sigma = T × 1000 / 2500 = 0.4 T (MPa per kN), as in [C].
LOOKUP = [(25.0, 10.0), (100.0, 40.0), (250.0, 100.0)]
SN = {"name": "synthetic single slope", "log_a1": 12.0, "m1": 3.0}
INPUTS = {"references": REFERENCES, "seastate": SEASTATE, "reference_tensions_kN": TENSIONS_KN,
          "lookup_kN_MPa": LOOKUP, "sn_curve": SN, "time_step_s": 0.5}


def calculate(scratch):
    """Write the synthetic inputs to scratch and run the public chain."""
    scratch = kit.check_scratch(scratch)
    import numpy as np
    import pandas as pd
    import yaml
    from digitalmodel.structural.fatigue_apps.fatigue_damage_calculator import (
        FatigueDamageCalculator, SNCurveParameters,
    )
    from digitalmodel.structural.fatigue_apps.load_scaling import LoadScalingProcessor
    from digitalmodel.structural.fatigue_apps.rainflow_counter import RainflowCounter
    from digitalmodel.structural.fatigue_apps.tension_stress_conversion import TensionStressConverter
    from digitalmodel.structural.fatigue_apps.reference_seastate_processor import TensionToStressConverter

    data = scratch / "refs"
    data.mkdir(exist_ok=True)
    for ref, values in TENSIONS_KN.items():
        pd.DataFrame({"Effective Tension (kN)": values}).to_csv(data / f"cfg_mwl_{ref}_Strut1.csv", index=False)
    pd.DataFrame(REFERENCES).to_csv(scratch / "references.csv", index=False)
    pd.DataFrame([SEASTATE]).to_csv(scratch / "fatigue.csv", index=False)
    config = {
        "input_data": {
            "reference_seastate": {"metadata_file": str(scratch / "references.csv"),
                                   "data_folder": str(data), "tension_column": "Effective Tension (kN)"},
            "fatigue_seastates": {"metadata_file": str(scratch / "fatigue.csv")},
        },
        "load_scaling": {"validation": {"min_wind_scaling_factor": 0.0, "max_wind_scaling_factor": 10.0,
                                        "min_wave_scaling_factor": 0.0, "max_wave_scaling_factor": 10.0}},
        "processing": {"time_series": {"time_step_seconds": INPUTS["time_step_s"]}},
    }
    (scratch / "config.yml").write_text(yaml.safe_dump(config), encoding="utf-8")
    processor = LoadScalingProcessor(str(scratch / "config.yml"))
    processor.load_input_data()
    state = processor.fatigue_seastates.iloc[0]
    wind_ref, wave_ref = processor.select_reference_conditions(state)
    factors = processor.calculate_scaling_factors(state, wind_ref, wave_ref)
    case = processor.apply_scaling("cfg", 0, 1)
    ranges_kn, counts = RainflowCounter().count_cycles(np.asarray(case.scaled_tension))
    (scratch / "lookup.csv").write_text(
        "tension_kn,stress_mpa\n" + "".join(f"{t},{s}\n" for t, s in LOOKUP), encoding="utf-8")
    converter = TensionStressConverter(lookup_table_path=str(scratch / "lookup.csv"),
                                       output_dir=str(scratch / "stress"))
    stress = np.asarray(converter.convert_tension_to_stress(ranges_kn), dtype=float)
    calculator = FatigueDamageCalculator(SNCurveParameters(**SN))
    damage = calculator.calculate_damage(stress, counts)
    refused = []
    try:
        TensionStressConverter(lookup_table_path=str(scratch / "absent.csv"), output_dir=str(scratch / "stress"))
    except FileNotFoundError:
        refused.append("missing lookup table")
    batch_refused = []
    try:
        TensionToStressConverter(None)
    except ValueError:
        batch_refused.append("no lookup table")
    (scratch / "batch_lookup.csv").write_text(
        "Tension Range (kN),Stress Range (Mpa)\n" + "".join(f"{t},{s}\n" for t, s in LOOKUP), encoding="utf-8")
    batch = TensionToStressConverter(str(scratch / "batch_lookup.csv"))
    try:
        batch.convert_to_stress(LOOKUP[-1][0] + 1.0)
    except ValueError as error:
        if "outside the table" in str(error):
            batch_refused.append("tension range above the table")
    return kit.canonical({
        "inputs": INPUTS,
        "selected_references": [wind_ref, wave_ref],
        "wind_factor": factors.wind_factor,
        "wave_factor": factors.wave_factor,
        "scaled_tension_kN": [float(x) for x in case.scaled_tension],
        "time_s": [float(x) for x in case.time_vector],
        "rainflow_ranges_kN": [float(x) for x in ranges_kn],
        "rainflow_counts": [float(x) for x in counts],
        "stress_ranges_MPa": [float(x) for x in stress],
        "cycles_to_failure": [float(calculator.cycles_to_failure(s)) for s in stress],
        "miner_damage": damage,
        "f1_refused": refused,
        "f2_refused": batch_refused,
    })


def sections(data):
    """Render the ten sections from the canonical results returned by calculate."""
    s1, s2 = data["stress_ranges_MPa"]
    n1, n2 = data["cycles_to_failure"]
    numbers = kit.number_rows([
        ("Wind scaling factor (V/V_ref)²", data["wind_factor"], "dimensionless", "[L, H1]"),
        ("Wave scaling factor Hs/Hs_ref", data["wave_factor"], "dimensionless", "[L, H1]"),
        *[(f"Scaled effective tension, step {i}", v, "kN", "[L, H2]") for i, v in enumerate(data["scaled_tension_kN"])],
        *[(f"Rainflow range {i + 1} (count {c})", r, "kN", "[R, H3]") for i, (r, c) in
          enumerate(zip(data["rainflow_ranges_kN"], data["rainflow_counts"]))],
        ("Stress range 1", s1, "MPa", "[C, H4]"),
        ("Stress range 2", s2, "MPa", "[C, H4]"),
        ("Cycles to failure at range 1", f"{n1:.6e}", "cycles", "[D, H5]"),
        ("Cycles to failure at range 2", f"{n2:.6e}", "cycles", "[D, H5]"),
        ("Miner damage of the scaled history", f'{data["miner_damage"]:.6e}', "dimensionless", "[D, H5]"),
    ])
    inventory = kit.inventory(PACKAGE, [
        ("load_scaling", "reference and fatigue sea-state CSVs (m/s, m, s, deg, %) and reference tensions kN → scaled tension kN"),
        ("tension_stress_conversion", "lookup CSV (kN, MPa), optional SCF CSV → stress range MPa"),
        ("rainflow_counter", "tension or stress history → ranges and counts (half cycles 0.5)"),
        ("fatigue_damage_calculator", "stress ranges MPa, counts, S-N log10 a and m, SCF → damage, life years"),
    ])
    return [
        f"<p>The public load-scaling, conversion, counting and damage functions of <code>structural/fatigue_apps</code> reproduce independent hand values for every number in this report. A synthetic sea state at twice the reference wind speed and twice the reference wave height gives scaling factors {data['wind_factor']:.3f} and {data['wave_factor']:.3f} [H1], a scaled tension history of {', '.join(f'{v:.0f}' for v in data['scaled_tension_kN'])} kN [H2] and Miner damage {data['miner_damage']:.6e} on a synthetic S-N curve [H5]. Review fix F1: a missing tension-stress lookup table is now refused; it was replaced by an invented Stress = Tension/4 relation. Review fix F3: a location missing from the SCF file and a lookup header in units other than kN and MPa are now refused, and each output records the SCF applied and the extrapolated ranges. Review fix F2: the batch-processor converters now need an explicit table and refuse tension ranges outside it; they fell back to an invented 0 to 2000 kN → 0 to 500 MPa line and clamped above 2000 kN. No finding is open. Physical validation is NOT_EVALUATED.</p>",
        f"<p>Reviewed source revision: <code>{SPEC.reviewed_revision}</code> with the corrections of this report. The package scales reference sea-state tension histories to fatigue sea states, converts tension ranges to stress ranges, counts cycles and accumulates damage for strut and foundation fatigue. Report scope is the four modules below; the batch processors, file naming, visualiser and command-line drivers are covered by the knowledge pack [A] and are not exercised here.</p>{inventory}",
        "<p>All inputs are synthetic. The reference set and the tensions mirror the load-scaling test fixture [T]; the lookup table is the uniform-bar surrogate of [C]; the S-N curve is a single slope chosen for a short closed form. No measured tension, no FEA lookup and no standard S-N table is used.</p>"
        + kit.table(["Input", "Value and units", "Basis"], [
            ("Wind references", "wind01 and wind02: 10 m/s from 0° and 90°; tensions 100, 110, 90 and 200, 220, 180 kN", "Synthetic [T]"),
            ("Wave references", "wave01 and wave02: Hs 0.5 m, Tp 2 s and 8 s from 0°; tensions 50, 40, 60 and 30, 20, 10 kN", "Synthetic [T]"),
            ("Fatigue sea state", "wind 20 m/s from 80°, Hs 1.0 m, Tp 7 s from 0°", "Synthetic [T]"),
            ("Tension-stress lookup", "(25, 10), (100, 40), (250, 100) kN, MPa: uniform bar of 2500 mm²", "Synthetic [C]"),
            ("S-N curve", "log10 a = 12, m = 3, single slope, SCF 1", "Synthetic"),
        ], "Table 3.1. Synthetic inputs."),
        "<p>[L] The wind reference is the nearest in direction and the wave reference minimizes 0.7 × Δdirection / 180° + 0.3 × |ΔTp| / 10 s using the shortest angular distance. Wind and wave factors (V/V_ref)² and Hs/Hs_ref are each clipped to [0, 10] in this configuration before the scaled histories are added. The wind_clipped and wave_clipped flags identify changes. [C] Linear interpolation of the lookup table, extrapolated linearly outside it; each extrapolated range is flagged. [R] Rainflow counting by ASTM E1049-85, residue as half cycles. [D] N = a S^−m and Miner D = Σ n/N.</p>",
        "<p>[H1] Wind 80° is 10° from wind02 (90°) and 80° from wind01; Tp 7 s is 1 s from wave02 (8 s) and 5 s from wave01. Both wave directions match, so the scores are 0.03 for wave02 and 0.15 for wave01. At (20/10)² = 4 and 1.0/0.5 = 2 neither factor is clipped.</p>"
        "<p>[H2] 4 × [200, 220, 180] + 2 × [30, 20, 10] = [860, 920, 740] kN at 0, 0.5 and 1.0 s.</p>"
        "<p>[H3] Reversals 860 → 920 → 740 leave two half cycles of 60 kN and 180 kN, totalling one cycle.</p>"
        "<p>[H4] Both ranges lie inside the table; 0.4 MPa per kN gives 24 MPa and 72 MPa.</p>"
        "<p>[H5] N = 10¹² S^−3: 10¹²/13 824 = 7.233796 × 10⁷ and 10¹²/373 248 = 2.679184 × 10⁶. D = 0.5 (24³ + 72³)/10¹² = 0.5 × 387 072/10¹² = 1.93536 × 10⁻⁷.</p>",
        "<p>The report test [Q] compares the delivered results and a fresh run of the public functions with H1 to H5 at relative tolerance 1e-12. A negative control regenerates a consistent report with a wrong damage value and requires the hand checks to fail. Two clean builds must give identical bytes, equal to the committed files, and every manifest digest is read back. Fix F1 has its own tests [F], which fail on the reviewed revision; fix F3 has its own tests [G], which fail on the revision before it; fix F2 has its own tests [B], which fail on the reviewed revision. The build also runs both refusals of F2 and records them in results.json.</p>",
        "<p>Every cell is formatted from the canonical results; values carry 13 significant digits in <a href=\"results.json\">results.json</a>.</p>"
        + kit.table(["Quantity", "Value", "Unit", "Source"], numbers, "Table 7.1. Numbers in this report with their sources (section 10)."),
        "<p>F1 (corrected). <code>TensionStressConverter</code> replaced a missing lookup table, or a table without recognisable tension and stress columns, with an invented Stress = Tension/4 table and wrote it to the given path, so a later run read the invented table as if supplied. A table of one row was kept on disk but converted with the same Tension/4 relation in memory. Every stress range then came from an assumed cross-section without a message beyond a log warning. The converter now raises <code>FileNotFoundError</code> or <code>ValueError</code>, and also refuses non-finite rows. Tests [F] fail on the reviewed revision.</p>"
        '<p><a href="https://github.com/vamseeachanta/digitalmodel/issues/6749">F2 (corrected, #6749)</a>. '
        "<code>TensionToStressConverter</code>, defined in <code>reference_seastate_processor.py</code> and used by <code>integrated_processor.py</code>, fell back to the same invented 0 to 2000 kN → 0 to 500 MPa line when no table was given, and <code>numpy.interp</code> clamped above 2000 kN, so a larger tension range kept 500 MPa. The converter now raises <code>ValueError</code> when no table path is given and <code>FileNotFoundError</code> when the file is absent; it refuses a table without the <code>Tension Range (kN)</code> and <code>Stress Range (Mpa)</code> columns, with fewer than two rows, with non-finite or negative values or with tensions that do not strictly increase. A tension range that is negative, non-finite, Boolean or outside the table raises <code>ValueError</code>, and a text value raises <code>TypeError</code>; values on and between the knots are interpolated linearly. The batch processors take the table as <code>stress_table_path</code>; a processor built without one raises <code>ValueError</code> at its first conversion. The command-line and parallel drivers pass the table through (<code>--stress-table</code>). Tests [B] fail on the reviewed revision.</p>"
        "<p>With a supplied SCF mapping, the converter reads Hs and Tp in file stems "
        "without regard to case. Each takes one finite numeric value. Location matches "
        "cannot include or span these sea-state fields. In FC001_3_Tp_10.0_cycles.csv "
        "and FC001_3_Hs_2.0_cycles.csv, location 3 gives 100 MPa × 2.0 = 200 MPa "
        "at 250 kN on the synthetic lookup table.</p>"
        "<p>In location patterns and filenames, 3 and 3.0 name the same ID. "
        "The longest sequence of consecutive whole tokens wins. Thus 3.0_top outranks "
        "Strut1 in FC001_Strut1_3.0_top_cycles.csv, and Strut1_3 outranks Strut1 in "
        "FC001_Strut1_3.0_cycles.csv. If the longest matches identify different locations, "
        "aliases conflict or a file has no match, the batch stops before writing stress files.</p>"
        "<p>F3 (corrected, #6750). <code>convert_tension_to_stress</code> applied SCF 1 when a location was not in the SCF file and extrapolated linearly outside the lookup table without a flag. Column recognition matched the substrings tension and stress and ignored the units in the header: a table headed <code>Tension (N),Stress (MPa)</code> with rows (0, 0) and (100 000, 40) was read as kN, so 50 kN converted to 0.02 MPa instead of 20 MPa. The converter now raises <code>KeyError</code> for a location that is not in the SCF file (location None still means SCF 1). SCF keys and the location argument share one normalisation with the file-name tokens of <code>match_location</code>: text is stripped, and an int, a NumPy integer, an integer-valued float or text such as 3.0 names location 3, so 250 kN at location 0 with SCF 2.0 gives 2.0 &times; 100 = 200 MPa on the 0.4 MPa/kN table. A bool, a NaN or a fractional location raises <code>TypeError</code>. The SCF file refuses two location or two scf columns and a location listed twice, and skips a row with a blank location with a warning. It refuses with <code>ValueError</code> a header that holds any word other than tension or stress, its accepted unit (kN; MPa, N/mm2 or N/mm^2) and the descriptors range, ranges, effective, hot and spot, written before or after the keyword. Extrapolation is still linear, and <code>extrapolated</code> flags each range outside the table. Each output file records the SCF and the number of extrapolated ranges. Tests [G] fail on the revision before the fix.</p>"
        "<p>NOT_EVALUATED: the square-law wind and linear wave scaling against measured strut tensions; the FEA lookup tables used in projects; standard S-N curves (ABS, DNV) against licensed tables; annualisation by sea-state occurrence.</p>",
        "<p>A measured or analysed tension record should replace the synthetic references before any site use; the scaling laws then need a validation case with a stated tolerance.</p>",
        f"<ul><li>[L] {kit.source_link(PACKAGE + '/load_scaling.py')}: reference selection and scaling.</li>"
        f"<li>[C] {kit.source_link(PACKAGE + '/tension_stress_conversion.py')}: tension-stress conversion.</li>"
        f"<li>[R] {kit.source_link(PACKAGE + '/rainflow_counter.py')}: rainflow counting; ASTM E1049-85 (reapproved 2017), the edition used here; ASTM now lists it as historical and E1049-85(2023) as active. The clause number 5.4.4 is assumed (the standard text was not available to confirm it).</li>"
        f"<li>[D] {kit.source_link(PACKAGE + '/fatigue_damage_calculator.py')}: S-N curve and Miner damage.</li>"
        f"<li>[P] {kit.source_link(PACKAGE + '/integrated_processor.py')} and {kit.source_link(PACKAGE + '/reference_seastate_processor.py')}: converters of finding F2 (corrected).</li>"
        f"<li>[T] {kit.source_link('tests/structural/fatigue_apps/test_load_scaling.py')}: synthetic reference fixture.</li>"
        f"<li>[F] {kit.source_link('tests/structural/fatigue_apps/test_review_fixes_3322.py')}: tests of fix F1.</li>"
        f"<li>[G] {kit.source_link('tests/structural/fatigue_apps/test_scf_extrapolation_units_6750.py')}: tests of fix F3.</li>"
        f"<li>[B] {kit.source_link('tests/structural/fatigue_apps/test_batch_stress_table_6749.py')}: tests of fix F2.</li>"
        f"<li>[A] {kit.source_link(PACKAGE + '/docs/agent-pack.md')}: module knowledge pack.</li>"
        f"<li>[Q] {kit.source_link(SPEC.report_test)}: hand checks, negative control, links and byte rebuild.</li>"
        "<li>[H1] to [H5]: hand calculations in section 5.</li></ul>",
    ]


def build(scratch, output_dir):
    """Write the five deliverables."""
    data = calculate(scratch)
    kit.build(SPEC, data, sections(data), output_dir)


if __name__ == "__main__":
    kit.main(build, __doc__)
