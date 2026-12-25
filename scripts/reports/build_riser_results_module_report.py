# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the riser_results module report (#7991) from committed code.

Both --scratch (outside the checkout) and --output-dir must be explicit.
Only public package functions run on a synthetic snapshot; no solver is imported.
"""
import copy
import html
import json
import math
from pathlib import Path
import sys

sys.path.insert(0, str(Path(__file__).resolve().parent))
import module_report_kit as kit  # noqa: E402

PACKAGE = "src/digitalmodel/riser_results"
SPEC = kit.ReportSpec(
    slug="riser_results",
    title="Riser results exchange module analysis",
    subtitle="Strength and fatigue exchange documents from a completed riser simulation snapshot",
    package=PACKAGE,
    reviewed_revision="d1b82b32c540a02d0f2e56c61b97cb458d16e04a",
    builder="scripts/reports/build_riser_results_module_report.py",
    report_test="tests/reporting/test_riser_results_module_report.py",
    sources=[f"{PACKAGE}/{name}.py" for name in ("__init__", "__main__", "schema", "exporter", "native")]
            + ["src/digitalmodel/structural/rainflow_cycles.py",
               "tests/riser_results/test_exchange.py",
               "tests/riser_results/test_native.py",
               "tests/riser_results/test_input_refusals_7991.py"],
    changes=[{"revision": "A", "date": "2026-12-25", "change":
              "Initial module report for #7991: API inventory, a synthetic four-station dynamic snapshot "
              "converted to strength and fatigue documents and checked by hand (allowable, utilisation, "
              "unit scaling, annualised FAT80 damage), the final-touchdown search, fixes F1 (huge integers "
              "raise ValueError) and F2 (boolean case-row values refused) and open findings F3 and F4."}],
    readme_intro=("inventories the public API of `src/digitalmodel/riser_results`,\n"
                  "checks the strength and fatigue exchange documents built from a synthetic\n"
                  "snapshot against hand calculations and records fixes F1 and F2 and open\n"
                  "findings F3 and F4. All inputs are synthetic; native solver results and\n"
                  "physical validation are `NOT_EVALUATED`."),
)
CASE = {"case_id": "SYN-SCR-1", "outside_diameter_mm": "273.100", "wall_thickness_mm": "25.600",
        "checked_wall_mm": "19.4000", "fatigue_stationary_seconds": "3600", "fatigue_seas": "S1;S2"}
SETTINGS = {"analysis_type": "dynamic", "load_condition": "extreme", "smys_MPa": 450,
            "design_case_factor": 1.2,
            "load_case": {"id": "synthetic", "wave": {"toward_deg": 180}, "current": {"speed_m_s": 0},
                          "offset": 0},
            "period_s": [150, 3750], "fibres_deg": [0, 180], "scf": 1.2,
            "sea_state": {"id": "S1", "Hs_m": 2.0, "Tp_s": 7.0, "direction_deg": 180, "occurrence": 0.015}}
SNAPSHOT = {
    "data_basis": "synthetic", "software": {"name": "synthetic", "version": "report"},
    "units": {"length": "m", "force": "N", "moment": "N.m", "stress": "Pa", "angle": "rad"},
    "arc_length": [0, 10, 20, 30],
    "profiles": {
        "effective_tension": {"static": [2000, 1500, 1000, 500], "min": [1000, 500, -100, 0],
                              "max": [3000, 2500, 2000, 500]},
        "bending_moment": {"static": [0, 1000, 2000, 0], "min": [0, 0, 0, 0], "max": [0, 2000, 4000, 0]},
        "von_mises_stress": {"static": [90e6, 100e6, 120e6, 0], "min": [80e6, 90e6, 100e6, 0],
                             "max": [120e6, 150e6, 180e6, 0]},
    },
    "times_s": [150, 1950, 3750], "touchdown_arc_length": [20, 20, 20],
    "earlier_contacts": [[10], [10], [10]],
    "top_angle": {"static": math.pi / 18, "history": [0, math.pi / 9, math.pi / 18]},
    "hang_off_tension": {"static": 2000, "history": [1000, 3000, 2000]},
    "stress_geometry": {"outside_diameter_m": 0.2731, "checked_wall_m": 0.0194},
    "stress_histories": [{"name": name, "arc_length": arc, "fibre_deg": fibre, "stress": [0, 40e6, 0]}
                         for name, arc in (("hang_off", 0), ("touchdown", 20)) for fibre in (0, 180)],
}
RUN = {"input_sha256": "a" * 64, "result_file": "synthetic.sim", "date": "2026-12-25T00:00:00Z"}
TOUCHDOWN = {"arcs": [0, 10, 20, 30, 40], "clearance": [2.0, 0.0, 1.0, 0.0, 0.0], "tolerance": 0.0}
INPUTS = {"case": CASE, "settings": SETTINGS, "snapshot": SNAPSHOT, "run": RUN, "touchdown": TOUCHDOWN}


def _refused(call):
    try:
        call()
    except ValueError as exc:
        return str(exc)
    return "accepted"


def calculate(scratch):
    """Run the public functions on the synthetic inputs."""
    from digitalmodel.riser_results.exporter import build_documents, export_results
    from digitalmodel.riser_results.native import final_touchdown
    from digitalmodel.riser_results.schema import read_document, validate_document

    run_dir = kit.check_scratch(scratch)

    def documents(case=CASE, settings=SETTINGS, snapshot=SNAPSHOT):
        return build_documents(copy.deepcopy(snapshot), copy.deepcopy(case), copy.deepcopy(settings),
                               dict(RUN))

    strength, fatigue = documents()
    td, earlier = final_touchdown(TOUCHDOWN["arcs"], TOUCHDOWN["clearance"], TOUCHDOWN["tolerance"])

    class Adapter:
        calls = 0

        def read(self, result_file, case_row, options):
            Adapter.calls += 1
            return copy.deepcopy(SNAPSHOT)

    (run_dir / "synthetic.sim").write_bytes(b"synthetic result\n")
    (run_dir / "synthetic.dat").write_bytes(b"synthetic input\n")
    out = run_dir / "out"
    first = export_results(run_dir / "synthetic.sim", run_dir / "synthetic.dat", dict(CASE),
                           copy.deepcopy(SETTINGS), out, Adapter())
    second = export_results(run_dir / "synthetic.sim", run_dir / "synthetic.dat", dict(CASE),
                            copy.deepcopy(SETTINGS), out, Adapter())
    written = read_document(out / "strength.json")

    tampered_util = copy.deepcopy(strength)
    tampered_util["von_mises_utilisation"][2] = 0.4
    tampered_tension = copy.deepcopy(strength)
    tampered_tension["effective_tension_kN"][0] = 999.0
    duplicate = run_dir / "duplicate.json"
    duplicate.write_text('{"case_id": "a", "case_id": "b"}', encoding="utf-8")
    static = dict(SETTINGS, analysis_type="static")
    refusals = {
        "boolean outside diameter in the case row (F2)": _refused(
            lambda: documents(case=dict(CASE, outside_diameter_mm=True))),
        "integer 10**400 as a contact arc (F1)": _refused(
            lambda: final_touchdown([0, 10**400], [1.0, 0.0], 0.0)),
        "design case factor 1.3 for the extreme condition": _refused(
            lambda: documents(settings=dict(SETTINGS, design_case_factor=1.3))),
        "static analysis with a sea state": _refused(lambda: documents(settings=static)),
        "utilisation 0.4 where stress / allowable is 0.5": _refused(
            lambda: validate_document(tampered_util, "strength")),
        "whole line grounded": _refused(lambda: final_touchdown([0, 10], [0.0, 0.0], 0.0)),
        "duplicate JSON key": _refused(lambda: read_document(duplicate)),
    }
    tension_check = _refused(lambda: validate_document(tampered_tension, "strength"))
    method = strength["utilisation_method"]
    return kit.canonical({
        "inputs": INPUTS,
        "strength": {
            "allowable_MPa": method["allowable_MPa"],
            "von_mises_stress_MPa": strength["von_mises_stress_MPa"],
            "von_mises_utilisation": strength["von_mises_utilisation"],
            "max_utilisation": strength["max_utilisation"],
            "effective_tension_kN": strength["effective_tension_kN"],
            "effective_tension_min_kN": strength["envelopes"]["effective_tension_kN"]["min"],
            "bending_moment_kNm": strength["bending_moment_kNm"],
            "top_angle_deg": strength["top_angle_deg"],
            "hang_off_tension_kN": strength["hang_off_tension_kN"],
            "touchdown": {k: strength["touchdown"][k] for k in ("arc_length_m", "utilisation",
                                                                 "stress_range_MPa", "fibre_deg")},
        },
        "fatigue": {
            "hot_spots": [{k: hot[k] for k in ("name", "arc_length_m", "fibre_deg", "range_histogram",
                                               "cycles_per_year", "damage_per_year")}
                          for hot in fatigue["hot_spots"]],
            "sn_curve": {k: fatigue["sn_curve"][k] for k in ("m", "log_a", "thickness_correction")},
            "damage_per_year": fatigue["damage_per_year"],
            "life_years": fatigue["life_years"],
        },
        "final_touchdown": {"arc_length_m": td, "earlier_contacts_m": earlier},
        "export": {"files": [path.name for path in first], "second_call_files": [path.name for path in second],
                   "adapter_reads": Adapter.calls,
                   "written_matches_built": json.dumps({k: v for k, v in written.items() if k != "run"},
                                                       sort_keys=True)
                   == json.dumps({k: v for k, v in strength.items() if k != "run"}, sort_keys=True)},
        "refusals": refusals,
        "tampered_tension_validation": tension_check,
    })


def sections(data):
    """The ten section bodies."""
    s, f, r = data["strength"], data["fatigue"], data["refusals"]
    hot = f["hot_spots"][0]
    numbers = kit.number_rows([
        ("Allowable equivalent stress, (2/3) × 450 × 1.2", s["allowable_MPa"], "MPa", "[E, H1]"),
        ("Governing equivalent stress at 20 m", s["von_mises_stress_MPa"][2], "MPa", "[E, H1]"),
        ("Utilisation at 10 m", s["von_mises_utilisation"][1], "—", "[E, H1]"),
        ("Peak utilisation (touchdown, 20 m)", s["max_utilisation"]["value"], "—", "[E, H1]"),
        ("Maximum effective tension at hang-off", s["effective_tension_kN"][0], "kN", "[E, H2]"),
        ("Minimum effective tension at 20 m", s["effective_tension_min_kN"][2], "kN", "[E, H2]"),
        ("Static top angle", s["top_angle_deg"]["static"], "deg", "[E, H2]"),
        ("Dynamic maximum top angle", s["top_angle_deg"]["dynamic_max"], "deg", "[E, H2]"),
        ("Dynamic maximum hang-off tension", s["hang_off_tension_kN"]["dynamic_max"], "kN", "[E, H2]"),
        ("Touchdown stress range", s["touchdown"]["stress_range_MPa"], "MPa", "[E, H3]"),
        ("Annual cycles per hot spot", hot["cycles_per_year"], "1/year", "[E, H3]"),
        ("Annual damage, governing hot spot", f"{f['damage_per_year']:.6e}", "1/year", "[E, S, H3]"),
        ("Benchmark life, 1 / damage", f["life_years"], "years", "[E, H3]"),
        ("Final touchdown arc", data["final_touchdown"]["arc_length_m"], "m", "[N, H4]"),
    ])
    inventory = kit.inventory(PACKAGE, [
        ("schema", "exchange JSON documents (strength, fatigue) → ValueError on any structural or "
                   "semantic defect; number, text and vector input guards"),
        ("exporter", "solver snapshot (any of m/mm, N/kN, N.m/kN.m, Pa/kPa/MPa, deg/rad), frozen case "
                     "row (mm, s), settings (SMYS MPa, factors, period s) → strength.json and "
                     "fatigue-<sea>.json in kN, kN.m, MPa, deg"),
        ("native", "arc stations (m) and clearance (m) → final touchdown arc; NativeAdapter reads a "
                   "completed simulation through an injected binding"),
        ("__main__", "export command: --sim, --case, --out, --manifest → exit code 0 or 2"),
    ])
    refusal_rows = [(html.escape(name.capitalize()), f"<code>{html.escape(msg)}</code>")
                    for name, msg in r.items()]
    return [
        f"<p>The <code>riser_results</code> exporter reproduces hand values on a synthetic four-station dynamic snapshot: allowable {s['allowable_MPa']:.3f} MPa, peak utilisation {s['max_utilisation']['value']:.3f} at the 20 m touchdown station [H1], unit scaling of tension, moment and angle [H2], and an annual FAT80 benchmark damage of {f['damage_per_year']:.6e} per year at each hot spot, a benchmark life of {f['life_years']:.1f} years [H3]. The final-touchdown search returns {data['final_touchdown']['arc_length_m']:.3f} m and keeps the earlier contact [H4]. Fix F1 makes the public guards raise <code>ValueError</code> for an integer too large for a float; fix F2 refuses a boolean case-row value, which was read as 1 mm. Findings F3 and F4 are open; F3 is that the strength validator accepts a tension or moment profile that differs from its envelope. Native solver results and physical validation are NOT_EVALUATED.</p>",
        f"<p>Reviewed source revision: <code>{SPEC.reviewed_revision}</code> with the corrections of this report. The package converts a completed riser simulation snapshot into solver-independent strength and per-sea fatigue exchange documents, validates such documents, and writes them once with SHA-256 identities of the input, result, case row and extraction settings. The native adapter calls a binding only when one is injected; the report injects none.</p>"
        + inventory,
        "<p>All inputs are synthetic and are listed in full in <a href=\"results.json\">results.json</a>.</p>"
        + kit.table(["Input", "Value and units", "Basis"], [
            ("Stations", "0, 10, 20 and 30 m from hang-off", "Synthetic"),
            ("Equivalent stress, static / max", "90, 100, 120, 0 / 120, 150, 180, 0 MPa (given in Pa)", "Synthetic"),
            ("Effective tension, static / min / max", "2000, 1500, 1000, 500 / 1000, 500, −100, 0 / 3000, 2500, 2000, 500 N", "Synthetic"),
            ("Top angle", "static π/18 rad; history 0, π/9, π/18 rad", "Synthetic"),
            ("Section", "OD 273.100 mm, nominal wall 25.600 mm, checked wall 19.400 mm", "Synthetic"),
            ("Strength settings", "SMYS 450 MPa, extreme condition, design case factor 1.2", "Synthetic; factor per [B]"),
            ("Stress histories", "0, 40, 0 MPa at hang-off and 20 m, fibres 0° and 180°", "Synthetic"),
            ("Fatigue settings", "period 150 to 3750 s, SCF 1.2, sea occurrence 0.015", "Synthetic"),
            ("Touchdown search", "arcs 0, 10, 20, 30, 40 m; clearance 2, 0, 1, 0, 0 m; tolerance 0 m", "Synthetic"),
        ], "Table 3.1. Synthetic inputs."),
        "<p>[E] Allowable = SMYS × 2/3 × C<sub>f</sub>, with C<sub>f</sub> = 1.0 functional and 1.2 extreme, screening assumptions recorded in [B]. The governing equivalent stress at each station is the larger of the static value and the dynamic maximum; utilisation is that stress over the allowable. Snapshot units are scaled to kN, kN.m, MPa and degrees. Each stress history is rainflow-counted [C]. Annual damage = (8760 × 3600 / duration) × occurrence × Σ n (S × SCF)<sup>m</sup> / A with the FAT80 single-slope curve m = 3, A = 2 × 10<sup>6</sup> × 80<sup>3</sup> MPa<sup>3</sup> [S]; the document damage is the governing hot spot. [N] The final touchdown is the first station of the last contiguous run with clearance at or below the tolerance; contact before that run is kept as earlier contact.</p>",
        "<p>[H1] Allowable = 450 × 2/3 × 1.2 = 360 MPa. Governing stress = max(static, max) = 120, 150, 180, 0 MPa; utilisation = 0.333333, 0.416667, 0.5, 0. The peak 0.5 is at 20 m, inside the touchdown range.</p>"
        "<p>[H2] Tension 3000 N = 3 kN at hang-off and −100 N = −0.1 kN minimum at 20 m. Top angle π/18 rad = 10°, dynamic maximum π/9 rad = 20°. Hang-off tension history maximum 3000 N = 3 kN.</p>"
        "<p>[H3] The history 0, 40, 0 MPa gives two half cycles of range 40 MPa, one cycle. Duration 3750 − 150 = 3600 s, so annual cycles = 8760 × 3600 / 3600 × 0.015 × 1 = 131.4. Damage = 131.4 × (40 × 1.2)<sup>3</sup> / (2 × 10<sup>6</sup> × 80<sup>3</sup>) = 131.4 × 110592 / 1.024 × 10<sup>12</sup> = 1.419120 × 10<sup>−5</sup> per year; life = 1 / damage = 70466.2 years. All four hot spots carry the same history, so each has this damage.</p>"
        "<p>[H4] Clearance 2, 0, 1, 0, 0 m at 0 to 40 m with tolerance 0: the last contiguous grounded run is 30 to 40 m, so the final touchdown is 30 m; the contact at 10 m is earlier contact.</p>",
        "<p>The report test [Q] compares the delivered results and a fresh run with H1 to H4 to a relative 1e-12. A negative control regenerates a consistent report with a wrong peak utilisation and requires the hand checks to fail. Two clean builds must give identical bytes, and every manifest digest is read back. The export writes "
        + ", ".join(f"<code>{html.escape(n)}</code>" for n in data["export"]["files"])
        + f"; a second identical call returns the same files after {data['export']['adapter_reads']} adapter read in all, and the written strength document matches the built one apart from its run record. Fixes F1 and F2 have their own tests [T], which fail on the base revision; the package tests [P] still pass.</p>"
        + kit.table(["Case", "Message"], refusal_rows, "Table 6.1. Inputs the package refuses, with the message raised."),
        "<p>Every cell is formatted from the canonical results; values carry 13 significant digits in <a href=\"results.json\">results.json</a>.</p>"
        + kit.table(["Quantity", "Value", "Unit", "Source"], numbers, "Table 7.1. Numbers in this report with their sources (section 10)."),
        "<p>F1 (corrected). <code>schema.number</code> called <code>math.isfinite</code> on the raw value, which raises <code>OverflowError</code> for an integer such as 10<sup>400</sup>. <code>validate_document</code> and <code>build_documents</code> caught it, but the public guards <code>number</code> and <code>vector</code> and <code>native.final_touchdown</code> did not, so a caller expecting <code>ValueError</code> received another exception. The value is now converted first and the overflow is a <code>ValueError</code>.</p>"
        "<p>F2 (corrected). The exporter read case-row fields with <code>float()</code>, which turns <code>True</code> into 1.0, so a boolean outside diameter or wall became 1 mm. The run then failed later with a section or geometry message that did not name the field, or not at all if the snapshot geometry happened to agree. Booleans are now refused with a message naming the field.</p>"
        f"<p>F3 (open). <code>validate_document(…, \"strength\")</code> checks the equivalent-stress profile against its governing envelope, but not <code>effective_tension_kN</code> or <code>bending_moment_kNm</code> against theirs. A strength document whose hang-off tension is changed from 3 to 999 kN validates: the result is <code>{html.escape(data['tampered_tension_validation'])}</code>. The exporter itself writes consistent profiles; the gap matters for documents produced elsewhere.</p>"
        "<p>F4 (open). Each fatigue document covers one sea state; the package does not sum damage across seas at an identical station and fibre, as its <code>aggregation</code> note requires before a maximum is taken. Total fatigue life is therefore not established by this package.</p>"
        "<p>NOT_EVALUATED: reading of any real simulation through the native binding, the qualification of the design case factors and the FAT80 one-slope extension and SCF [B, S], thickness correction, hog, sag and buoyancy-transition regions, multi-sea damage summation and physical validation.</p>",
        "<p>F3 should be closed by checking tension and moment against the same governing envelope as equivalent stress (dynamic maximum, static for a static run). F4 should be served by a separate aggregation step over the per-sea documents. A completed simulation of a public benchmark riser, read back through the native adapter, would be the next validation case.</p>",
        f"<ul><li>[E] {kit.source_link(PACKAGE + '/exporter.py')}: snapshot conversion, allowable, annualisation, export.</li>"
        f"<li>[V] {kit.source_link(PACKAGE + '/schema.py')}: document validation and JSON reading.</li>"
        f"<li>[N] {kit.source_link(PACKAGE + '/native.py')}: final-touchdown search and native adapter.</li>"
        f"<li>[C] {kit.source_link('src/digitalmodel/structural/rainflow_cycles.py')}: rainflow counting.</li>"
        f"<li>[B] {kit.source_link('docs/domains/risers/results-exchange/basis-v1.md')}: design case factors C<sub>f</sub> 1.0 and 1.2 as screening assumptions; 8760-hour year.</li>"
        "<li>[S] FAT80 public comparison, https://strathprints.strath.ac.uk/52862/, section 3.2.1 and Figure 16: 80 MPa range at 2 × 10<sup>6</sup> cycles, m = 3.</li>"
        f"<li>[P] {kit.source_link('tests/riser_results/test_exchange.py')} and {kit.source_link('tests/riser_results/test_native.py')}: package tests.</li>"
        f"<li>[T] {kit.source_link('tests/riser_results/test_input_refusals_7991.py')}: tests of fixes F1 and F2.</li>"
        f"<li>[Q] {kit.source_link(SPEC.report_test)}: hand checks, negative control, links and byte rebuild.</li>"
        "<li>[H1] to [H4]: hand calculations in section 5.</li></ul>",
    ]


def build(scratch, output_dir):
    """Write the five deliverables."""
    data = calculate(scratch)
    kit.build(SPEC, data, sections(data), output_dir)


if __name__ == "__main__":
    kit.main(build, __doc__)
