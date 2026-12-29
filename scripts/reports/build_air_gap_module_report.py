# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the fixed-platform air-gap capability page (#3443) from committed code.

Both --scratch (outside the checkout) and --output-dir must be explicit.
Only public functions of ``asset_integrity.air_gap`` and
``asset_integrity.air_gap_example`` run; every input is synthetic or invented.
"""
from pathlib import Path
import sys

sys.path.insert(0, str(Path(__file__).resolve().parent))
import module_report_kit as kit  # noqa: E402

PACKAGE = "src/digitalmodel/asset_integrity"
SPEC = kit.ReportSpec(
    slug="air_gap",
    title="Fixed-platform air gap under subsidence: capability page",
    subtitle=("Sampled air gap against a supplied minimum, a supplied-coefficient wave-in-deck "
              "screen and a topside-raise lift screen, run on synthetic and invented inputs"),
    package=PACKAGE,
    reviewed_revision="caee20485da1a78ef6daa8ad2e6eaf00c54eeb5d",
    builder="scripts/reports/build_air_gap_module_report.py",
    report_test="tests/reporting/test_air_gap_module_report.py",
    sources=[f"{PACKAGE}/air_gap.py", f"{PACKAGE}/air_gap_example.py",
             f"{PACKAGE}/data/air_gap_example_platform.yml",
             "docs/domains/asset-integrity/air-gap-method.md",
             "tests/asset_integrity/test_air_gap.py",
             "tests/asset_integrity/test_wave_in_deck.py",
             "tests/asset_integrity/test_remediation_screen.py",
             "tests/asset_integrity/test_air_gap_example_platform.py"],
    changes=[{"revision": "A", "date": "2026-12-29", "change":
              "Initial capability page for #3443: API inventory of air_gap and air_gap_example, "
              "the sampled air gap, the wave-in-deck silhouette screen and the remediation screen "
              "worked by hand on the synthetic case of the method document and on the invented "
              "example platform. Corrects the 2015 margin in the docstring of "
              "test_air_gap_example_platform.py (-0.3 m, not -0.8 m). No code change; API RP 2A-WSD C17.6.2 conformance and the "
              "constant-rate subsidence forecast question stay open."},
             {"revision": "B", "date": "2026-12-29", "change":
              "The example loader rejects duplicate YAML keys before screening. "
              "A repeated year could hide a lift above capacity. The example results are unchanged."}],
    readme_intro=("is the capability page of the fixed-platform air-gap engine\n"
                  "(`src/digitalmodel/asset_integrity/air_gap.py`, issue #3443). It runs the public\n"
                  "functions on the synthetic case of the method document and on the invented example\n"
                  "platform and checks every value against hand calculations. API RP 2A-WSD conformance,\n"
                  "metocean criteria and the go/no-go between the remediation options are `NOT_EVALUATED`."),
)
DATUM = "synthetic datum"
INPUTS = {
    "basis": {"deck_underside_m": 10.0, "still_water_m": 2.0, "crest_height_m": 3.0,
              "required_clearance_m": 1.0, "datum": DATUM},
    "samples": {"2000": 0.0, "2001": 2.0, "2002": 4.0, "2003": 5.0, "2004": 6.5},
    "wave_in_deck": {"subsidence_m": 7.0, "height_m": 5.0, "width_m": 30.0, "drag_coefficient": 2.0,
                     "velocity_m_s": 4.0, "water_density_kg_m3": 1025.0, "capped_height_m": 1.5},
    "remediation_through": [2002, 2003, 2004],
    "lift_capacities_m": [2.0, 2.5],
}


def _basis(air_gap):
    b = INPUTS["basis"]
    return air_gap.AirGapBasis(
        deck_underside=air_gap.Elevation(b["deck_underside_m"], b["datum"]),
        still_water=air_gap.Elevation(b["still_water_m"], b["datum"]),
        crest_height_m=b["crest_height_m"], required_clearance_m=b["required_clearance_m"])


def _option_map(screen):
    return {o.name: o.air_gap_sufficient for o in screen.options}


def calculate(scratch):
    """Run the public functions on the synthetic case and the invented platform."""
    kit.check_scratch(scratch)
    from digitalmodel.asset_integrity import air_gap
    from digitalmodel.asset_integrity.air_gap_example import screen_example_platform

    basis = _basis(air_gap)
    samples = [air_gap.SubsidenceSample(int(k), v) for k, v in INPUTS["samples"].items()]
    sampled = air_gap.evaluate_sampled_air_gap(basis, samples[:4])
    w = INPUTS["wave_in_deck"]

    def wid(height):
        return air_gap.screen_wave_in_deck(basis, w["subsidence_m"], air_gap.DeckSilhouette(
            height, w["width_m"], w["drag_coefficient"], w["velocity_m_s"], w["water_density_kg_m3"]))

    loads = {"uncapped": wid(w["height_m"]), "capped": wid(w["capped_height_m"])}
    remediation = {}
    for through in INPUTS["remediation_through"]:
        s = air_gap.screen_remediation_options(basis, samples, through)
        remediation[str(through)] = {"required_lift_m": s.required_lift_m,
                                     "governing_label": s.governing_label,
                                     "first_sampled_breach": s.first_sampled_breach,
                                     "options": _option_map(s), "decision": s.decision}
    capacity = {f"{c:g}": _option_map(air_gap.screen_remediation_options(basis, samples, 2004, c))
                ["raise_topside"] for c in INPUTS["lift_capacities_m"]}
    example = screen_example_platform()
    ex_rem, ex_load = example["remediation"], example["wave_in_deck"]
    return kit.canonical({
        "inputs": INPUTS,
        "sampled": {str(r.date_label): {"clearance_m": r.air_gap.clearance_m,
                                        "margin_m": r.air_gap.margin_m,
                                        "meets": r.air_gap.meets_required_clearance}
                    for r in sampled.samples},
        "first_sampled_breach": sampled.first_sampled_breach,
        "wave_in_deck": {k: {"inundation_m": v.inundation_m, "area_m2": v.area_m2,
                             "force_kN": v.force_kN, "force_elevation_m": v.force_elevation.value_m,
                             "screening_only": v.screening_only} for k, v in loads.items()},
        "remediation": remediation,
        "raise_sufficient_at_capacity_m": capacity,
        "example_platform": {
            "clearance_m": {str(r.date_label): r.air_gap.clearance_m for r in example["history"].samples},
            "margin_m": {str(r.date_label): r.air_gap.margin_m for r in example["history"].samples},
            "first_sampled_breach": example["history"].first_sampled_breach,
            "required_lift_m": ex_rem.required_lift_m,
            "governing_label": ex_rem.governing_label,
            "options": _option_map(ex_rem),
            "wave_in_deck": {"inundation_m": ex_load.inundation_m, "area_m2": ex_load.area_m2,
                             "force_kN": ex_load.force_kN,
                             "force_elevation_m": ex_load.force_elevation.value_m},
        },
    })


def _yes(value):
    return {True: "yes", False: "no", None: "not established"}[value]


def sections(data):
    """The ten section bodies."""
    s, wl, r, ex = data["sampled"], data["wave_in_deck"], data["remediation"], data["example_platform"]
    sampled_rows = [(label, f"{INPUTS['samples'][label]:.1f}", f"{row['clearance_m']:.3f}",
                     f"{row['margin_m']:.3f}", _yes(row["meets"]), "[E, H1]")
                    for label, row in s.items()]
    rem_rows = [(through, f"{row['required_lift_m']:.3f}", str(row["governing_label"]),
                 _yes(row["options"]["continue"]), _yes(row["options"]["raise_topside"]), "[E, H3]")
                for through, row in r.items()]
    ex_rows = [(label, f"{value:.3f}", "[X, H4]") for label, value in ex["clearance_m"].items()]
    numbers = kit.number_rows([
        ("Wave-in-deck inundation, 5 m silhouette", wl["uncapped"]["inundation_m"], "m", "[E, H2]"),
        ("Wave-in-deck force, 5 m silhouette", wl["uncapped"]["force_kN"], "kN", "[E, H2]"),
        ("Force elevation, 5 m silhouette", wl["uncapped"]["force_elevation_m"], "m", "[E, H2]"),
        ("Wave-in-deck force, 1.5 m silhouette (height cap governs)", wl["capped"]["force_kN"], "kN", "[E, H2]"),
        ("Force elevation, 1.5 m silhouette", wl["capped"]["force_elevation_m"], "m", "[E, H2]"),
        ("Example platform: required lift through 2030", ex["required_lift_m"], "m", "[X, H4]"),
        ("Example platform: wave-in-deck inundation at 2030", ex["wave_in_deck"]["inundation_m"], "m", "[X, H4]"),
        ("Example platform: wave-in-deck force at 2030", ex["wave_in_deck"]["force_kN"], "kN", "[X, H4]"),
        ("Example platform: force elevation at 2030", ex["wave_in_deck"]["force_elevation_m"], "m", "[X, H4]"),
    ])
    inventory = kit.inventory(PACKAGE, [
        ("air_gap", "elevations m on one datum label, crest above still water m, required clearance m, "
                    "subsidence m per integer annual label, silhouette height and width m, Cd, speed m/s, "
                    "density kg/m³, optional jacking capacity m → clearance and margin m, first sampled "
                    "breach, inundation m, area m², force kN and its elevation m, required lift m, options"),
        ("air_gap_example", "invented platform YAML → sampled history, wave-in-deck screen at the end of the "
                            "target life and remediation screen"),
    ])
    return [
        "<p>The air-gap engine answers one question for a subsiding fixed platform: in which supplied "
        "year does the gap between the wave crest and the deck underside first fall below the supplied "
        f"minimum, and what follows from that. On the synthetic case of the method document the first "
        f"sampled breach is {data['first_sampled_breach']} [H1]; a crest 2 m into a 5 m deck silhouette "
        f"gives a screening drag load of {wl['uncapped']['force_kN']:.1f} kN [H2]; and the deck raise "
        f"that restores the minimum through 2004 is {r['2004']['required_lift_m']:.3f} m [H3]. On the "
        f"invented example platform the first sampled breach is {ex['first_sampled_breach']}, the "
        f"required lift through 2030 is {ex['required_lift_m']:.3f} m against a 3.000 m jacking "
        f"capacity, and the end-of-life deck load is {ex['wave_in_deck']['force_kN']:.1f} kN [H4]. "
        "Every value equals an independent hand calculation. The choice between continuing, raising "
        "the topside and decommissioning is not made by the engine; API RP 2A-WSD C17.6.2 conformance "
        "is not established (section 8).</p>",
        f"<p>The reviewed baseline is <code>{SPEC.reviewed_revision}</code>. Revision B changes "
        "the example loader [X] and its test [T4] to reject duplicate keys. The engine sits on the fixed-platform fitness-for-service line, catalog entry "
        "<code>upstream-offshore-fixed</code>, mechanism \"scour, subsidence, marine growth beyond "
        "design\", engine <code>air-gap</code>, status <code>engine</code> [C]. It is geometry and "
        "supplied-coefficient drag only: the caller supplies every elevation, the crest height, the "
        "subsidence history, the minimum clearance, the drag inputs and the jacking capacity [M].</p>"
        + inventory,
        "<p>Two input sets are used. The synthetic case is the one of the method document [M], extended "
        "by one sample (2004, 6.5 m) as in its remediation example. The invented platform is the data "
        "file [Y], which labels itself <code>invented: true</code>. Neither carries a metocean "
        "criterion or a code value.</p>"
        + kit.table(["Input", "Synthetic case [M]", "Invented platform [Y]"], [
            ("Datum label", DATUM, "LAT (invented)"),
            ("Deck underside D", "10.0 m", "18.0 m"),
            ("Still water W (with surge)", "2.0 m", "2.5 m"),
            ("Crest height above still water C", "3.0 m", "12.0 m"),
            ("Required clearance", "1.0 m", "1.5 m"),
            ("Subsidence samples S", "2000: 0, 2001: 2.0, 2002: 4.0, 2003: 5.0, 2004: 6.5 m",
             "1995 to 2030 every 5 years: 0, 0.4, 1.0, 1.6, 2.3, 2.9, 3.6, 4.2 m"),
            ("Target life through", "2002, 2003 and 2004", "2030"),
            ("Jacking capacity", "none, then 2.0 m and 2.5 m", "3.0 m"),
            ("Deck silhouette", "5 m (then 1.5 m) high, 30 m wide, Cd 2.0, V 4 m/s, ρ 1025 kg/m³, at S = 7 m",
             "3 m high, 40 m wide, Cd 2.5, V 8 m/s, ρ 1025 kg/m³, at the 2030 sample"),
        ], "Table 3.1. Synthetic and invented inputs; none is a measurement or a code value."),
        "<p>[E] clearance = D − S − W − C and margin = clearance − required clearance; the minimum is "
        "met when clearance ≥ required clearance, so equality meets it. Samples are evaluated in the "
        "supplied order; no rate is fitted, nothing is interpolated or extrapolated, and the first "
        "sampled breach is the first supplied label below the minimum, not a crossing date.</p>"
        "<p>Wave-in-deck screen: h = min(max(0, (W + C) − (D − S)), silhouette height), A = h × width, "
        "F = 0.5 ρ Cd V² A, acting at D − S + h/2 (OpenStax <i>University Physics</i> vol. 1, §6.4 and "
        "§9.6, as cited in [M]). The result carries <code>screening_only = true</code>.</p>"
        "<p>Remediation screen: raising the deck by L adds L to every sampled clearance, so the "
        "required lift is max(0, max(required clearance − clearance)) over the samples up to the end "
        "of the target life, which a supplied sample must carry. <code>continue</code> is decided on "
        "air gap alone, <code>raise_topside</code> against a supplied capacity (None without one) and "
        "<code>decommission</code> is never decided.</p>",
        "<p>[H1] With D − W − C = 10 − 2 − 3 = 5 m, clearance = 5 − S and margin = 4 − S: 2000: 5 and "
        "4; 2001: 3 and 2; 2002: 1 and 0 (equality meets the minimum); 2003: 0 and −1, the first sampled "
        "breach.</p>"
        "<p>[H2] At S = 7 m the lowered underside is 10 − 7 = 3 m and the crest 2 + 3 = 5 m, so h = 2 m "
        "below the 5 m cap; A = 2 × 30 = 60 m²; F = 0.5 × 1025 × 2.0 × 4² × 60 = 984 000 N = 984.0 kN "
        "at 3 + 2/2 = 4.000 m. With a 1.5 m silhouette the cap governs: A = 45 m², F = 738.0 kN at "
        "3 + 0.75 = 3.750 m.</p>"
        "<p>[H3] The shortfall is S − 4 m. Through 2002 the largest is 0, no breach, no lift; through "
        "2003 it is 5 − 4 = 1 m (governing 2003); through 2004 it is 6.5 − 4 = 2.5 m (governing 2004). "
        "A 2.0 m capacity is short of 2.5 m; a 2.5 m capacity meets it.</p>"
        "<p>[H4] Invented platform: clearance = 18.0 − S − 2.5 − 12.0 = 3.5 − S and margin = 2.0 − S. "
        "The first sample with S above 2.0 m is 2015 (S = 2.3 m, clearance 1.2 m, margin −0.3 m). The largest shortfall "
        "is 4.2 − 2.0 = 2.2 m at 2030, within the 3.0 m capacity. At 2030 the lowered underside is "
        "18.0 − 4.2 = 13.8 m and the crest 2.5 + 12.0 = 14.5 m, so h = 0.7 m, A = 0.7 × 40 = 28 m², "
        "F = 0.5 × 1025 × 2.5 × 8² × 28 = 2 296 000 N = 2296.0 kN at 13.8 + 0.35 = 14.150 m.</p>",
        "<p>The report test [Q] compares a fresh run and the delivered results with H1 to H4 at a "
        "relative 1e-12. A negative control regenerates a consistent report with a wrong force and "
        "requires the hand checks to fail. Two clean builds must give identical bytes, every manifest "
        "digest is read back and the method, engine and tests are checked against the baseline "
        "with separate revision B checksums for [X] and [T4]. The "
        "engine's own tests [T1] to [T4] assert the same hand values and the input refusals "
        "(datum mismatch, non-finite, boolean and negative magnitudes, unordered labels).</p>",
        "<p>Every cell is formatted from the canonical results; values carry 13 significant digits in "
        "<a href=\"results.json\">results.json</a>.</p>"
        + kit.table(["Annual label", "S (m)", "Clearance (m)", "Margin (m)", "Meets the minimum", "Source"],
                    sampled_rows, "Table 7.1. Sampled air gap, synthetic case.")
        + kit.table(["Target life through", "Required lift (m)", "Governing label", "Continue sufficient",
                     "Raise sufficient (no capacity)", "Source"],
                    rem_rows, "Table 7.2. Remediation screen, synthetic case.")
        + kit.table(["Annual label", "Clearance (m)", "Source"], ex_rows,
                    "Table 7.3. Sampled air gap, invented example platform.")
        + kit.table(["Quantity", "Value", "Unit", "Source"], numbers,
                    "Table 7.4. Screening loads and lifts with their sources (section 10)."),
        "<p>No new finding. The limits below are those recorded on the engine and in issue #3443.</p>"
        "<ul><li>API RP 2A-WSD C17.6.2 (the wave-in-deck silhouette procedure): the edition, clause "
        "and coefficient values are not established; no official copy has been read, so the engine "
        "hard-codes no coefficient and the caller supplies Cd, the speed and any kinematics and "
        "blockage factors.</li>"
        "<li>Whether a supplied constant-rate subsidence forecast, reported as the first sampled "
        "breach year, is accepted as a design input is an open owner question on #3443.</li>"
        "<li>NOT_EVALUATED: metocean crest selection by return period, datum conversion, subsidence "
        "uncertainty, global platform strength under the deck load, jacking and lift feasibility, "
        "manning and shut-in limits, decommissioning timing and cost, and the economic go/no-go.</li>"
        "</ul>",
        "<p>The C17.6.2 clause and coefficients should be read from an official API RP 2A-WSD copy "
        "and pinned in a test before the screen is offered beyond screening. The owner decision on "
        "constant-rate subsidence forecasts should be recorded on #3443 before a forecast sample is "
        "used as a design input.</p>",
        f"<ul><li>[E] {kit.source_link(PACKAGE + '/air_gap.py')}: air gap, wave-in-deck and "
        "remediation screens.</li>"
        f"<li>[X] {kit.source_link(PACKAGE + '/air_gap_example.py')}: invented example platform run.</li>"
        f"<li>[Y] {kit.source_link(PACKAGE + '/data/air_gap_example_platform.yml')}: invented platform "
        "data, labelled.</li>"
        f"<li>[M] {kit.source_link('docs/domains/asset-integrity/air-gap-method.md')}: method, datum "
        "contract, synthetic hand calculations and limits.</li>"
        f"<li>[C] {kit.source_link(PACKAGE + '/data/ffs_offering_catalog.yml')}: offering catalog, "
        "entry <code>upstream-offshore-fixed</code>.</li>"
        f"<li>[T1] {kit.source_link('tests/asset_integrity/test_air_gap.py')}, "
        f"[T2] {kit.source_link('tests/asset_integrity/test_wave_in_deck.py')}, "
        f"[T3] {kit.source_link('tests/asset_integrity/test_remediation_screen.py')}, "
        f"[T4] {kit.source_link('tests/asset_integrity/test_air_gap_example_platform.py')}: engine tests.</li>"
        f"<li>[Q] {kit.source_link(SPEC.report_test)}: hand checks, negative control, links and byte "
        "rebuild.</li>"
        "<li>[H1] to [H4]: hand calculations in section 5.</li>"
        "<li>OpenStax, <i>University Physics</i>, volume 1, "
        "<a href=\"https://openstax.org/books/university-physics-volume-1/pages/6-4-drag-force-and-terminal-speed\">§6.4</a> "
        "and <a href=\"https://openstax.org/books/university-physics-volume-1/pages/9-6-center-of-mass\">§9.6</a>.</li></ul>",
    ]


def build(scratch, output_dir):
    """Write the five deliverables."""
    data = calculate(scratch)
    kit.build(SPEC, data, sections(data), output_dir)


if __name__ == "__main__":
    kit.main(build, __doc__)
