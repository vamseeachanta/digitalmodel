# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the tug module report (#7113) from committed code.

Both --scratch (outside the checkout) and --output-dir must be explicit.
Only public package functions run on synthetic inputs; no licensed text is used.
"""
import hashlib
import json
import math
from pathlib import Path
import sys

sys.path.insert(0, str(Path(__file__).resolve().parent))
import module_report_kit as kit  # noqa: E402

PACKAGE = "src/digitalmodel/tug"
REVIEWED_REVISION = "eee3303b5df22070a0ffaf14a3811e2c7f11628f"
# Package digests at REVIEWED_REVISION. A file whose current bytes differ is
# listed under changed_since_review in the manifest.
REVIEWED_SOURCES = {
    "src/digitalmodel/tug/__init__.py":
        "ffccd7a1ecd7cad4921402526fda74a76b161f6c4cc152f6efa0590630418ae6",
    "src/digitalmodel/tug/_inputs.py":
        "8dc20e6490ebe12c1f1c16943b8b666e51f6bc0e11fecf854f04d8728a3824a0",
    "src/digitalmodel/tug/bollard_pull.py":
        "cffb7e7c952d0dc61777bb53fcb3ed356bd21b977f28fd047c21ba5d5cf6942a",
    "src/digitalmodel/tug/constants.py":
        "0e703efb289125d53ade9f9c454928204bc31b83b50746676d5d1b182997dfe0",
    "src/digitalmodel/tug/fendering.py":
        "c8484a3e308d891179cbf2461b259a40debc2c867639d7ad870729bc01809415",
    "src/digitalmodel/tug/towline.py":
        "536222b7330157764acfd55e037498daf2df21b0c72ec4f0f00104faa7785365",
}
MODULES = ("__init__", "_inputs", "constants", "bollard_pull", "towline", "fendering")
SPEC = kit.ReportSpec(
    slug="tug",
    title="Tug module analysis",
    subtitle="Bollard pull, escort force, required bollard pull, towline MBL, snap-back energy "
             "and berthing energy",
    package=PACKAGE,
    reviewed_revision=REVIEWED_REVISION,
    builder="scripts/reports/build_tug_module_report.py",
    report_test="tests/reporting/test_tug_module_report.py",
    sources=[f"{PACKAGE}/{name}.py" for name in MODULES],
    changes=[{"revision": "A", "date": "2026-12-25", "change":
              "Initial module report for #7113: public API inventory of the bollard pull, "
              "towline and fendering core, a synthetic worked example checked against hand "
              "calculations, input fix F1 (bollard_pull and escort_force accepted NaN, inf and "
              "booleans), open findings F2 and F3."},
             {"revision": "B", "date": "2026-12-26", "change":
              "Recomputed on the module's current air density, 0.001222 t/m3 (DNV-OS-C301, "
              "April 2011, Ch. 2 Sec. 1 B101; it was 0.00122): tow wind force 9.952 to 9.969 t "
              "and required pull 22.176 to 22.197 t. No other value changes."},
             {"revision": "C", "date": "2026-12-26", "change":
              "Rebinds the reviewed source revision to main commit bc9fc2b9 (the squash merge "
              "of #7185), which holds the bound source bytes. The earlier revision 47d2da49 is "
              "not a commit of main (#8532). No reported value changes."},
             {"revision": "D", "date": "2026-12-26", "change":
              "Refresh the source record after marking the ROM bollard pull basis as assumed "
              "in the package overview. The worked results are unchanged."},
             {"revision": "E", "date": "2026-12-27", "change":
              "Rebinds the reviewed source revision to main commit eee3303b (the squash merge "
              "of #8831), which holds the bound source bytes. The earlier revision b36466aa is "
              "not a commit of main (#8950). No reported value changes."},
             {"revision": "F", "date": "2026-12-30", "change":
              "The towline result adds a sourced caution about securing shackle pins. "
              "The reviewed revision stays eee3303b; towline.py changed after it and the "
              "manifest lists it under changed_since_review with its reviewed digest. "
              "The worked loads and strength checks are unchanged."}],
    readme_intro=("inventories the bollard pull, towline and fendering API of\n"
                  "`src/digitalmodel/tug`, works one synthetic example against independent\n"
                  "hand calculations and records fix F1 and open findings F2 and F3. All\n"
                  "inputs are synthetic; class-rule values against the publisher copies and\n"
                  "physical validation are `NOT_EVALUATED`."),
)
INPUTS = {
    "bollard_pull": {"installed_power_kw": 3000.0, "propulsion": "asd"},
    "escort": {"speed_kn": 10.0, "lateral_area_m2": 100.0},
    "required_bp": {"wind_area_m2": 400.0, "shape_coefficient": 1.0, "height_coefficient": 1.0,
                    "wind_speed_m_s": 20.0, "current_speed_m_s": 1.0, "bow_area_m2": 100.0,
                    "drag_coefficient": 1.0, "beam_m": 20.0, "hs_m": 2.0,
                    "reflection_coefficient": 0.5, "tug_efficiency": 0.8},
    "snapback": {"line_load_t": 50.0, "line_length_m": 100.0, "line_mbl_t": 100.0,
                 "elongation_at_break": 0.2},
    "berthing": {"displacement_t": 10000.0, "approach_speed_m_s": 0.2,
                 "fender_rated_energy_kj": 300.0, "mass_coefficient": 1.5,
                 "eccentricity_coefficient": 0.7, "softness_coefficient": 1.0},
}


def calculate(scratch):
    """Run the public functions on the synthetic inputs."""
    kit.check_scratch(scratch)
    from digitalmodel.tug.bollard_pull import (
        WindPart, bollard_pull, escort_force, required_bollard_pull,
    )
    from digitalmodel.tug.fendering import berthing_energy
    from digitalmodel.tug.towline import snapback_recoil_energy, towline_load

    b = INPUTS["bollard_pull"]
    bp = bollard_pull(b["installed_power_kw"], b["propulsion"])
    e = INPUTS["escort"]
    esc = escort_force(e["speed_kn"], e["lateral_area_m2"], bp.bp_ahead_t)
    r = dict(INPUTS["required_bp"])
    part = WindPart(r.pop("wind_area_m2"), r.pop("shape_coefficient"), r.pop("height_coefficient"))
    req = required_bollard_pull(wind_parts=[part], **r)
    tl = towline_load(bp.bp_ahead_t, "DNV")
    tl_2010 = towline_load(bp.bp_ahead_t, "DNV-2010")
    tl_abs = towline_load(bp.bp_ahead_t, "ABS")
    snap = snapback_recoil_energy(**INPUTS["snapback"])
    berth = berthing_energy(**INPUTS["berthing"])
    probes = {}
    for label, call in (("power_nan", lambda: bollard_pull(math.nan, "asd")),
                        ("power_true", lambda: bollard_pull(True, "asd")),
                        ("escort_speed_nan", lambda: escort_force(math.nan, 100.0, 43.5))):
        try:
            call()
            probes[label] = "accepted"
        except ValueError:
            probes[label] = "refused"
    return kit.canonical({
        "inputs": INPUTS,
        "bollard_pull": {"ahead_t": bp.bp_ahead_t, "astern_t": bp.bp_astern_t,
                         "transverse_t": bp.transverse_pull_t},
        "escort": {"steering_t": esc.steering_force_t, "braking_t": esc.braking_force_t,
                   "exceeds_bollard_pull": esc.exceeds_bollard_pull},
        "required_bp": {"wind_t": req.wind_t, "current_t": req.current_t,
                        "wave_drift_t": req.wave_drift_t, "required_t": req.required_bp_t},
        "towline": {"dnv_factor": tl.safety_factor, "dnv_required_mbl_t": tl.required_mbl_t,
                    "dnv_2010_factor": tl_2010.safety_factor, "abs_factor": tl_abs.safety_factor,
                    "dnv_rule": tl.rule},
        "snapback_kj": snap,
        "berthing": {"energy_kj": berth.berthing_energy_kj, "utilisation": berth.utilisation,
                     "adequate": berth.adequate},
        "f1_probes": probes,
    })


def sections(data):
    """The ten section bodies."""
    bp, esc, req, tl, berth = (data[k] for k in
                               ("bollard_pull", "escort", "required_bp", "towline", "berthing"))
    numbers = kit.number_rows([
        ("Ahead bollard pull", bp["ahead_t"], "t", "[B, H1]"),
        ("Astern bollard pull", bp["astern_t"], "t", "[B, H1]"),
        ("Escort steering force at 10 kn", esc["steering_t"], "t", "[B, H2]"),
        ("Escort braking force at 10 kn", esc["braking_t"], "t", "[B, H2]"),
        ("Wind load", req["wind_t"], "t", "[B, H3]"),
        ("Current load", req["current_t"], "t", "[B, H3]"),
        ("Wave drift load", req["wave_drift_t"], "t", "[B, H3]"),
        ("Required bollard pull", req["required_t"], "t", "[B, H3]"),
        ("DNV 2020 utility factor K", tl["dnv_factor"], "-", "[T, H4]"),
        ("Required towline MBL (DNV 2020)", tl["dnv_required_mbl_t"], "t", "[T, H4]"),
        ("Snap-back stored energy", data["snapback_kj"], "kJ", "[T, H5]"),
        ("Berthing energy", berth["energy_kj"], "kJ", "[F, H6]"),
        ("Fender utilisation", berth["utilisation"], "-", "[F, H6]"),
    ])
    inventory = kit.inventory(PACKAGE, [
        ("_inputs", "scalar check: refuses booleans, text, arrays and complex"),
        ("constants", "bollard pull factors t/kW, fractions, densities t/m³, reflection R"),
        ("bollard_pull", "power kW → pull t; speed kn, area m² → escort force t; loads → required pull t"),
        ("towline", "bollard pull t → class factor, required MBL t; load t, length m → recoil kJ; bridle t"),
        ("fendering", "fleet contact bands m → fender height m; displacement t, speed m/s → energy kJ"),
    ])
    return [
        f"<p>The bollard pull, towline and fendering functions of <code>tug</code> reproduce independent hand values for every number in this report: a 3000 kW ASD tug gives {bp['ahead_t']:.3f} t ahead [H1], the DNV 2020 utility factor at that pull is {tl['dnv_factor']:.3f} and the required towline MBL {tl['dnv_required_mbl_t']:.3f} t [H4], and a 10 000 t vessel at 0.2 m/s needs {berth['energy_kj']:.3f} kJ of fender energy [H6]. The code review found one defect class, fixed here (F1, section 8): <code>bollard_pull</code> and <code>escort_force</code> accepted NaN, inf and booleans, so a NaN power returned a NaN pull and a NaN speed an escort force flagged as exceeding the bollard pull. Open findings F2 and F3 change no value.</p>",
        f"<p>Reviewed source revision: <code>{SPEC.reviewed_revision}</code>. Files changed since that review: {changed_text()}. The package supports tug selection and towing safety: bollard pull from installed power, escort forces, the pull to hold a tow, towline MBL by class rule, snap-back energy, fender height and berthing energy. Report scope is the core in the table below; <code>stability_girting</code>, <code>jackup_wet_tow</code> and <code>emissions</code> are not exercised here and are listed in the module knowledge pack.</p>{inventory}",
        "<p>All inputs are synthetic and chosen so every result is a short closed form.</p>"
        + kit.table(["Input", "Value and units", "Basis"], [
            ("Tug", "3000 kW, ASD (factor 0.0145 t/kW, astern 0.95, transverse 1.00 from constants)", "Synthetic power; module constants"),
            ("Escort", "10 kn, lateral area 100 m², C_L = 1.6, C_D = 0.9 (defaults)", "Synthetic"),
            ("Tow", "wind 400 m² at C_s = C_h = 1, 20 m/s; current 1 m/s on 100 m², C_D = 1; beam 20 m, Hs 2 m, R = 0.5; efficiency 0.8", "Synthetic"),
            ("Towline", "bollard pull 43.5 t; DNV 2020, DNV 2010 and ABS 2014 rules", "Synthetic pull; module rule register"),
            ("Snap-back", "load 50 t, length 100 m, MBL 100 t, elongation at break 0.2", "Synthetic"),
            ("Berthing", "10 000 t, 0.2 m/s, C_m = 1.5, C_e = 0.7, C_s = 1.0, fender rated 300 kJ", "Synthetic"),
        ], "Table 3.1. Synthetic inputs."),
        "<p>[B] BP = factor × power; escort F = ½ ρ V² A C; wind F = ½ ρ_air V² Σ C_s C_h A (DNV-OS-C301, April 2011, Ch. 2 Sec. 1 B101); current F = ½ ρ V² A C_D (DNV-RP-H103, 2011, 3.2.4.1); zero-speed wave drift F = ρ g B (R Hs)²/8 (DNV-RP-H103, 2011, 7.2.6.4); required pull = Σ F / efficiency; one tonne-force is 9.80665 kN. [T] Required MBL = BP × dynamic factor × K(BP), with K from the cited class rule; snap-back U = F²/(2k), k = MBL g/(L ε). [F] Berthing E = ½ M V² C_m C_e C_s; utilisation E/E_rated.</p>",
        "<p>[H1] 0.0145 × 3000 = 43.500 t; astern 0.95 × 43.5 = 41.325 t; transverse 1.00 × 43.5 = 43.500 t.</p>"
        "<p>[H2] V = 10 × 0.514444 = 5.14444 m/s; q = ½ × 1025 × 5.14444² = 13 563.4 Pa; steering = q × 100 × 1.6/9806.65 = 221.294 t; braking = q × 100 × 0.9/9806.65 = 124.478 t. The steering force exceeds the 43.5 t bollard pull.</p>"
        "<p>[H3] Wind = ½ × 0.001222 × 20² × 400/9.80665 = 9.969 t; current = ½ × 1.025 × 1² × 100/9.80665 = 5.226 t; drift = 1.025 × 9.80665 × 20 × 1²/8/9.80665 = 2.563 t; required = (9.969 + 5.226 + 2.563)/0.8 = 22.197 t.</p>"
        "<p>[H4] T_b = 43.5 × 9.80665 = 426.589 kN, inside 200–1000 kN, so K = 2.625 − 426.589/1600 = 2.358; MBL = 43.5 × 2.358 = 102.590 t. DNV 2010: 3.64 − 0.8 × 43.5/50 = 2.944. ABS 2014: 2.000.</p>"
        "<p>[H5] With g = 9806.65 N per tonne-force, U = F² L ε/(2 MBL g) = (50 g)² × 100 × 0.2/(2 × 100 g) = 250 g J = 2451.663 kJ.</p>"
        "<p>[H6] E = ½ × 10⁷ × 0.2² × 1.5 × 0.7 × 1.0/1000 = 210.000 kJ; utilisation 210/300 = 0.700.</p>",
        "<p>The report test [Q] compares the delivered results and a fresh run of the public functions with H1 to H6 at relative tolerance 1e-9, and checks that the F1 probes are refused. A negative control regenerates a consistent report with a wrong required MBL and requires the hand checks to fail. Two clean builds must give identical bytes, equal to the committed files, and every manifest digest is read back. The F1 regressions are in <code>tests/tug/test_bollard_escort_nonfinite_7113.py</code>.</p>",
        "<p>Every cell is formatted from the canonical results; values carry 13 significant digits in <a href=\"results.json\">results.json</a>.</p>"
        + kit.table(["Quantity", "Value", "Unit", "Source"], numbers, "Table 7.1. Numbers in this report with their sources (section 10)."),
        "<p>F1 (fixed). <code>bollard_pull</code> checked only <code>installed_power_kw &lt;= 0</code>, which is False for NaN, and never checked <code>factor_t_per_kw</code>: NaN power returned a NaN pull, inf an inf pull, <code>True</code> a pull of 0.0145 t and a factor of −0.01 a pull of −30 t. <code>escort_force</code> accepted NaN or inf speed and area and any bollard pull, and returned a NaN or inf force with <code>exceeds_bollard_pull = True</code>. Both now pass every numeric input through the shared <code>_finite</code> check and refuse a non-positive factor and a negative bollard pull.</p>"
        "<p>F2 (open, not changed). The bollard-pull factors, astern and transverse fractions in <code>constants.py</code> are described as typical industry values with no source edition or table; the bollard pull of H1 is therefore an estimate whose basis is not established. A cited source or a measured bollard-pull certificate should replace them before a design use.</p>"
        "<p>F3 (open, not changed). <code>snapback_recoil_energy</code> tests <code>math.isfinite</code> only, so <code>True</code> is read as 1 t; the rest of the package refuses booleans through <code>_number</code>.</p>"
        "<p>NOT_EVALUATED: the class-rule factors against the publisher copies (the module's rule register cites rule, edition and clause); escort lift and drag coefficients against model tests; the girting, wet-tow and emissions modules; physical validation against measured tug performance.</p>",
        "<p>F2 should be resolved by citing a source for each factor. F3 should be fixed with the shared <code>_number</code> check and a regression test.</p>",
        f"<ul><li>[B] {kit.source_link(PACKAGE + '/bollard_pull.py')} and {kit.source_link(PACKAGE + '/constants.py')}: DNV-OS-C301 (April 2011) Ch. 2 Sec. 1 B101; DNV-RP-H103 (April 2011) 3.2.4.1, 7.2.6.3–7.2.6.4, Table 7-1.</li>"
        f"<li>[T] {kit.source_link(PACKAGE + '/towline.py')}: DNVGL-RU-SHIP Pt.5 Ch.10 Sec.11 [3.6.3] (July 2020); DNV ship rules Pt.5 Ch.7 Sec.2 D104 Table D1 (January 2010); ABS Rules for Steel Vessels Under 90 m (2014) 5-11-1/9.3.</li>"
        f"<li>[F] {kit.source_link(PACKAGE + '/fendering.py')}: berthing energy and fender height.</li>"
        f"<li>[I] {kit.source_link(PACKAGE + '/_inputs.py')}: shared scalar input check.</li>"
        f"<li>[Q] {kit.source_link(SPEC.report_test)}: hand checks, negative control, links and byte rebuild.</li>"
        "<li>[H1] to [H6]: hand calculations in section 5.</li></ul>",
    ]


def changed_since_review():
    """Package files whose current bytes differ from REVIEWED_REVISION."""
    return sorted(path for path, digest in REVIEWED_SOURCES.items() if hashlib.sha256((kit.ROOT / path).read_bytes()).hexdigest() != digest)


def changed_text():
    changed = changed_since_review()
    return ", ".join(f"<code>{path}</code>" for path in changed) if changed else "none"


def check_reviewed_revision(manifest):
    """The pin holds the reviewed digests and every other difference is declared.

    Raises AssertionError on a mismatch; LookupError only when a shallow
    checkout lacks the commit, so callers may skip, not pass.
    """
    revision = manifest["reviewed_source_revision"]
    assert revision == SPEC.reviewed_revision, "manifest revision differs from the builder"
    assert kit.FULL_SHA.fullmatch(revision), revision
    if kit._git("cat-file", "-e", f"{revision}^{{commit}}").returncode:
        if kit._git("rev-parse", "--is-shallow-repository").stdout.strip() == b"true":
            raise LookupError(f"{revision} is not in this shallow checkout")
        raise AssertionError(f"reviewed revision {revision} is not a commit of this repository")
    reviewed = manifest["reviewed_sources"]
    assert set(reviewed) == set(SPEC.sources) == set(REVIEWED_SOURCES), "review must cover every package source"
    for path, digest in reviewed.items():
        assert digest == REVIEWED_SOURCES[path], path
        shown = kit._git("show", f"{revision}:{path}")
        assert shown.returncode == 0, f"{path} does not exist at {revision}"
        assert hashlib.sha256(shown.stdout).hexdigest() == digest, f"{path} at {revision} differs from the reviewed digest"
    changed = sorted(path for path in reviewed if manifest["sources"][path] != reviewed[path])
    assert changed == manifest["changed_since_review"], "changed_since_review is incomplete"


def build(scratch, output_dir):
    """Write the five deliverables and record the reviewed baseline."""
    data = calculate(scratch)
    kit.build(SPEC, data, sections(data), output_dir)
    path = Path(output_dir) / "manifest.json"
    manifest = json.loads(path.read_text(encoding="utf-8"))
    manifest["reviewed_sources"] = dict(REVIEWED_SOURCES)
    manifest["changed_since_review"] = changed_since_review()
    path.write_text(kit.json_text(manifest), encoding="utf-8", newline="\n")


if __name__ == "__main__":
    kit.main(build, __doc__)
