"""Independent checks of the three worked VIV screens and their published evidence."""

import json
import math
import subprocess
import sys
import xml.etree.ElementTree as ET

import pytest
import yaml

from scripts.riser_capability import build_riser_viv_worked_configurations as builder

INPUTS = builder.ROOT / builder.INPUTS
OUTPUT = builder.ROOT / builder.OUTPUT
CASES = {
    # water depth, span, OD, ID, mass per length, top tension (SI)
    "viv-drilling-1524m": (1524, 1524, 0.5334, 0.48895, 750, 6000000),
    "viv-ttr-1500m": (1500, 1500, 0.2731, 0.2223, 250, 3000000),
    "viv-scr-1500m": (1500, 300, 0.27305, 0.230174, 230, 2422840),
}
PROFILES = {
    "uniform": [(0, 0.22), (1, 0.22)],
    "linear": [(0, 0.30), (1, 0.05)],
    "slab": [(0, 0.36), (0.25, 0.36), (0.25, 0.12), (1, 0.12)],
}


@pytest.fixture(scope="module")
def results():
    """Regenerate with the real router and test the serialized evidence."""
    outputs = builder.build_outputs()
    assert builder.write_or_check(outputs, check=True) == 0
    data = json.loads(outputs[builder.OUTPUT / "viv-results.json"])
    assert [case["case_id"] for case in data["cases"]] == list(CASES)
    return data["cases"]


@pytest.mark.parametrize("index", range(3))
def test_profiles_and_mode_values(results, index):
    case = results[index]
    depth, length, od, bore, mass, top = CASES[case["case_id"]]
    assert case["depth_m"] == depth
    assert [p["name"] for p in case["profiles"]] == list(PROFILES)
    for profile in case["profiles"]:
        text = (INPUTS / profile["input"]).read_text(encoding="utf-8")
        assert "depth (m) and speed (m/s) both assumed" in text
        document = yaml.safe_load(text)
        assert document["basename"] == "viv_screening"
        settings = document["viv_screening"]
        assert "unit_modal_stress_MPa" not in settings
        structure = settings["structure"]
        assert structure["boundary"] == "pinned_pinned"
        assert [structure[k] for k in ("length_m", "outer_diameter_m", "inner_diameter_m",
                                      "mass_per_length_kg_m", "effective_tension_N")] == [length, od, bore, mass, top]
        env = settings["environment"]
        stations = env["current"]["profile"]
        assert [(p["depth_m"] / length, p["speed_m_s"]) for p in stations] == PROFILES[profile["name"]]
        speeds = [p["speed_m_s"] for p in stations]
        assert env["mass_ratio"] == pytest.approx(mass / (1025 * math.pi * od**2 / 4))
        assert [r["tension_change_percent"] for r in profile["runs"]] == [0, -20, 20]
        for run in profile["runs"]:
            tension = top * (1 + run["tension_change_percent"] / 100)
            assert run["effective_tension_N"] == pytest.approx(tension)
            assert len(run["modes"]) == settings["n_modes"]
            assert run["modes"][-1]["Vr_hi"] < 1
            peak = math.exp(-0.15 * math.pi**2 * env["mass_ratio"] * env["damping_ratio"])
            # The steady-current in-line band applies only for Ks <= 1.8 (#5718).
            assert math.pi**2 * env["mass_ratio"] * env["damping_ratio"] <= 1.8
            for n, mode in enumerate(run["modes"], 1):
                check_mode(mode, n, length, od, bore, mass, tension, speeds, peak)


def check_mode(mode, n, length, od, bore, mass, tension, speeds, peak):
    """Direct dispersion relation and factorised amplitude curve, independent of the router."""
    assert mode["mode"] == n
    k = n * math.pi / length
    ei = 207e9 * math.pi * (od**4 - bore**4) / 64
    beam = math.sqrt((ei * k**4 + tension * k**2) / mass) / (2 * math.pi)
    string = n / (2 * length) * math.sqrt(tension / mass)
    assert mode["f_n_Hz"] == pytest.approx(beam, rel=1e-10)
    assert mode["string_Hz"] == pytest.approx(string, abs=1e-12)
    assert mode["difference_percent"] == pytest.approx(100 * (beam / string - 1), abs=1e-7)
    assert mode["string_dominated"] == (ei * k**2 <= 0.1 * tension)
    if mode["string_dominated"]:
        assert abs(mode["difference_percent"]) <= 5
    low, high = min(speeds) / (beam * od), max(speeds) / (beam * od)
    assert [mode["Vr_lo"], mode["Vr_hi"]] == pytest.approx([low, high], rel=1e-10)
    cf = max(3, low) <= min(16, high)
    # DNV-RP-C205 (October 2010) Sec. 9.6.3.2, p. 94: steady-current in-line band
    # 1.0 to 4.5; every worked case has Ks well below the 1.8 limit (#5718).
    il = max(1, low) <= min(4.5, high)
    assert (mode["cf_lock_in"], mode["il_lock_in"]) == (cf, il)
    vr = max(low, min(high, 6 if cf else 2.25))
    if cf or il:
        assert mode["governing_Vr"] == pytest.approx(vr)
    else:
        assert mode["governing_Vr"] is None
    # Unrounded A/D in the damage path (#3283 V03); the JSON keeps 12 digits.
    expected = peak * (8 - vr) * (vr - 4) / 4 if cf and 4 < vr < 8 else 0
    assert mode["A_over_D"] == pytest.approx(expected, rel=1e-11, abs=1e-12)


def test_escalation_and_sensitivity(results):
    for case in results:
        for profile in case["profiles"]:
            base = profile["runs"][0]
            for run in profile["runs"]:
                locked = [m for m in run["modes"] if m["cf_lock_in"] or m["il_lock_in"]]
                assert run["excited_count"] == len(locked) >= 3
                assert run["highest_excited_mode"] == max(m["mode"] for m in locked)
                assert run["highest_excited_Hz"] == max(m["f_n_Hz"] for m in locked)
                for key in ("excited_count", "highest_excited_Hz"):
                    delta = (run[key] - base[key]) * 100 / base[key]
                    assert run[key + "_change_percent"] == pytest.approx(delta, abs=1e-7)
                reasons = ["T1: lock-in requires unit_modal_stress_MPa"]
                if any(m["A_over_D"] > 0.8 for m in locked):
                    reasons.append("T2: cross-flow A/D exceeds 0.8 screening confidence limit")
                reasons.append("T3: three or more unique modes locked in (CF and IL combined)")
                if any(m["cf_lock_in"] and m["A_over_D"] == 0 for m in locked):
                    reasons.append(
                        "T7: cross-flow lock-in with zero modelled A/D (reduced velocity outside "
                        "4 to 8, which the response curve covers, or suppressed response); "
                        "response is indeterminate")
                assert run["escalation"] == "; ".join(reasons)
                assert run["screening_status"] == "escalate"
                assert run["screening_damage_rate_per_year"] is None
                assert run["il_lock_in_unassessed"] is True

    # Both directions lock at mode 4. The unique count excludes the unlocked first mode.
    slab = results[1]["profiles"][2]["runs"]
    assert slab[0]["modes"][3]["cf_lock_in"] and slab[0]["modes"][3]["il_lock_in"]
    assert [r["excited_count"] for r in slab] == [35, 38, 32]
    assert [r["highest_excited_Hz"] for r in slab] == pytest.approx([1.31381123, 1.29196244, 1.30507530])


def test_report_criteria_and_schematics(results):
    report = (OUTPUT / "viv-worked-configurations.md").read_text(encoding="utf-8")
    source = (builder.ROOT / builder.BANDS).read_text(encoding="utf-8").splitlines()
    assert source[18:21] == [
        "CF_LOCK_IN_VR_LOW_MASS_RATIO: Band = (3.0, 16.0)  # risers, pipelines, submerged members",
        "CF_LOCK_IN_VR_HIGH_MASS_RATIO: Band = (4.0, 8.0)  # wind exposed structures",
        "IL_LOCK_IN_VR: Band = (1.0, 4.5)"]
    workflow = (builder.ROOT / builder.WORKFLOW).read_text(encoding="utf-8").splitlines()
    assert workflow[28].startswith("CF_LOCK_IN_VR = CF_LOCK_IN_VR_LOW_MASS_RATIO")
    assert f"{builder.BANDS}:19-21" in report
    assert "[3, 16]" in report and "[1, 4.5]" in report and "Ks <= 1.8" in report and "endpoints included" in report
    assert "Fatigue damage from VIV is not established" in report and "cited S-N curve" in report
    assert report.index("## Reproduce") < report.index("## Run-it-yourself prompt")
    for case in results:
        path = f"figures/{case['case_id']}.svg"
        assert path in report
        svg = (OUTPUT / path).read_text(encoding="utf-8")
        assert svg in report
        assert "currentColor" in svg and "<rect" not in svg
        root = ET.fromstring(svg)
        assert len(root.findall(".//{*}polygon")) == 3
        lines = root.findall(".//{*}polyline")
        assert [line.attrib["points"] for line in lines] == [
            "66,0 66,240", "90,0 15,240", "108,0 108,60 36,60 36,240"]


def test_incomplete_modal_coverage_cannot_supply_highest_frequency():
    document = yaml.safe_load((INPUTS / "viv-ttr-1500m-slab.yml").read_text(encoding="utf-8"))
    document["viv_screening"]["n_modes"] = 35
    with pytest.raises(ValueError, match="modal coverage"):
        builder.screen(document, 0)


def test_check_is_read_only_and_detects_drift(tmp_path):
    subprocess.run([sys.executable, builder.__file__, "--check"], cwd=builder.ROOT, check=True)
    outputs = builder.build_outputs()
    assert len(outputs) == 14
    assert builder.write_or_check(outputs, root=tmp_path) == 0
    for suffix in (".yml", ".json", ".md", ".svg"):
        path = tmp_path / next(file for file in outputs if file.suffix == suffix)
        original = path.read_bytes()
        path.write_bytes(original + b" ")
        assert builder.write_or_check(outputs, root=tmp_path, check=True) == 1
        assert path.read_bytes() == original + b" "
        path.write_bytes(original)


@pytest.mark.parametrize("statement", [
    "Mass incl. contents and added mass (kg/m)",
    "The mass ratio m* includes added mass",
    "the conventional VIV mass ratio excludes added mass",
    "the linear profile reaches 0.05 m/s at 300 m along the span",
    "the slab steps at 75 m",
    "The full current speed is assumed normal to the straight pinned SCR segment",
    "the hang-off inclination does not reduce normal velocity",
    "Escalation alone does not distinguish the cases",
    "For the drilling riser and the TTR, constant top-tension modes give an upper bound on frequency for the lower span",
    'Mode counts and the "last mode Vr below 1" coverage check hold for the constant-tension model only, because lower frequencies raise Vr',
    "The published locked-mode counts are low for the two vertical cases when tension decreases along the span; modal coverage must be reassessed",
    "The drilling-riser label is an interpretation of a catalogue pipe-section row",
])
def test_review_scope_statements(statement):
    data = json.loads((OUTPUT / "viv-results.json").read_text(encoding="utf-8"))
    report = builder.render_report(data, {c["case_id"]: "" for c in data["cases"]})
    assert statement in report


def test_scr_tension_provenance():
    case = next(c for c in builder.cases() if c["case_id"] == "viv-scr-1500m")
    expected = "computed, worked SCR case scr-1500m-10in, zero offset"
    assert case["tension_source"] == expected
    for profile in PROFILES:
        assert expected in builder.input_yaml(case, profile)


@pytest.mark.parametrize("case_id,label", [
    ("viv-drilling-1524m", "Drilling riser"),
    ("viv-ttr-1500m", "Top-tensioned riser (TTR)"),
])
def test_bottom_tension_estimates(case_id, label):
    """Reconstruct the conditional static balance without the report calculation."""
    data = json.loads((OUTPUT / "viv-results.json").read_text(encoding="utf-8"))
    figures = {c["case_id"]: (OUTPUT / "figures" / f"{c['case_id']}.svg").read_text(encoding="utf-8")
               for c in data["cases"]}
    report = builder.render_report(data, figures)
    assert report == (OUTPUT / "viv-worked-configurations.md").read_text(encoding="utf-8")
    _, length, od, _, inertial_mass, top = CASES[case_id]
    displaced_mass = 1025 * math.pi * od**2 / 4
    # C_A = 1: remove added inertia, then subtract external buoyancy.
    submerged_mass = inertial_mass - displaced_mass - displaced_mass
    tension_loss = submerged_mass * 9.81 * length
    assert f"| {label} | {tension_loss / 1e6:.1f} | {(top - tension_loss) / 1e6:.1f} |" in report
    assert "added-mass coefficient C_A = 1.0 (assumed; the potential-flow value for a circular cylinder in unbounded fluid)" in report
    assert "seawater density 1025 kg/m³ and gravity 9.81 m/s²" in report
    assert "T_bottom = T_top − [m_total − (C_A + 1)ρπD²/4]gL" in report
    assert "These conditional estimates are not additional workflow inputs or a variable-tension solution" in report


@pytest.mark.parametrize("order", [(2, 0, 1), (1, 2, 0), (2, 3, 1, 0)])
def test_vertical_tension_table_uses_case_identity(order):
    """Reordering or adding an inclined case must retain only the vertical estimates."""
    data = json.loads((OUTPUT / "viv-results.json").read_text(encoding="utf-8"))
    cases = data["cases"]
    cases.append(dict(cases[2], case_id="viv-inclined-example", label="Additional inclined segment"))
    data["cases"] = [cases[index] for index in order]
    report = builder.render_report(data, {c["case_id"]: "" for c in data["cases"]})
    estimates = report.split("| Case | Tension loss (MN) | Estimated bottom tension (MN) |", 1)[1]
    estimates = estimates.split("Table 1a.", 1)[0]
    assert "| Drilling riser | 4.4 | 1.6 |" in estimates
    assert "| Top-tensioned riser (TTR) | 1.9 | 1.1 |" in estimates
    assert "Steel catenary riser" not in estimates
    assert "Additional inclined segment" not in estimates


@pytest.mark.parametrize("case_id", ["viv-drilling-1524m", "viv-ttr-1500m"])
def test_vertical_tension_table_requires_both_cases(case_id):
    """An absent vertical case must fail instead of silently omitting its estimate."""
    data = json.loads((OUTPUT / "viv-results.json").read_text(encoding="utf-8"))
    data["cases"] = [case for case in data["cases"] if case["case_id"] != case_id]
    with pytest.raises(KeyError, match=case_id):
        builder.render_report(data, {case["case_id"]: "" for case in data["cases"]})
