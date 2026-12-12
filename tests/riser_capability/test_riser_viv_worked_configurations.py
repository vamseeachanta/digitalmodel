"""Worked VIV screening of the generic 1524 m drilling case (issue 3952)."""

import importlib.util
import json
import math
from pathlib import Path
import re
import xml.etree.ElementTree as ET

import pytest
import yaml

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/riser_capability/build_riser_viv_worked_configurations.py"
INPUT = ROOT / "examples/workflows/riser-worked-configurations/viv-drilling-1524m.yml"
OUTPUT = ROOT / "docs/domains/risers/worked-configurations"
WORKFLOW = ROOT / "src/digitalmodel/viv_screening/workflow.py"


def closed_form(n, s, tension):
    """Pinned-pinned tensioned beam: f_n = n/(2L) sqrt(T/m + (n pi/L)^2 EI/m)."""
    ei = s["youngs_modulus_Pa"] * math.pi * (s["outer_diameter_m"]**4 - s["inner_diameter_m"]**4) / 64
    return n / (2 * s["length_m"]) * math.sqrt(
        (tension + (n * math.pi / s["length_m"])**2 * ei) / s["mass_per_length_kg_m"])


def lock_in(low, high, band):
    return max(low, band[0]) <= min(high, band[1])


@pytest.fixture(scope="module")
def builder():
    assert SCRIPT.is_file(), "VIV worked-configuration builder is missing"
    spec = importlib.util.spec_from_file_location("viv_worked_builder", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


@pytest.fixture(scope="module")
def outputs(builder):
    return builder.build_outputs()


@pytest.fixture(scope="module")
def data():
    return json.loads((OUTPUT / "viv-drilling-results.json").read_text(encoding="utf-8"))


@pytest.fixture(scope="module")
def cfg():
    return yaml.safe_load(INPUT.read_text(encoding="utf-8"))


def test_committed_outputs_match_builder_and_check_detects_drift(builder, outputs, tmp_path):
    assert len(outputs) == 3
    assert builder.write_or_check(outputs, check=True) == 0
    drifted = {path: text + " " for path, text in outputs.items()}
    builder.write_or_check(outputs, root=tmp_path)
    assert builder.write_or_check(drifted, root=tmp_path, check=True) == 1


def test_frequencies_and_lock_in_match_independent_closed_form(cfg, data):
    s = cfg["viv_screening"]["structure"]
    assert len(data["variants"]) == 9
    for v in data["variants"]:
        tension = s["effective_tension_N"] * v["tension_factor"]
        u_min, u_max = (min(p["speed_m_s"] for p in cfg["worked_configuration"]["current_profiles"][v["profile"]]),
                        max(p["speed_m_s"] for p in cfg["worked_configuration"]["current_profiles"][v["profile"]]))
        assert v["current_envelope_m_s"] == [u_min, u_max]
        cf, il = [], []
        for n, f_n in enumerate(v["modes"]["f_n_Hz"], start=1):
            expected = closed_form(n, s, tension)
            assert f_n == pytest.approx(expected, rel=1e-5)  # JSON keeps 6 significant figures
            low, high = u_min / (expected * s["outer_diameter_m"]), u_max / (expected * s["outer_diameter_m"])
            cf += [n] if lock_in(low, high, (4.0, 8.0)) else []
            il += [n] if lock_in(low, high, (1.0, 3.5)) else []
        assert (v["cf_lock_in_modes"], v["il_lock_in_modes"]) == (cf, il)
        assert v["modes"]["Vr_hi"][-1] < 1.0  # modal coverage closes, so T4 is absent
        assert v["beam_comparator"]["status"] == "pass"
        assert v["beam_comparator"]["max_relative_difference"] < 1e-6


def test_base_drilling_results_and_escalation(data):
    by_key = {(v["profile"], v["tension_factor"]): v for v in data["variants"]}
    uniform = by_key["uniform", 1.0]
    assert uniform["cf_lock_in_modes"] == [5, 6, 7, 8]
    assert uniform["il_lock_in_modes"] == list(range(10, 33))
    assert (uniform["excited_mode_count"], uniform["highest_excited_mode"]) == (27, 32)
    assert uniform["highest_excited_frequency_Hz"] == pytest.approx(0.900754, rel=1e-6)
    sheared = by_key["linearly_sheared", 1.0]
    assert sheared["cf_lock_in_modes"] == list(range(1, 9))
    assert sheared["il_lock_in_modes"] == list(range(2, 33))
    for factor in (0.8, 1.0, 1.2):  # identical envelopes give identical screening
        a, b = by_key["linearly_sheared", factor], by_key["slab", factor]
        assert {k: a[k] for k in a if k != "profile"} == {k: b[k] for k in b if k != "profile"}
    for v in data["variants"]:
        assert v["screening_status"] == "escalate"
        assert [r[:2] for r in v["escalation_reasons"]] == ["T1", "T2", "T3"]
        assert v["screening_damage_rate_per_year"] is None


def test_tension_sensitivity_percentages(data):
    by_key = {(v["profile"], v["tension_factor"]): v for v in data["variants"]}
    expected = {("uniform", 0.8): (30, 35), ("uniform", 1.2): (26, 30),
                ("linearly_sheared", 0.8): (35, 35), ("linearly_sheared", 1.2): (30, 30)}
    for (profile, factor), (count, mode) in expected.items():
        v, base = by_key[profile, factor], by_key[profile, 1.0]
        assert (v["excited_mode_count"], v["highest_excited_mode"]) == (count, mode)
        assert v["change_percent"]["excited_mode_count"] == pytest.approx(
            100 * (count / base["excited_mode_count"] - 1), rel=1e-5)
        assert v["change_percent"]["highest_excited_frequency_Hz"] == pytest.approx(
            100 * (v["highest_excited_frequency_Hz"] / base["highest_excited_frequency_Hz"] - 1), abs=1e-3)
    assert by_key["uniform", 0.8]["change_percent"]["excited_mode_count"] == pytest.approx(11.1111, rel=1e-5)


def test_report_states_criterion_source_and_fatigue_status():
    report = (OUTPUT / "viv-drilling-screening.md").read_text(encoding="utf-8")
    source = WORKFLOW.read_text(encoding="utf-8").splitlines()
    assert source[22] == "CF_LOCK_IN_VR = (4.0, 8.0)" and source[23] == "IL_LOCK_IN_VR = (1.0, 3.5)"
    assert source[68].startswith("def _intersection") and "_intersection" in source[88] + source[89]
    assert source[118].startswith("def _escalation_reasons") and "return reasons" in source[143]
    assert source[42].strip().startswith("rate = None if reasons")
    assert "inclusive band\n[4.0, 8.0]" in report and "inclusive band [1.0, 3.5]" in report
    assert "`src/digitalmodel/viv_screening/workflow.py:23-24`" in report
    assert "Fatigue damage from VIV is not established." in report
    assert "## Reproduce" in report and "## Run-it-yourself prompt" in report
    assert not re.search(r"\b(acceptable|conservative|safe|cleared|approved|we)\b", report, re.I)
    blocks = report.split("\n\n")
    for i, block in enumerate(blocks):  # captions sit below tables
        if block.startswith("| "):
            assert re.match(r"Table \d+\. ", blocks[i + 1])


def test_report_weight_and_il_band_edge_statements():
    report = " ".join((OUTPUT / "viv-drilling-screening.md").read_text(encoding="utf-8").split())
    # 180 kg/m includes added mass, which has no weight; length x m x g is not the riser weight.
    assert "9.80665" not in report
    assert "submerged weight is not established" in report
    # Vr = 1.0 is the lower edge of the inclusive IL band [1.0, 3.5].
    assert "top of the IL band" not in report
    assert "lower edge of the IL band, `Vr = 1.0`" in report


def test_changed_current_keeps_t4_reason_whole_and_report_states_coverage(builder, cfg):
    changed = json.loads(json.dumps(cfg))
    for profile in [changed["viv_screening"]["environment"]["current"]["profile"],
                    *changed["worked_configuration"]["current_profiles"].values()]:
        for point in profile:
            point["speed_m_s"] = 0.32 if point["speed_m_s"] == 0.25 else point["speed_m_s"]
    data = builder.rounded(builder.build_results(changed))
    t4 = ("T4: modal coverage incomplete; last checked Vr_hi has not "
          "fallen below both CF and IL lock-in bands")
    assert any(t4 in v["escalation_reasons"] for v in data["variants"])
    for v in data["variants"]:
        assert all(re.match(r"T\d+: ", r) for r in v["escalation_reasons"])
    report = builder.render_report(data, changed)  # Vr_hi >= 1 at the last mode raised IndexError
    assert "absent in every variant" not in report
    assert "Modal coverage check T4 is\npresent for" in report
    assert "higher modes have Vr_hi below 1" not in report


def test_svg_uses_current_color_without_background(cfg):
    svg = (OUTPUT / "figures/viv-drilling-1524m.svg").read_text(encoding="utf-8")
    root = ET.fromstring(svg)
    assert root.get("stroke") == "currentColor" and root.get("fill") == "none"
    elements = list(root.iter())
    assert not any(e.get("fill") not in (None, "none", "currentColor") for e in elements)
    polylines = [e for e in elements if e.tag.endswith("polyline")]
    assert len(polylines) == len(cfg["worked_configuration"]["current_profiles"]) + 2
