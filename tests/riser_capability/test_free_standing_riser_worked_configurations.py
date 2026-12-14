"""Value and artifact checks for the hybrid tower and SLOR examples."""

import json
import math
import subprocess
import sys
from xml.etree import ElementTree

import pytest
import yaml

from scripts.riser_capability import build_free_standing_riser_worked_configurations as builder

OUTPUT = builder.ROOT / builder.OUTPUT
CASES = {
    "hybrid-slor-1500m": (1, 1500, 0.92191891, 0.59172570),
    "hybrid-slor-2500m": (1, 2500, 0.63785796, 0.36264465),
    "hybrid-bundle-2000m": (3, 2000, 0.47156672771, 0.23460122688),
}


def inputs(name):
    path = builder.ROOT / builder.INPUTS / f"{name}.yml"
    return yaml.safe_load(path.read_text(encoding="utf-8"))


@pytest.fixture(scope="module")
def cases():
    data = json.loads((OUTPUT / "free-standing-riser-results.json").read_text(encoding="utf-8"))
    assert [case["case_id"] for case in data["cases"]] == list(CASES)
    return data["cases"]


def test_nominal_physics_and_criteria(cases):
    for case in cases:
        name = case["case_id"]
        count, depth, intact, damaged = CASES[name]
        document = inputs(name)
        assert case["tower"] == document["tower"]
        t = {key: item["value"] for key, item in document["tower"].items()}
        assert case["variant"] == ("slor" if count == 1 else "bundle")
        assert t["water_depth_m"] == depth and t["riser_count"] == count
        assert len(case["criteria"]) == 5
        assert all(rule["basis"] and rule["unit"] for rule in case["criteria"].values())
        assert case["comparison"]["limit"] == 1e-9
        length = t["tower_length_m"]
        weight = count * length * t["line_weight_n_m"]
        for state, flooded, factor in (("intact", 0, intact), ("damaged", 1, damaged)):
            data = case["states"][state]
            assert data["flooded_compartments"] == flooded
            metrics = data["metrics"]
            assert len(metrics) == 13
            for row in metrics.values():
                assert row["status"] == "pass"
                assert row["value"] == pytest.approx(row["comparator"], rel=1e-9)
            m = {key: result["value"] for key, result in metrics.items()}
            volume = math.pi / 4 * t["can_diameter_m"]**2 * t["can_height_m"]
            lift = (1025 * volume * (1 - flooded / 8) - t["can_mass_kg"]) * 9.80665
            top = lift - m["jumper_downward_n"]
            assert m["net_uplift_n"] == pytest.approx(lift)
            assert m["top_tension_n"] == pytest.approx(top)
            assert m["mid_tension_n"] == pytest.approx(top - weight / 2)
            assert m["base_tension_n"] == pytest.approx(top - weight)
            assert m["base_tension_factor"] == pytest.approx(factor, abs=1e-6)
            assert m["can_top_depth_m"] == depth - length - t["can_height_m"]

            # Reconstruct end coordinates by integrating the tangent in arc length.
            h, p, w = m["jumper_horizontal_n"], m["jumper_downward_n"], t["jumper_weight_n_m"]
            end = w * t["jumper_length_m"] - p
            span = h / w * (math.asinh(end / h) + math.asinh(p / h))
            rise = (math.hypot(h, end) - math.hypot(h, p)) / w
            assert span == pytest.approx(t["jumper_span_m"], rel=1e-9)
            assert rise == pytest.approx(depth - length - t["hang_off_depth_m"], rel=1e-9)
            assert p > 0 and m["minimum_radius_m"] == pytest.approx(h / w)
            drag = 0.5 * 1025 * 1.1 * t["drag_diameter_m"] * length * t["current_speed_m_s"]**2
            assert m["drag_n"] == pytest.approx(drag)
            for key, load in (("zero_current_deg", h), ("inclination_deg", h + drag / 2)):
                assert math.tan(math.radians(m[key])) == pytest.approx(load / (top - weight / 2))


def test_both_diameter_steps_and_retained_violation(cases):
    violations = []
    for case in cases:
        diameter = case["tower"]["can_diameter_m"]["value"]
        for label, state in case["states"].items():
            steps = state["sensitivity"]
            assert [s["diameter_m"] for s in steps] == pytest.approx([diameter - 0.2, diameter, diameter + 0.2])
            base = state["metrics"]["base_tension_factor"]["value"]
            for row in steps:
                factor, delta = row["base_tension_factor"], row["change_percent"]
                assert factor["value"] == pytest.approx(factor["comparator"])
                assert delta["value"] == pytest.approx(100 * (factor["value"] / base - 1), abs=1e-7)
                assert delta["value"] == pytest.approx(delta["comparator"])
                assert delta["status"] == "pass"
                if factor["status"] != "pass":
                    assert factor["status"] == "violation"
                    violations.append((case["case_id"], label, row["diameter_m"]))
                    assert factor["value"] == pytest.approx(0.14615, abs=1e-6)
                    assert delta["value"] == pytest.approx(-37.7027, abs=1e-4)
    assert violations == [("hybrid-bundle-2000m", "damaged", 7.2)]


@pytest.mark.parametrize("group,key,field,bad", [
    ("tower", "jumper_length_m", "unit", "ft"),
    ("tower", "line_weight_n_m", "value", math.nan),
    ("limits", "minimum_submergence_m", "source", " "),
    ("limits", "maximum_inclination_deg", "status", "unknown"),
    ("study", "diameter_step_m", "value", 0),
    ("study", "damaged_flooded", "value", 2),
])
def test_invalid_inputs_fail_before_publication(group, key, field, bad):
    document = inputs("hybrid-slor-1500m")
    document[group][key][field] = bad
    with pytest.raises(ValueError):
        builder.build_case(document)


def test_missing_evidence_and_changed_limit():
    document = inputs("hybrid-slor-1500m")
    document["limits"]["minimum_bend_radius_m"]["value"] = 110
    document["tower"]["can_mass_kg"]["value"] = 500_000
    case = builder.build_case(document)
    for state in case["states"].values():
        metrics = state["metrics"]
        assert metrics["minimum_radius_m"]["status"] == "violation"
        assert metrics["base_tension_n"]["status"] == "violation"
        assert metrics["inclination_deg"]["status"] == "not established"
        assert "restoring moment" in metrics["inclination_deg"]["missing_evidence"]
    mismatch = builder.compare("net_uplift_n", 100, 101, 1e-9)
    assert mismatch["status"] == "not established"
    assert "net_uplift_n" in mismatch["missing_evidence"]


@pytest.mark.parametrize("default_encoding", ["utf-8", "ascii"])
def test_report_and_inline_elevations(cases, monkeypatch, default_encoding):
    read_text = type(OUTPUT).read_text

    def read_with_default(path, encoding=None, errors=None):
        return read_text(path, encoding=encoding or default_encoding, errors=errors)

    monkeypatch.setattr(type(OUTPUT), "read_text", read_with_default)
    text = (OUTPUT / "free-standing-riser-worked-configurations.md").read_text(encoding="utf-8")
    assert "7.2 m can gives a base tension factor of 0.14615" in text
    for topic in ("Dynamic response", "VIV of the tower", "Can-tether fatigue", "Installation"):
        assert f"{topic} is not established" in text
    assert text.index("## Reproduce appendix") < text.index("## Run-it-yourself prompt")
    for case in cases:
        svg = (OUTPUT / "figures" / f"{case['case_id']}.svg").read_text(encoding="utf-8")
        assert svg in text and "currentColor" in svg and "background" not in svg
        assert ElementTree.fromstring(svg).tag.endswith("svg")
        for label in ("Buoyancy can", "tower", "Pinned base", "Flexible jumper", "Host", "Gooseneck"):
            assert label in svg


def test_summary_base_tension_has_fixed_decimals(cases):
    text = (OUTPUT / "free-standing-riser-worked-configurations.md").read_text(encoding="utf-8")
    summary = text.split("Table A.", 1)[0]
    rows = [line.split("|") for line in summary.splitlines() if line.startswith("| hybrid-")]
    assert len(rows) == 6
    expected = {(case["case_id"], state): data["metrics"]["base_tension_n"]["value"] / 1000
                for case in cases for state, data in case["states"].items()}
    for row in rows:
        assert row[3].strip() == f"{expected[row[1].strip(), row[2].strip()]:.3f}"


def test_report_states_static_simplifications():
    text = (OUTPUT / "free-standing-riser-worked-configurations.md").read_text(encoding="utf-8")
    balance = text.split("## Static balance", 1)[1].split("## Independent comparisons", 1)[0]
    assert ("The tower is a rigid straight column; its bending and the projection "
            "of drag onto the tilted axis are neglected.") in balance
    limits = text.split("## What is not established", 1)[1].split("## Reproduce appendix", 1)[0]
    for phrase in ("upright jumper geometry", "one-way inclination", "rigid tower", "can and jumper drag"):
        assert phrase in limits
    assert text.index("## Summary") < text.index("## Revision history") < text.index("## Criteria and inputs")


def test_inventory_states_inclination_basis():
    source = builder.ROOT / "data/riser_capability/riser_types.yml"
    inventory = yaml.safe_load(source.read_text(encoding="utf-8"))
    hybrid = next(row for row in inventory["riser_types"] if row["id"] == "hybrid_tower_slor")
    assert ("Inclination is a one-way rigid-body estimate at the upright jumper geometry."
            in " ".join(hybrid["not_established"].split()))


def test_revision_history_retains_initial_issue():
    report = builder.OUTPUT / "free-standing-riser-worked-configurations.md"
    generated = builder.build_outputs()[report]
    saved = (builder.ROOT / report).read_text(encoding="utf-8")
    for text in (generated, saved):
        history = text.split("## Revision history", 1)[1].split("## Criteria and inputs", 1)[0]
        rows = [line.split("|") for line in history.splitlines()
                if line.startswith(("| 0 |", "| 1 |"))]
        assert [row[1].strip() for row in rows] == ["0", "1"]
        assert rows[0][2].strip() == "2026-12-14"
        assert "initial" in rows[0][3].lower()
        assert rows[1][3].strip() == (
            "Stated the static simplifications and fixed base-tension decimals "
            "to make the limits and precision explicit."
        )


def test_check_is_read_only_and_detects_each_drift(tmp_path):
    subprocess.run([sys.executable, builder.__file__, "--check"], cwd=builder.ROOT, check=True)
    outputs = builder.build_outputs()
    assert len(outputs) == 5
    assert builder.write_or_check(outputs, tmp_path) == 0
    for relative, original in outputs.items():
        target = tmp_path / relative
        target.write_bytes(b"changed")
        assert builder.write_or_check(outputs, tmp_path, check=True) == 1
        assert target.read_bytes() == b"changed"
        target.unlink()
        assert builder.write_or_check(outputs, tmp_path, check=True) == 1
        assert not target.exists()
        target.write_bytes(original.encode())
