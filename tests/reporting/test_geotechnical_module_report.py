# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#7103)."""

import hashlib
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_geotechnical_module_report.py"
REPORT = ROOT / "docs/reports/modules/geotechnical"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")


def builder():
    spec = importlib.util.spec_from_file_location("geotechnical_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected):
    assert actual == pytest.approx(expected, rel=1e-12, abs=1e-12)


def alpha(psi):
    return min(0.5 * psi ** (-0.5 if psi <= 1.0 else -0.25), 1.0)


def shaft(thickness, su, sigma_v, diameter=1.0):
    return math.pi * diameter * thickness * alpha(su / sigma_v) * su


def assert_oracle(data):
    w = data["worked"]
    s = w["single"]
    close(s["alpha"], 0.5 / math.sqrt(0.5))
    close(s["skin_friction_kn"], shaft(20.0, 50.0, 100.0))
    close(s["end_bearing_kn"], 9.0 * 50.0 * math.pi / 4.0)
    close(s["total_capacity_kn"], shaft(20.0, 50.0, 100.0) + 9.0 * 50.0 * math.pi / 4.0)
    assert round(s["total_capacity_kn"], 3) == 2574.871
    layers = [(10.0, 30.0, 60.0), (15.0, 60.0, 150.0), (5.0, 100.0, 80.0)]
    m = w["multilayer"]
    close(m["skin_friction_kn"], sum(shaft(*x) for x in layers))
    close(m["end_bearing_kn"], 9.0 * 100.0 * math.pi / 4.0)
    close(m["total_capacity_kn"], sum(shaft(*x) for x in layers) + 9.0 * 100.0 * math.pi / 4.0)
    close(m["alpha"], 0.5 * 1.25 ** -0.25)
    for p, x in zip(w["per_layer"], layers):
        close(p["shaft_kn"], shaft(*x))
    r = 1.0 - 2.0 * 0.025
    unplugged = s["end_bearing_kn"] * (1.0 - r * r) + s["skin_friction_kn"] * r
    assert unplugged > s["end_bearing_kn"]
    assert w["walled"]["tip_condition"] == "plugged"
    close(w["walled"]["total_capacity_kn"], s["total_capacity_kn"])
    assert w["f1_negative_diameter"].startswith("ValueError: D must be finite")
    assert w["f2_negative_layer"].startswith("ValueError: layer 2 thickness")
    for p in data["psi_sweep"]:
        su = p["psi"] * 100.0
        close(p["alpha"], alpha(p["psi"]))
        close(p["shaft_kn"], shaft(20.0, su, 100.0))
        close(p["total_kn"], shaft(20.0, su, 100.0) + 9.0 * su * math.pi / 4.0)
    close(data["psi_sweep"][0]["alpha"], 1.0)


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["worked"]["single"]["total_capacity_kn"] = 2221.4414690791828  # shaft only, no tip
    with pytest.raises(AssertionError):
        assert_oracle(data)


def test_rebuild_is_byte_identical(tmp_path):
    builder().build(tmp_path)
    for name in ARTIFACTS:
        assert (tmp_path / name).read_bytes() == (REPORT / name).read_bytes(), name


def test_manifest_binds_artifacts_and_sources():
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    for name, digest in manifest["artifacts"].items():
        assert hashlib.sha256((REPORT / name).read_bytes()).hexdigest() == digest, name
    for path, digest in manifest["sources"].items():
        assert hashlib.sha256((ROOT / path).read_bytes()).hexdigest() == digest, path


def test_report_has_ten_sections_and_revision_table():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    for k in range(1, 11):
        assert f'id="s{k}"' in text
    assert "Revision history" in text and "changes-panel" in text
