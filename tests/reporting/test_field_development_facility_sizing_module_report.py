# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the pump power report (#7104)."""

import hashlib
import importlib.util
import json
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_field_development_facility_sizing_module_report.py"
REPORT = ROOT / "docs/reports/modules/field_development_facility_sizing"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")


def builder():
    spec = importlib.util.spec_from_file_location("field_development_facility_sizing_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def assert_oracle(data):
    # Synthetic duty written out independently of the builder: 12 MPa x 0.25 m3/s.
    base = data["base"]
    assert base["hydraulic_power_kw"] == pytest.approx(12e6 * 0.25 / 1000.0, rel=1e-15)  # 3000 kW
    assert base["shaft_power_kw"] == pytest.approx(3000.0 / 0.75, rel=1e-15)  # 4000 kW
    for row in data["efficiency_sweep"]:
        assert row["shaft_power_kw"] == pytest.approx(3000.0 / row["efficiency"], rel=1e-15)
    assert [row["efficiency"] for row in data["efficiency_sweep"]] == [1.0, 0.85, 0.75, 0.5]
    assert data["zero_flow"] == {"hydraulic_power_kw": 0.0, "shaft_power_kw": 0.0,
                                 "hydraulic_sign": 1.0}
    r = data["refusals"]
    assert r["overflow_hydraulic"].startswith("ValueError") and "power" in r["overflow_hydraulic"]
    assert r["overflow_shaft"].startswith("ValueError") and "power" in r["overflow_shaft"]
    assert r["zero_pressure"].startswith("ValueError") and "pressure_rise_pa" in r["zero_pressure"]
    assert r["efficiency_above_one"].startswith("ValueError") and "efficiency" in r["efficiency_above_one"]
    assert r["boolean_flow"].startswith("TypeError") and "flow_m3_s" in r["boolean_flow"]


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["base"]["shaft_power_kw"] = 3000.0 * 0.75  # efficiency applied the wrong way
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
