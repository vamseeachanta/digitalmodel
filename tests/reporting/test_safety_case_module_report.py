# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#7987)."""

import hashlib
import importlib.util
import json
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_safety_case_module_report.py"
REPORT = ROOT / "docs/reports/modules/safety_case"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")


def builder():
    spec = importlib.util.spec_from_file_location("safety_case_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected):
    assert actual == pytest.approx(expected, rel=1e-12, abs=1e-15)


def expected_region(risk):
    # Default lines 1e-3 and 1e-6 per year; a value on a line takes the outer region.
    if risk >= 1e-3:
        return "intolerable"
    if risk <= 1e-6:
        return "broadly_acceptable"
    return "tolerable_alarp"


def assert_oracle(data):
    i = data["inputs"]
    assert (i["event_frequency_per_year"], i["fatality_probability_given_event"]) == (1e-3, 0.2)
    close(data["irpa_per_year"], 2.0e-4)  # 1.0e-3 x 0.2
    assert data["worked_region"]["region"] == "tolerable_alarp"
    assert data["worked_region"]["requires_alarp_demonstration"] is True
    for risk, row in zip(i["sweep_irpa_per_year"], data["irpa_sweep"], strict=True):
        assert row["risk"] == risk
        assert row["region"] == expected_region(risk)
        assert row["requires_alarp_demonstration"] is (row["region"] == "tolerable_alarp")
    g = data["worked_gdf"]
    close(g["ratio"], 2.0)  # 2.0e6 / 1.0e6
    assert g["measure_required"] is True  # 2.0e6 < 3 x 1.0e6
    for cost, row in zip(i["sweep_cost"], data["cost_sweep"], strict=True):
        close(row["ratio"], cost / 1.0e6)
        assert row["measure_required"] is (cost < 3.0e6)
        assert row["grossly_disproportionate"] is (cost >= 3.0e6)
    close(data["mooring_tension_kn"]["top"], 300.0)
    close(data["mooring_tension_kn"]["horizontal"], 200.0)  # 300 - 1000 N/m x 100 m / 1000
    by_id = {h["hazard_id"]: h for h in data["register"]}
    close(by_id["line-break"]["expected_fatalities_per_year"], 0.01)  # 0.02 x 0.5
    close(by_id["passing-collision"]["frequency_per_year"], 0.2)  # 1000 x 0.0002
    close(by_id["passing-collision"]["expected_fatalities_per_year"], 0.1)  # 0.2 x 0.5
    assert by_id["incomplete-collision"]["expected_fatalities_per_year"] is None
    assert by_id["incomplete-collision"]["status"] == "NOT_EVALUATED"
    assert data["collision_missing_inputs"] == [
        "collision_probability_per_transit", "fatalities_per_collision"]
    assert data["csv_round_trip_equal"] is True


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["register"][1]["expected_fatalities_per_year"] *= 1.001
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


def test_report_has_ten_sections_and_index_pointer():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    for k in range(1, 11):
        assert f'id="s{k}"' in text
    assert "Revision history" in text and "changes-panel" in text
    assert "reports/modules/safety_case/index.html" in (ROOT / "docs/README.md").read_text(encoding="utf-8")
