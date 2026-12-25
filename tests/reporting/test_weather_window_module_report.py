# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#7123)."""

import hashlib
import importlib.util
import json
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_weather_window_module_report.py"
REPORT = ROOT / "docs/reports/modules/weather_window"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")


def builder():
    spec = importlib.util.spec_from_file_location("weather_window_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected):
    assert actual == pytest.approx(expected, rel=1e-12, abs=1e-12)


def assert_oracle(data):
    i = data["inputs"]
    assert i["hs_m"] == [1.0, 1.2, 2.0, 1.4, 1.5, 1.3, 1.1, 2.5, 0.9, -99.0, 1.0, 1.0]
    assert (i["hs_limit_m"], i["required_duration_hours"], i["time_step_hours"]) == (1.5, 9.0, 3.0)
    s = data["screen"]
    # Hand: windows of 2, 4, 1 and 2 samples at 3 h, starting at samples 0, 3, 8 and 10.
    assert s["windows"] == [{"start_hours": 0.0, "duration_hours": 6.0},
                            {"start_hours": 9.0, "duration_hours": 12.0},
                            {"start_hours": 24.0, "duration_hours": 3.0},
                            {"start_hours": 30.0, "duration_hours": 6.0}]
    close(s["record_hours"], 36.0)
    close(s["calm_hours_pct"], 100.0 * 27.0 / 36.0)
    close(s["workability_pct"], 100.0 * 12.0 / 36.0)
    assert (s["num_windows"], s["num_viable_windows"], s["screening_status"]) == (4, 1, "pass")
    assert data["screen_with_target_status"] == "fail"
    assert data["forecast_first_viable_window_start"] == "2026-01-01T09:00:00"
    ctv, sov = data["om_tradeoff"]
    assert (ctv["vessel"], sov["vessel"]) == ("CTV", "SOV")
    close(ctv["workability_pct"], 50.0)
    close(ctv["calendar_hours"], 24.0)
    close(ctv["standby_hours"], 12.0)
    close(ctv["vessel_cost"], 3000.0)
    close(ctv["downtime_cost"], 2400.0)
    close(ctv["total_cost"], 5400.0)
    cal = 12.0 / 0.875
    close(sov["workability_pct"], 87.5)
    close(sov["calendar_hours"], cal)
    close(sov["vessel_cost"], cal / 24.0 * 30000.0)
    close(sov["total_cost"], cal / 24.0 * 30000.0 + cal * 100.0)
    w = {x["vessel"]: x for x in data["om_windows"]}
    assert w["CTV"]["windows_hours"] == [2.0, 2.0] and w["CTV"]["usable_window_count"] == 2
    close(w["CTV"]["usable_window_pct"], 50.0)
    assert w["SOV"]["windows_hours"] == [7.0] and w["SOV"]["usable_window_count"] == 1
    close(w["SOV"]["usable_window_pct"], 87.5)
    close(data["om_ctv_alpha_workability"], 3.0 / 8.0)
    sweep = {p["hs_limit_m"]: p for p in data["hs_limit_sweep"]}
    # 1.0 m: samples 0, 10, 11 (and 0.9 at 8) -> windows 3, 3, 6 h; none of 9 h.
    close(sweep[1.0]["calm_hours_pct"], 100.0 * 12.0 / 36.0)
    assert sweep[1.0]["screening_status"] == "fail"
    # 2.5 m: every reading but -99 -> windows 27 and 6 h.
    close(sweep[2.5]["calm_hours_pct"], 100.0 * 33.0 / 36.0)
    close(sweep[2.5]["workability_pct"], 100.0 * 27.0 / 36.0)


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["om_tradeoff"][0]["total_cost"] *= 1.001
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
