# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-count oracle and delivery-integrity checks for the report (#7123)."""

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


def hand(limit, required):
    """Hand count of the synthetic 16-sample, 3 h record (-99 is missing)."""
    hs = [1.0, 1.2, 1.5, 1.6, 0.8, 0.9, 1.1, 1.4, 1.3, 2.0, -99.0,
          1.0, 1.0, 1.0, 1.0, 1.0]
    windows, run = [], 0
    for value in hs + [-1.0]:
        if 0 <= value <= limit:
            run += 1
        elif run:
            windows.append(3.0 * run)
            run = 0
    usable = [d for d in windows if d >= required]
    workability = 100.0 * sum(usable) / 48.0
    return {"num_windows": len(windows), "num_viable_windows": len(usable),
            "longest_window_hours": max(windows, default=0.0),
            "calm_hours_pct": 100.0 * sum(windows) / 48.0, "workability_pct": workability,
            "screening_status": "pass" if usable and workability >= 50.0 else "fail"}


def assert_screen(row, expected):
    for key, value in expected.items():
        assert row[key] == pytest.approx(value, rel=1e-12), key


def assert_oracle(data):
    i = data["inputs"]
    assert (i["time_step_hours"], i["hs_limit_m"], i["required_duration_hours"]) == (3.0, 1.5, 12.0)
    w = data["worked"]
    # Written out: windows 9, 15, 15 h; usable 15 + 15 of 48 h.
    assert [s["duration_hours"] for s in w["windows"]] == [9.0, 15.0, 15.0]
    assert [s["start_hours"] for s in w["windows"]] == [0.0, 12.0, 33.0]
    assert w["calm_hours_pct"] == pytest.approx(81.25, rel=1e-12)
    assert w["workability_pct"] == pytest.approx(62.5, rel=1e-12)
    assert w["screening_status"] == "pass"
    assert_screen(w, hand(1.5, 12.0))
    for limit, row in zip(i["sweep_hs_limit_m"], data["limit_sweep"], strict=True):
        assert_screen(row, hand(limit, 12.0))
    for required, row in zip(i["sweep_duration_hours"], data["duration_sweep"], strict=True):
        assert_screen(row, hand(1.5, required))
    ctv, sov = data["om"]
    # CTV: 6 of 8 hours workable; SOV: 7 of 8 (hour 4 wind 16 m/s).
    expected = {"CTV": (0.75, 6000.0, 0), "SOV": (0.875, 24000.0, 1)}
    for row in (ctv, sov):
        p, rate, usable = expected[row["vessel"]]
        calendar = 4.0 / p
        assert row["workability_pct"] == pytest.approx(100 * p, rel=1e-12)
        assert row["calendar_hours"] == pytest.approx(calendar, rel=1e-12)
        assert row["standby_hours"] == pytest.approx(calendar - 4.0, rel=1e-12)
        assert row["vessel_cost"] == pytest.approx(calendar / 24 * rate, rel=1e-12)
        assert row["downtime_cost"] == pytest.approx(calendar * 100.0, rel=1e-12)
        assert row["usable_window_count"] == usable
    assert ctv["total_cost"] == pytest.approx(1866.6667, abs=1e-4)


def test_committed_results_match_hand_count():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_count():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["worked"]["workability_pct"] *= 1.001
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
