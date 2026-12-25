# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#7102)."""

import hashlib
import importlib.util
import json
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_drilling_riser_module_report.py"
REPORT = ROOT / "docs/reports/modules/drilling_riser"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")
KIPS_TO_KN = 4.44822


def builder():
    spec = importlib.util.spec_from_file_location("drilling_riser_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected):
    assert actual == pytest.approx(expected, rel=1e-12, abs=1e-12)


def chain(mud):
    t_sr = 2000.0 * 1.05 - 1500.0 * 0.96 + 0.18 * (mud * 1500.0 - 10.05 * 1500.0)
    t_min = t_sr * 6.0 / (0.9 * 5.0)
    capacity = 5 * 150.0 * KIPS_TO_KN
    return t_sr, t_min, capacity, t_min / capacity


def assert_oracle(data):
    w = data["worked"]
    t_sr, t_min, capacity, util = chain(15.0)
    close(w["t_srmin_kn"], t_sr)
    close(w["t_srmin_kn"], 1996.5)
    close(w["system_factor"], 6.0 / 4.5)
    close(w["t_min_kn"], t_min)
    close(w["t_min_kn"], 2662.0)
    close(w["capacity_kn"], capacity)
    close(w["utilization"], util)
    assert w["verdict"] == "PASS"
    close(w["flat_screen_kn"], 500.0 * 1.25)
    close(w["effective_tension_kn"], 2662.0 - 500.0 * 0.5)
    close(w["barlow_wall_mm"], 10.0 * 533.4 * 1.5 / (2 * 552.0))
    assert round(w["barlow_wall_mm"], 3) == 7.247
    assert w["f1_negative_n_fail"].startswith("ValueError") and "n_fail" in w["f1_negative_n_fail"]
    assert w["f1_negative_demand"].startswith("ValueError")
    assert w["f2_fractional_n_fail"].startswith("ValueError")
    close(w["f3_depth_share_1_5_kn"], -200.0)
    for p in data["mud_sweep"]:
        t_sr, t_min, capacity, util = chain(p["mud_density_kn_m3"])
        close(p["t_srmin_kn"], t_sr)
        close(p["t_min_kn"], t_min)
        close(p["utilization"], util)
        assert p["verdict"] == ("PASS" if util <= 1.0 else "EXCEEDS")


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["worked"]["t_min_kn"] = 1996.5  # the slip-ring value without the tensioner factor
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
