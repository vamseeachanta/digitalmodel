# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#7869)."""

import hashlib
import importlib.util
import json
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_bha_database_module_report.py"
REPORT = ROOT / "docs/reports/modules/bha_database"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")
FT_M, LBF_N = 0.3048, 4.4482216152605
# Assumed catalogue: every component 80 lbf/ft; mud 10 lb/gal, steel 65.5 lb/gal, margin 0.15.
# (total ft, ft below the first HWDP or drill pipe)
FEET = {"SYNTHETIC-PENDULUM": (91, 31), "SYNTHETIC-BUILDING": (74, 44),
        "SYNTHETIC-MOTOR": (86, 56)}


def builder():
    spec = importlib.util.spec_from_file_location("bha_database_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected):
    assert actual == pytest.approx(expected, rel=1e-12)


def hand(total_ft, below_ft, ppg=10.0):
    kb = 1 - ppg / 65.5
    air = total_ft * 80 * LBF_N
    return {"total_length_m": total_ft * FT_M, "air_weight_N": air,
            "buoyed_weight_N": kb * air,
            "available_wob_N": below_ft * 80 * kb * 0.85 * LBF_N,
            "max_od_m": 12 * 0.0254}


def assert_oracle(data):
    for key, (total, below) in FEET.items():
        row = data["assemblies"][key]
        for name, value in hand(total, below).items():
            close(row[name], value)
        assert row["r7_state"] == "WITHIN_ASSUMED_LIMIT"
    assert data["assemblies"]["SYNTHETIC-PENDULUM"]["available_wob_N"] == pytest.approx(
        7945.27, abs=5e-3)
    for row in data["mud_weight_sweep"]:
        for name, value in hand(91, 31, row["mud_weight_ppg"]).items():
            close(row[name], value)
    assert data["table14_audit"]["counts"]["total"] == 138


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["assemblies"]["SYNTHETIC-MOTOR"]["available_wob_N"] *= 1.001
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


def test_pendulum_wob_scope_in_report_and_revision_history():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    summary = text.split("Revision history", 1)[0]
    assert "bit and collar" in summary
    assert "collar-only" not in text
    history = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    assert "bit and collar" in history[0]["change"]
    close(builder().calculate()["assemblies"]["SYNTHETIC-PENDULUM"]["available_wob_N"],
          hand(91, 1 + 30)["available_wob_N"])
