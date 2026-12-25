# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#7116)."""

import hashlib
import importlib.util
import json
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_thermal_module_report.py"
REPORT = ROOT / "docs/reports/modules/thermal"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")


def builder():
    spec = importlib.util.spec_from_file_location("thermal_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected):
    assert actual == pytest.approx(expected, rel=1e-12, abs=1e-12)


def assert_oracle(data):
    w = data["worked"]
    r = w["row"]
    m = 40_000.0 / (1006.0 * 15.0)
    close(r["rack_kg_s"], m)
    close(r["rack_m3_s"], m / 1.19)
    close(r["supply_kg_s"], 10 * m * 1.1)
    close(r["return_c_hand"], 20.0 + 15.0 / 1.1)
    close(r["rti_hand_pct"], 100.0 / 1.1)
    close(w["rci_hi_pct"], (1 - 4.0 / (6 * 5.0)) * 100)
    close(w["rci_lo_pct"], (1 - 2.0 / (6 * 3.0)) * 100)
    assert w["classes"] == ["recommended"] * 3 + ["A1 allowable"] * 3
    v = w["ventilation"]
    gs_kw = 1000.0 / 0.96
    heat = 0.012 * 9000.0 + 2 * (0.030 * gs_kw + 1000.0 * 0.04 / 0.96)
    comb = 9000.0 * 0.0023 + 2 * gs_kw * 0.0020
    qc = comb / 1.13
    qh = heat / (1.13 * 1.01 * 12.5) - 0.4 * qc
    close(v["heat_kw"], heat)
    close(v["q_combustion_m3s"], qc)
    close(v["q_heat_m3s"], qh)
    close(v["q_total_m3s"], 1.5 * qc)
    assert v["governing"] == "1.5 q_c"
    assert v["q_total_m3s"] == pytest.approx(33.009, abs=5e-4)
    close(v["rise_exhaust_ducted_combustion_k"], heat / ((1.5 * qc - qc) * 1.13 * 1.01))
    assert w["f1_nan_inlets"].startswith("ValueError")
    for p in data["liquid_sweep"]:
        x = p["liquid_fraction"]
        close(p["rack_kg_s"], 100_000.0 * (1 - x) / (1006.0 * 15.0))


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["worked"]["rci_hi_pct"] = 100.0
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
