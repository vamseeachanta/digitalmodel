# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the concept screening report (#7104)."""

import hashlib
import importlib.util
import json
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_field_development_concept_screening_module_report.py"
REPORT = ROOT / "docs/reports/modules/field_development_concept_screening"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")


def builder():
    spec = importlib.util.spec_from_file_location("field_development_concept_screening_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


# 1500 m, 8 wells, 300 MMbbl, 120 000 bopd, oil, 80 km; parameters of data/concept_params.yml
# written out here independently of the module.
WELLS = 8
SCHEDULE = {h: 260.0 * m + WELLS * 9.0 for h, m in
            {"TLP": 1.00, "Spar": 1.05, "Semi": 1.10, "FPSO": 1.20,
             "Subsea_Tieback": 0.55, "Dry_Tree_Unit": 1.15}.items()}
RIG = {h: WELLS * 95.0 * f for h, f in
       {"TLP": 1.00, "Spar": 1.02, "Semi": 1.05, "FPSO": 1.10,
        "Subsea_Tieback": 1.15, "Dry_Tree_Unit": 0.98}.items()}
INTERVENTION = {h: a * 1.5 * WELLS for h, a in
                {"TLP": 1.00, "Spar": 1.05, "Semi": 1.45, "FPSO": 1.50,
                 "Subsea_Tieback": 1.70, "Dry_Tree_Unit": 1.00}.items()}
TLP_FRACTIONS = {"hull": 0.22, "topsides": 0.30, "surf": 0.18,
                 "drilling_completion": 0.25, "installation": 0.05}


def norm(value, values):
    lo, hi = min(values), max(values)
    return 100.0 * (1.0 - (value - lo) / (hi - lo))


def assert_oracle(data):
    b, p = data["base"], data["probes"]
    for host in SCHEDULE:
        row = b["hosts"][host]
        assert row["schedule_weeks"] == pytest.approx(SCHEDULE[host]), host
        assert row["rig_days"] == pytest.approx(RIG[host]), host
        assert row["intervention_index"] == pytest.approx(INTERVENTION[host]), host
    # TLP CAPEX split on the estimate_capex base (reviewed in the cost estimators report).
    tlp = b["hosts"]["TLP"]
    base = b["capex_base_from_estimate_capex_usd_bn"]["TLP"]
    for item, fraction in TLP_FRACTIONS.items():
        assert tlp["capex_line_items_usd_bn"][item] == pytest.approx(base * fraction, abs=5e-5), item
    eng_pm = base * 0.04
    contingency = (base + eng_pm) * 0.15
    assert tlp["capex_usd_bn"] == pytest.approx(base + eng_pm + contingency, abs=2e-4)
    # TLP suitability: 0.40 x 100 + 0.30 x 100 + 0.20 x 80 + 0.10 x 90 = 95.
    assert tlp["suitability"] == pytest.approx(0.40 * 100 + 0.30 * 100 + 0.20 * 80 + 0.10 * 90)
    # Tieback suitability: reservoir 50 - (300 - 150)/10 = 35, distance 5 - 0.1 x 20 = 3.
    assert b["hosts"]["Subsea_Tieback"]["suitability"] == pytest.approx(
        0.40 * 100 + 0.30 * 35 + 0.20 * 3 + 0.10 * 80)
    capex = {h: r["capex_usd_bn"] for h, r in b["hosts"].items()}
    tlp_norm = {"schedule": norm(SCHEDULE["TLP"], SCHEDULE.values()),
                "rig_days": norm(RIG["TLP"], RIG.values()),
                "capex": norm(capex["TLP"], capex.values()),
                "intervention": norm(INTERVENTION["TLP"], INTERVENTION.values())}
    weighted = (0.35 * tlp_norm["capex"] + 0.25 * tlp_norm["schedule"]
                + 0.15 * tlp_norm["rig_days"] + 0.25 * tlp_norm["intervention"])
    assert tlp["weighted_axis_score"] == pytest.approx(weighted, abs=0.01)
    assert tlp["composite"] == pytest.approx(0.85 * weighted + 0.15 * 95, abs=0.01)
    # Tieback is best on schedule and CAPEX and worst on rig-days and intervention.
    assert b["hosts"]["Subsea_Tieback"]["composite"] == pytest.approx(0.85 * 60 + 0.15 * 59.1, abs=0.005)
    assert b["order"][0] == "TLP" and b["selected"] == "TLP"
    assert b["governing_axis"] == "capex"
    # Probes behind the findings.
    assert p["gated_dtu_in"]["composite"]["Dry_Tree_Unit"] == 0.0
    assert p["gated_dtu_in"]["composite"]["TLP"] != p["gated_dtu_out"]["composite"]["TLP"]
    assert p["unknown_weight_key"]["weighted"]["Subsea_Tieback"] == pytest.approx(60.0 / 1.5, abs=0.01)
    assert p["negative_capex_weight"]["composite"]["Subsea_Tieback"] > 100.0
    assert p["single_candidate"]["composite"]["TLP"] == pytest.approx(0.85 * 100 + 0.15 * 95)


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["base"]["hosts"]["FPSO"]["schedule_weeks"] = 260.0 * 1.20 + 8 * 9.5  # per-well weeks misread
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


def test_empty_output_dir_preserves_working_files(tmp_path, monkeypatch):
    import sys

    monkeypatch.chdir(tmp_path)
    monkeypatch.setattr(sys, "argv", [str(SCRIPT), "--output-dir", ""])
    for name in ARTIFACTS:
        (tmp_path / name).write_bytes(b"existing notes")
    with pytest.raises(SystemExit) as stop:
        builder().main()
    assert stop.value.code == 2
    assert all((tmp_path / name).read_bytes() == b"existing notes" for name in ARTIFACTS)
