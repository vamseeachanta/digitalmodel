# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#7110)."""

import hashlib
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_code_checks_module_report.py"
REPORT = ROOT / "docs/reports/modules/code_checks"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")


def builder():
    spec = importlib.util.spec_from_file_location("code_checks_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected):
    assert actual == pytest.approx(expected, rel=1e-12, abs=1e-12)


def hand_course(diameter_m, level_m, bottom_m, g, ca_mm, sd, st):
    """One-foot equations written out: td = 4.9 D (H - 0.3) G / Sd + CA,
    tt = 4.9 D (H - 0.3) / St, with H measured from the course bottom."""
    head = max(level_m - bottom_m - 0.3, 0.0)
    return 4.9 * diameter_m * head * g / sd + ca_mm, 4.9 * diameter_m * head / st


def assert_oracle(data):
    i = data["inputs"]
    assert (i["diameter_m"], i["design_level_m"], i["specific_gravity"]) == (30.0, 18.0, 0.9)
    assert (i["corrosion_allowance_mm"], i["grade"], i["course_height_m"]) == (1.5, "A516M 485", 2.4)
    assert (i["design_mpa"], i["test_mpa"]) == (173, 195)
    worked = data["worked"]
    for k, row in enumerate(worked["courses"]):
        design, test = hand_course(30.0, 18.0, 2.4 * k, 0.9, 1.5, 173, 195)
        close(row["design_mm"], design)
        close(row["test_mm"], test)
        floor = 6.0
        assert row["required_mm"] == pytest.approx(max(design, test, floor), rel=1e-12)
    bottom = worked["courses"][0]
    # Numbers written out: 4.9 * 30 * 17.7 * 0.9 / 173 + 1.5 = 15.035896 mm.
    assert bottom["design_mm"] == pytest.approx(15.035896, abs=5e-7)
    assert bottom["test_mm"] == pytest.approx(13.343077, abs=5e-7)
    assert bottom["governing_case"] == "design" and bottom["selected_mm"] == 16
    assert worked["status"] == "NOT_EVALUATED"
    plates = sum(row["selected_mm"] for row in worked["courses"])
    assert plates == 16 + 14 + 12 + 10 + 8 + 6 + 6 + 6
    close(worked["shell_mass_kg"], math.pi * 30.0 * 2.4 * plates / 1000 * 7850.0)
    for row in data["gravity_sweep"]:
        design, test = hand_course(30.0, 18.0, 0.0, row["specific_gravity"], 1.5, 173, 195)
        close(row["design_mm"], design)
        close(row["test_mm"], test)
        assert row["governing_case"] == ("design" if design > test else "hydrostatic test")
    for row in data["diameter_sweep"]:
        d = row["diameter_m"]
        design, test = hand_course(d, 18.0, 0.0, 0.9, 1.5, 173, 195)
        close(row["design_mm"], design)
        close(row["test_mm"], test)


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["worked"]["courses"][0]["design_mm"] *= 1.001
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
