# Copyright (c) 2026 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the water production report (#7104)."""

import hashlib
import importlib.util
import json
import math
from pathlib import Path
import sys

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_field_development_water_production_module_report.py"
REPORT = ROOT / "docs/reports/modules/field_development_water_production"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")


def builder():
    spec = importlib.util.spec_from_file_location("field_development_water_production_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def assert_oracle(data):
    # One well, 1000 bbl/day plateau from day 0; watercut f = N / 2e6 for N from 0 to 1e6 bbl.
    q = data["rates"]
    assert q["cumulative_oil_bbl"] == pytest.approx(1000.0 * 300.0, rel=1e-12)  # 300,000
    assert q["oil_rate_bbl_per_day"] == pytest.approx(1000.0, rel=1e-12)
    assert q["watercut_fraction"] == pytest.approx(0.5 * 300000.0 / 1.0e6, rel=1e-12)  # 0.15
    assert q["water_rate_bbl_per_day"] == pytest.approx(1000.0 * 0.15 / 0.85, rel=1e-12)  # 176.471
    assert q["liquid_rate_bbl_per_day"] == pytest.approx(1000.0 + 1000.0 * 0.15 / 0.85, rel=1e-12)
    # integral of u / (1 - u) du is -u - ln(1 - u); dN = 2e6 du
    def primitive(u):
        return -u - math.log(1.0 - u)
    v = data["volumes"]
    assert v["whole_curve_bbl"] == pytest.approx(2.0e6 * (math.log(2.0) - 0.5), rel=1e-12)  # 386,294.361
    assert v["partial_bbl"] == pytest.approx(2.0e6 * (primitive(0.375) - primitive(0.125)), rel=1e-12)
    assert v["flat_bbl"] == pytest.approx(1.0e5 * 0.2 / 0.8, rel=1e-12)  # 25,000
    assert v["falling_bbl"] == pytest.approx(2.0e6 * (math.log(2.0) - 0.5), rel=1e-12)  # mirror
    assert v["empty_interval_bbl"] == 0.0
    for key, text in data["refusals"].items():
        assert text.startswith("ValueError"), key


def test_empty_output_dir_preserves_working_files(tmp_path, monkeypatch):
    monkeypatch.chdir(tmp_path)
    monkeypatch.setattr(sys, "argv", [str(SCRIPT), "--output-dir", ""])
    for name in ARTIFACTS:
        (tmp_path / name).write_bytes(b"existing")
    with pytest.raises(SystemExit) as error:
        builder().main()
    assert error.value.code == 2
    with pytest.raises(ValueError, match="output directory"):
        builder().build("")
    for name in ARTIFACTS:
        assert (tmp_path / name).read_bytes() == b"existing"


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_watercut_read_as_water_oil_ratio_fails_oracle():
    data = builder().calculate()
    data["rates"]["water_rate_bbl_per_day"] = 1000.0 * 0.15  # f taken as water / oil
    with pytest.raises(AssertionError):
        assert_oracle(data)


def test_accepted_refusal_fails_oracle():
    data = builder().calculate()
    data["refusals"]["watercut_one"] = "accepted"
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
