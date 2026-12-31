# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#7850)."""

import hashlib
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_viv_analysis_module_report.py"
REPORT = ROOT / "docs/reports/modules/viv_analysis"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")
# Strouhal table values as written in the module (finding F4: no cited source).
ST = {"smooth": 0.20, "rough": 0.21, "straked": 0.17, "helical_strake": 0.16}


def builder():
    spec = importlib.util.spec_from_file_location("viv_analysis_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected):
    assert actual == pytest.approx(expected, rel=1e-12, abs=1e-15)


def assert_oracle(data):
    """Closed forms for D = 0.5 m, nu = 1e-6 m^2/s: Re = V D / nu, f_s = St V / D."""
    i = data["inputs"]
    assert (i["outer_diameter_m"], i["kinematic_viscosity_m2_s"], i["velocity_m_s"]) == (0.5, 1.0e-6, 1.0)
    for key, st in ST.items():
        row = data["worked"][key]
        close(row["strouhal"], st)
        close(row["frequency_hz"], st * 1.0 / 0.5)
        close(row["reynolds"], 5.0e5)
    assert data["worked"]["smooth"]["frequency_hz"] == pytest.approx(0.4, abs=1e-12)
    speeds = [1.0 - 0.01 * z for z in (0, 10, 20, 30, 40, 50)]
    for z, v, row in zip((0, 10, 20, 30, 40, 50), speeds, data["profile"], strict=True):
        close(row["depth_m"], z)
        close(row["velocity_m_s"], v)
        close(row["frequency_hz"], 0.4 * v)
    close(data["profile_dominant_hz"], 0.4)
    close(data["profile_rms_hz"], 0.4 * math.sqrt(sum(v * v for v in speeds) / 6))
    assert data["profile_rms_hz"] == pytest.approx(0.30768, abs=5e-6)
    for v, row in zip(i["sweep_velocity_m_s"], data["velocity_sweep"], strict=True):
        close(row["frequency_hz"], 0.4 * v)
        close(row["reynolds"], v * 0.5 / 1.0e-6)


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["worked"]["rough"]["frequency_hz"] *= 1.001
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


def test_empty_output_preserves_project(tmp_path, monkeypatch):
    monkeypatch.chdir(tmp_path)
    Path("README.md").write_text("project notes", encoding="utf-8")
    monkeypatch.setattr("sys.argv", [str(SCRIPT), "--output-dir", ""])
    with pytest.raises(SystemExit) as error:
        builder().main()
    assert error.value.code == 2
    assert Path("README.md").read_text(encoding="utf-8") == "project notes"
    assert list(tmp_path.iterdir()) == [tmp_path / "README.md"]


@pytest.mark.parametrize("previous_build", [False, True])
def test_output_conflict_precedes_any_write(tmp_path, previous_build):
    module = builder()
    if previous_build:
        module.build(tmp_path)
        module.build(tmp_path)
        (tmp_path / "index.html").unlink()
    (tmp_path / "README.md").write_text("project notes", encoding="utf-8")
    with pytest.raises(ValueError):
        module.build(tmp_path)
    assert (tmp_path / "README.md").read_text(encoding="utf-8") == "project notes"
    assert not (tmp_path / "index.html").exists()


@pytest.mark.parametrize("edit", ["review_notes", "schema_version", "sources"])
def test_edited_manifest_stops_rebuild_before_writes(tmp_path, monkeypatch, edit):
    module = builder()
    module.build(tmp_path)
    path = tmp_path / "manifest.json"
    manifest = json.loads(path.read_bytes())
    if edit == "sources":
        manifest[edit][module.CORE] = "0" * 64
    else:
        manifest[edit] = "pending engineer verification"
    path.write_text(module.json_text(manifest), encoding="utf-8")
    before = {file: file.read_bytes() for file in tmp_path.iterdir()}
    monkeypatch.setattr(module, "README", "replacement")
    with pytest.raises(ValueError, match="manifest"):
        module.build(tmp_path)
    assert {file: file.read_bytes() for file in tmp_path.iterdir()} == before
