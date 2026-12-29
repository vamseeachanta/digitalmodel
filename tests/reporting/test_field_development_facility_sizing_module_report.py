# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the pump power report (#7104)."""

import hashlib
import importlib.util
import json
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_field_development_facility_sizing_module_report.py"
REPORT = ROOT / "docs/reports/modules/field_development_facility_sizing"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")


def builder():
    spec = importlib.util.spec_from_file_location("field_development_facility_sizing_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def assert_oracle(data):
    # Synthetic duty written out independently of the builder: 12 MPa x 0.25 m3/s.
    base = data["base"]
    assert base["hydraulic_power_kw"] == pytest.approx(12e6 * 0.25 / 1000.0, rel=1e-15)  # 3000 kW
    assert base["shaft_power_kw"] == pytest.approx(3000.0 / 0.75, rel=1e-15)  # 4000 kW
    for row in data["efficiency_sweep"]:
        assert row["shaft_power_kw"] == pytest.approx(3000.0 / row["efficiency"], rel=1e-15)
    assert [row["efficiency"] for row in data["efficiency_sweep"]] == [1.0, 0.85, 0.75, 0.5]
    assert data["zero_flow"] == {"hydraulic_power_kw": 0.0, "shaft_power_kw": 0.0,
                                 "hydraulic_sign": 1.0}
    r = data["refusals"]
    assert r["overflow_hydraulic"].startswith("ValueError") and "power" in r["overflow_hydraulic"]
    assert r["overflow_shaft"].startswith("ValueError") and "power" in r["overflow_shaft"]
    assert r["zero_pressure"].startswith("ValueError") and "pressure_rise_pa" in r["zero_pressure"]
    assert r["efficiency_above_one"].startswith("ValueError") and "efficiency" in r["efficiency_above_one"]
    assert r["boolean_flow"].startswith("TypeError") and "flow_m3_s" in r["boolean_flow"]


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["base"]["shaft_power_kw"] = 3000.0 * 0.75  # efficiency applied the wrong way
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


def test_empty_output_dir_preserves_working_directory(tmp_path, monkeypatch):
    monkeypatch.chdir(tmp_path)
    readme = tmp_path / "README.md"
    readme.write_text("existing")
    monkeypatch.setattr("sys.argv", [str(SCRIPT), "--output-dir", ""])
    with pytest.raises(SystemExit) as exc:
        builder().main()
    assert exc.value.code == 2
    assert readme.read_text() == "existing"
    assert list(tmp_path.iterdir()) == [readme]
    with pytest.raises(ValueError, match="empty"):
        builder().build("")


@pytest.mark.parametrize("name", ARTIFACTS)
def test_unrelated_output_refused_before_writing(tmp_path, name):
    target = tmp_path / name
    target.write_text("unrelated")
    with pytest.raises(FileExistsError):
        builder().build(tmp_path)
    assert target.read_text() == "unrelated"
    assert list(tmp_path.iterdir()) == [target]


def test_rebuild_protects_modified_delivery(tmp_path):
    report = builder()
    report.build(tmp_path)
    report.build(tmp_path)
    readme = tmp_path / "README.md"
    readme.write_text("local changes")
    with pytest.raises(FileExistsError):
        report.build(tmp_path)
    assert readme.read_text() == "local changes"


@pytest.mark.parametrize("edit", ["notes", "version", "convention", "source", "format"])
def test_modified_manifest_preserves_all_five_files(tmp_path, edit):
    report = builder()
    report.build(tmp_path)
    path = tmp_path / "manifest.json"
    manifest = json.loads(path.read_bytes())
    if edit == "notes":
        manifest["review_notes"] = "Keep the pump duty on hold"
    elif edit == "version":
        manifest["schema_version"] = 2
    elif edit == "convention":
        manifest["digest_convention"] = "local convention"
    elif edit == "source":
        manifest["sources"][report.SOURCES[0]] = "0" * 64
    text = json.dumps(manifest) if edit == "format" else report.json_text(manifest)
    path.write_bytes(text.encode("utf-8"))

    before = {name: (tmp_path / name).read_bytes() for name in ARTIFACTS}
    report.README += "New revision\n"  # Detect a partial write before refusal.
    with pytest.raises(FileExistsError):
        report.build(tmp_path)
    assert {p.name: p.read_bytes() for p in tmp_path.iterdir()} == before


def test_blank_pathlike_refused_before_creating_output(tmp_path, monkeypatch):
    class BlankPath:
        def __fspath__(self):
            return "   "

    monkeypatch.chdir(tmp_path)
    with pytest.raises(ValueError, match="empty"):
        builder().build(BlankPath())
    assert list(tmp_path.iterdir()) == []
