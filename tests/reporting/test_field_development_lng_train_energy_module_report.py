# Copyright (c) 2026 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the LNG train report (#7104)."""

import hashlib
import importlib.util
import json
import sys
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_field_development_lng_train_energy_module_report.py"
REPORT = ROOT / "docs/reports/modules/field_development_lng_train_energy"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")


def builder():
    spec = importlib.util.spec_from_file_location("field_development_lng_train_energy_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def assert_oracle(data):
    # Synthetic docstring case: 8.76 Mt/a over 8760 h, 250 kWh/t, efficiency 0.4, LHV 50 MJ/kg.
    s = data["synthetic"]
    assert s["lng_t_per_h"] == pytest.approx(1000.0, rel=1e-12)
    assert s["shaft_power_mw"] == pytest.approx(250.0, rel=1e-12)
    assert s["fuel_heat_mw"] == pytest.approx(625.0, rel=1e-12)
    assert s["fuel_t_per_h"] == pytest.approx(45.0, rel=1e-12)
    assert s["fuel_share_of_feed"] == pytest.approx(45.0 / 1045.0, rel=1e-12)
    # Cited two-train set written out by hand: 2 x 5 Mt/a, 306.6 kWh/t, 0.41, 50 MJ/kg,
    # 2 x 160,000 m3 tanks, 173,000 m3 cargoes, 450 kg/m3.
    c = data["cited"]
    t = c["per_train"]
    lng = 5e9 / 8760.0  # kg/h
    shaft = lng * 306.6  # W: kg/h x kWh/t = W
    fuel = shaft / 1e3 / 0.41 * 3.6 / 50.0  # kg/h, with shaft in kW
    assert c["trains"] == 2
    assert t["lng_t_per_h"] == pytest.approx(lng / 1e3, rel=1e-12)  # 570.776
    assert t["shaft_power_mw"] == pytest.approx(175.0, rel=1e-9)
    assert t["fuel_heat_mw"] == pytest.approx(175.0 / 0.41, rel=1e-9)  # 426.829
    assert t["fuel_t_per_h"] == pytest.approx(fuel / 1e3, rel=1e-12)  # 30.732
    assert t["fuel_share_of_feed"] == pytest.approx(fuel / (lng + fuel), rel=1e-12)  # 0.051091
    assert c["plant_shaft_power_mw"] == pytest.approx(350.0, rel=1e-9)
    assert c["storage_hours"] == pytest.approx(2 * 160000 * 450 / 1e3 / (2 * lng / 1e3), rel=1e-12)  # 126.144
    assert c["cargoes_per_year"] == pytest.approx(10e9 / (173000 * 450), rel=1e-12)  # 128.452
    r = data["refusals"]
    for key in ("overflow_lng_rate", "overflow_fuel_rate", "overflow_storage"):
        assert r[key].startswith("ValueError") and "finite" in r[key], key
    for key in ("source_none", "run_inputs_source_none"):
        assert r[key].startswith("TypeError") and "source" in r[key], key
    assert r["blank_source"].startswith("ValueError") and "citation" in r["blank_source"]
    assert r["stream_days_367"].startswith("ValueError")
    assert r["efficiency_one"].startswith("ValueError")
    assert r["boolean_capacity"].startswith("TypeError")
    assert r["cargoes_zero_density"].startswith("ValueError")
    # Revision B, F3: missing inputs are named in input order, not a bare KeyError.
    assert r["run_inputs_missing_keys"] == "ValueError: input set is missing: tanks, cargo_m3"
    assert r["run_inputs_bare_value"].startswith(
        "ValueError: cargo_m3 must be an object with 'value' and 'source'")


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["cited"]["per_train"]["fuel_heat_mw"] = 175.0 * 0.41  # efficiency applied the wrong way
    with pytest.raises(AssertionError):
        assert_oracle(data)


@pytest.mark.parametrize("destination", ["", "   "])
@pytest.mark.parametrize("cli", [False, True])
def test_blank_destination_preserves_files(tmp_path, monkeypatch, destination, cli):
    module = builder()
    monkeypatch.chdir(tmp_path)
    readme = tmp_path / "README.md"
    readme.write_bytes(b"Project documentation\n")
    if cli:
        monkeypatch.setattr(sys, "argv", [str(SCRIPT), "--output-dir", destination])
        with pytest.raises(SystemExit) as error:
            module.main()
        assert error.value.code == 2
    else:
        with pytest.raises(ValueError, match="output"):
            module.build(destination)
    assert list(tmp_path.iterdir()) == [readme]
    assert readme.read_bytes() == b"Project documentation\n"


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
