# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the economics
module report (#8241). Expected values are the closed forms H1 to H4 of the
report, section 5, never builder output."""

import hashlib
import importlib.util
import json
from math import pi
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_economics_module_report.py"
REPORT = ROOT / "docs/reports/modules/economics"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")


def builder():
    spec = importlib.util.spec_from_file_location("economics_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected):
    assert actual == pytest.approx(expected, rel=1e-12, abs=0)


def assert_oracle(data):
    b, c = data["base"], data["capex"]
    # H1: area 0.09 pi m^2 over 24 m at 1000 kg/m^3; 2 USD/kg.
    close(b["steel_mass_kg"], 2160 * pi)
    close(b["steel_cost"], 4320 * pi)
    # H2: coating 24 pi m^2 at 3 USD/m^2; two 12 m sections, one weld.
    close(b["coating_area_m2"], 24 * pi)
    close(b["coating_cost"], 72 * pi)
    assert b["weld_count"] == 1 and b["weld_ndt_cost"] == 100.0
    close(b["total_cost"], 4392 * pi + 100)
    close(b["cost_per_m"], 183 * pi + 100 / 24)
    # H3: every category priced.
    bd = c["breakdown"]
    close(bd["concrete_coating"], 26.4 * pi)
    assert c["lay_days"] == 2.0
    assert bd["installation"] == 2500.0
    close(bd["survey"], 74.0)
    assert bd["shore_approach"] == 700.0 and bd["tie_in_commissioning"] == 600.0
    close(c["total_cost"], 4418.4 * pi + 3974)
    close(c["cost_per_km"], (4418.4 * pi + 3974) / 0.024)
    assert set(c["category_status"].values()) == {"EVALUATED"}
    # H4: mass = pi t (1 - t) 24 000; total = 2 mass + 72 pi + 100.
    assert [r["wall_thickness_m"] for r in data["sweep"]] == [0.025, 0.05, 0.1, 0.2]
    for r in data["sweep"]:
        t = r["wall_thickness_m"]
        close(r["steel_mass_kg"], pi * t * (1 - t) * 24000)
        close(r["total_cost"], 2 * pi * t * (1 - t) * 24000 + 72 * pi + 100)


def test_rendered_hand_values():
    assert f"{2160 * pi:,.3f}" == "6,785.840"
    assert f"{4418.4 * pi + 3974:,.3f}" == "17,854.813"
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "6,785.840 kg" in text and "17,854.813 USD" in text


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["capex"]["breakdown"]["installation"] = 2000.0
    with pytest.raises(AssertionError):
        assert_oracle(data)


def test_rebuild_is_byte_identical(tmp_path):
    builder().build(tmp_path)
    assert {p.name for p in REPORT.iterdir()} == set(ARTIFACTS)
    for name in ARTIFACTS:
        assert (tmp_path / name).read_bytes() == (REPORT / name).read_bytes(), name


def test_manifest_binds_artifacts_and_sources():
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    assert set(manifest["artifacts"]) == set(ARTIFACTS) - {"manifest.json"}
    for name, digest in manifest["artifacts"].items():
        assert hashlib.sha256((REPORT / name).read_bytes()).hexdigest() == digest, name
    for path, digest in manifest["sources"].items():
        assert hashlib.sha256((ROOT / path).read_bytes()).hexdigest() == digest, path


def test_report_has_ten_sections_and_revision_table():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    for k in range(1, 11):
        assert f'id="s{k}"' in text
    assert "Revision history" in text and "changes-panel" in text


def test_report_names_every_package_module():
    words = {4: "four", 5: "five", 6: "six", 7: "seven", 8: "eight"}
    modules = sorted(p.stem for p in (ROOT / "src/digitalmodel/economics").glob("*.py") if p.stem != "__init__")
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert f"holds {words[len(modules)]} modules" in text
    assert f"the other {words[len(modules) - 1]} modules" in text
    for name in modules:
        assert f"<code>{name}</code>" in text, name
    assert ("<code>energy_tech_screen</code>, <code>interconnection_queue_screen</code> "
            "and <code>ppa_vs_grid_screen</code> are under issue #8068") in text


def test_module_list_drift_refuses_build(tmp_path, monkeypatch):
    module = builder()
    monkeypatch.delitem(module.MODULE_SCOPE, "interconnection_queue_screen")
    with pytest.raises(ValueError, match="drifted"):
        module.build(tmp_path)
    assert not any(tmp_path.iterdir())
