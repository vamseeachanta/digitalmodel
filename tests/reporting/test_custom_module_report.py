# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#7853)."""

import hashlib
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_custom_module_report.py"
REPORT = ROOT / "docs/reports/modules/custom"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")
IN2 = 0.0254**2
G = 200e9 / 2.6


def builder():
    spec = importlib.util.spec_from_file_location("custom_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected):
    assert actual == pytest.approx(expected, rel=1e-12, abs=1e-15)


def wall(od, wt):
    d = od - 2 * wt
    a, i = math.pi * (od**2 - d**2) / 4, math.pi * (od**4 - d**4) / 64
    return {"A": a, "I": i, "J": 2 * i, "MassPerUnitLength": 7800 * a,
            "EA": 200e9 * a, "EI": 200e9 * i, "GJ": G * 2 * i}


def assert_rec(rec, expected):
    for key, value in expected.items():
        close(rec[key], value)


def assert_oracle(data):
    i = data["inputs"]
    assert (i["outer_od_m"], i["outer_wt_m"], i["inner_od_m"], i["inner_wt_m"]) == (0.2, 0.01, 0.1, 0.008)
    assert (i["E_Pa"], i["poisson"], i["rho_steel"]) == (200e9, 0.3, 7800.0)
    outer, inner = wall(0.2, 0.01), wall(0.1, 0.008)
    assert_rec(data["single"], outer)
    assert_rec(data["inner"], inner)
    assert_rec(data["system"], {k: outer[k] + inner[k] for k in ("MassPerUnitLength", "EA", "EI", "GJ")})
    assert data["system"]["MassPerUnitLength"] == pytest.approx(64.594, abs=5e-4)
    steel, bore = math.pi * (100 - 81) / 4, math.pi * 81 / 4
    coat, outer_in2 = math.pi * (144 - 100) / 4, math.pi * 144 / 4
    mass = (steel * 7800 + coat * 900 + bore * 1000) * IN2
    L = data["legacy"]
    close(L["steel_area_in2"], steel)
    close(L["coating_area_in2"], coat)
    close(L["mass_kg_m"], mass)
    close(L["weight_N_m"], (mass - outer_in2 * 1025 * IN2) * 9.81)
    for t, rec in zip(i["sweep_wt_m"], data["sweep"], strict=True):
        assert_rec(rec, wall(0.2, t))


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["system"]["EI"] *= 1.001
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


def test_report_folder_is_listed_in_the_module_index():
    # docs/reports/modules is the index since #8157; the folder must hold index.html.
    assert (ROOT / "docs/reports/modules/custom/index.html").is_file()
