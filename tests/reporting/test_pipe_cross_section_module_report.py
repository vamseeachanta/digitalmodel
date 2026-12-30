# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#3310)."""

import hashlib
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_pipe_cross_section_module_report.py"
REPORT = ROOT / "docs/reports/modules/pipe_cross_section"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")


def builder():
    spec = importlib.util.spec_from_file_location("pipe_cross_section_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected):
    assert actual == pytest.approx(expected, rel=1e-12, abs=1e-15)


def ring(d_o_mm, d_i_mm):
    return math.pi * ((d_o_mm / 1000) ** 2 - (d_i_mm / 1000) ** 2) / 4


def hand(wall_mm, concrete_mm):
    """Closed form for the synthetic pipe: D 200 mm, steel 7800, coating 3 mm at 900,
    concrete at 2400, water 1025 kg/m^3, sealed empty bore."""
    d_o, d_i = 0.2, 0.2 - 2 * wall_mm / 1000
    inertia = math.pi * (d_o**4 - d_i**4) / 64
    area = math.pi * (d_o**2 - d_i**2) / 4
    plastic = (d_o**3 - d_i**3) / 6
    outer_mm = 206.0 + 2 * concrete_mm
    dry = ring(200, 200 - 2 * wall_mm) * 7800 + ring(206, 200) * 900 + ring(outer_mm, 206) * 2400
    displaced = math.pi * (outer_mm / 1000) ** 2 / 4 * 1025
    return {
        "steel_area_m2": area, "steel_second_moment_m4": inertia,
        "steel_polar_moment_m4": 2 * inertia,
        "steel_elastic_section_modulus_m3": inertia / 0.1,
        "steel_plastic_section_modulus_m3": plastic,
        "shape_factor": plastic / (inertia / 0.1),
        "steel_radius_of_gyration_m": math.sqrt(inertia / area),
        "outer_diameter_mm": outer_mm, "dry_mass_kg_m": dry,
        "displaced_mass_kg_m": displaced, "submerged_mass_kg_m": dry - displaced,
    }


def assert_row(row, expected):
    for key, value in expected.items():
        close(row[key], value)
    assert row["is_buoyant"] is (expected["submerged_mass_kg_m"] < 0)


def assert_oracle(data):
    i = data["inputs"]
    assert (i["steel_od_mm"], i["steel_wt_mm"], i["steel_density"]) == (200.0, 10.0, 7800.0)
    assert (i["lpp_thickness_mm"], i["lpp_density"]) == (3.0, 900.0)
    assert (i["concrete_thickness_mm"], i["concrete_density"]) == (40.0, 2400.0)
    assert (i["seawater_density"], i["internal_fluid_density"]) == (1025.0, 0.0)
    assert_row(data["worked"], hand(10.0, 40.0))
    assert data["worked"]["submerged_mass_kg_m"] == pytest.approx(56.624, abs=5e-4)
    for t, row in zip(i["sweep_wall_mm"], data["wall_sweep"], strict=True):
        assert_row(row, hand(t, 40.0))
    for c, row in zip(i["sweep_concrete_mm"], data["concrete_sweep"], strict=True):
        assert_row(row, hand(10.0, c))


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["worked"]["steel_second_moment_m4"] *= 1.001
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


def test_printed_density_domains():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "non-positive densities" not in page
    assert "Fluid densities may be zero" in page
    assert "absent layers" in page


def test_printed_displacement_unit():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "displaced volume [m³/m]" in page
