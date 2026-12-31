# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#7866)."""

import hashlib
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_cross_sections_module_report.py"
REPORT = ROOT / "docs/reports/modules/cross_sections"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")


def builder():
    spec = importlib.util.spec_from_file_location("cross_sections_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected):
    assert actual == pytest.approx(expected, rel=1e-12, abs=1e-15)


def assert_oracle(data):
    # Core 0-20 mm, insulation 20-40 mm, sheath 40-50 mm; areas in units of pi x 1e-4 m^2.
    areas = [1.0 * math.pi * 1e-4, 3.0 * math.pi * 1e-4, 2.25 * math.pi * 1e-4]
    densities, moduli = [8000.0, 1000.0, 1000.0], [1.0e11, 1.0e9, 1.0e9]
    for row, area, rho in zip(data["layers"], areas, densities, strict=True):
        close(row["area_m2"], area)
        close(row["mass_kg_m"], rho * area)
    close(data["dry_mass_kg_m"], (8000.0 + 3 * 1000.0 + 2.25 * 1000.0) * math.pi * 1e-4)
    close(data["bonded"]["area_m2"], 6.25 * math.pi * 1e-4)
    close(data["bonded"]["axial_stiffness_n"], 10.525 * math.pi * 1e6)
    close(data["bonded"]["equivalent_modulus_pa"], 10.525e6 / 6.25e-4)
    assert data["bonded"]["equivalent_modulus_pa"] == pytest.approx(1.684e10, rel=1e-12)
    assert sum(moduli[i] * areas[i] for i in range(3)) == pytest.approx(3.306525e7, rel=1e-6)
    assert len(data["fixtures"]) == 5 and all(f["is_valid"] for f in data["fixtures"])


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_fixture_mass_and_rigidity_require_more_than_conversion():
    from digitalmodel.subsea.cross_sections.io import load_cross_section_fixture
    from digitalmodel.subsea.cross_sections.reporting import fixture_paths

    fixtures = [load_cross_section_fixture(path) for path in fixture_paths()]
    layers = [layer for fixture in fixtures for layer in fixture.radial_layers]
    assert sum(layer.density is None for layer in layers) == 11
    assert sum(not fixture.radial_layers for fixture in fixtures) == 2
    coating, = [layer for layer in layers if layer.density is not None]
    mass = coating.density.value * math.pi * (
        coating.outer_diameter.value**2 - coating.inner_diameter.value**2
    ) / 4e6  # mm² to m²
    close(mass, 3040 * math.pi * (0.430**2 - 0.330**2) / 4)
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    findings = page.split('id="s8"')[1].split('id="s9"')[0]
    assert f"{mass:.4f} kg/m" in findings
    assert "11 of 12 radial layers" in findings
    actions = page.split('id="s9"')[1].split('id="s10"')[0]
    for term in ("density", "Young’s modulus", "bonding", "packed-component model"):
        assert term in actions


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["bonded"]["axial_stiffness_n"] *= 1.001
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
