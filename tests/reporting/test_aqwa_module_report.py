# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Rebuild and independent value checks for the AQWA module report (#3314).

Expected values come from hand arithmetic written here or from the worked
values stated in src/digitalmodel/hydrodynamics/aqwa/docs/damping-basis.md,
never from the builder.
"""
import hashlib
import importlib.util
import json
import math
from pathlib import Path

import numpy as np
import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_aqwa_module_report.py"
REPORT = ROOT / "docs/reports/modules/aqwa"
GENERATED = ("index.html", "results.json", "changes.json", "README.md")
DRAG = 4.0 / (3.0 * math.pi) * 1025.0 * 1.0 * 10.0  # (4/(3 pi)) rho Cd A, E1


def builder():
    spec = importlib.util.spec_from_file_location("aqwa_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


@pytest.fixture(scope="module")
def committed():
    return json.loads((REPORT / "results.json").read_text(encoding="utf-8"))


def test_rebuild_matches_committed_report(tmp_path):
    out = tmp_path / "out"
    builder().write(out, tmp_path / "scratch")
    for name in GENERATED:
        assert (out / name).read_bytes() == (REPORT / name).read_bytes(), (
            f"{name} differs from a fresh build; rerun the builder (see README.md)")
    fresh = json.loads((out / "manifest.json").read_text())
    kept = json.loads((REPORT / "manifest.json").read_text())
    assert fresh["artifacts"] == kept["artifacts"]
    assert fresh["generator_sha256"] == kept["generator_sha256"]


def test_manifest_binds_committed_bytes():
    manifest = json.loads((REPORT / "manifest.json").read_text())
    assert set(manifest["artifacts"]) == set(GENERATED)
    for name, digest in manifest["artifacts"].items():
        assert hashlib.sha256((REPORT / name).read_bytes()).hexdigest() == digest


def test_deck6_grids_against_unit_conversions(committed):
    first, second = committed["deck6"]
    two_pi = 2 * math.pi
    assert first["omega_rad_s"] == pytest.approx([two_pi / 20, two_pi / 10, two_pi / 5],
                                                 rel=1e-11)
    assert first["directions_deg"] == [-180.0, -90.0, 0.0]
    # Generated FREQ 0.2-1.0 in five steps, then HRTZ 0.25 Hz.
    assert second["omega_rad_s"] == pytest.approx([0.2, 0.4, 0.6, 0.8, 1.0, two_pi * 0.25],
                                                  rel=1e-11)
    assert second["directions_deg"] == [45.0]


def test_viscous_damping_reproduces_basis_examples(committed):
    row = committed["viscous"]
    # Damping basis E2 and E3 worked values, quoted to the digits shown there.
    assert round(row["B33_N_s_per_m"][1], 1) == 2175.1
    assert round(row["B44_N_m_s_per_rad"][1], 1) == 435023.5
    omega = np.array([0.25, 0.5, 1.0])
    heave = np.array([math.sqrt((0.6**2 + 0.8**2) / 2), 1.0, 0.2])
    assert row["heave_heading_rms_m_per_m"] == pytest.approx(heave, rel=1e-11)
    assert row["B33_N_s_per_m"] == pytest.approx(DRAG * omega * heave, rel=1e-11)
    # Two members at |r| = 10 m, theta = 0.1 rad: 2 (4/(3 pi)) rho Cd A r^3 omega theta.
    assert row["B44_N_m_s_per_rad"] == pytest.approx(2 * DRAG * 1000 * omega * 0.1,
                                                     rel=1e-11)
    assert row["B55_N_m_s_per_rad"] == [0.0, 0.0, 0.0]
    assert row["citation_code_id"] == "AQWA-HARMONIC-1"


def test_combination_shares_sum_to_one_hundred(committed):
    viscous = committed["viscous"]
    rows = committed["combination"]
    b44 = np.array(viscous["B44_N_m_s_per_rad"])
    assert rows["B44"]["total"] == pytest.approx(1.0e5 + 5.0e4 + b44, rel=1e-11)
    assert rows["B44"]["external"] == pytest.approx(5.0e4 / (1.5e5 + b44) * 100, rel=1e-10)
    b33 = np.array(viscous["B33_N_s_per_m"])
    assert rows["B33"]["radiation"] == pytest.approx(
        np.array([3000.0, 2000.0, 1000.0]) / (np.array([3000.0, 2000.0, 1000.0]) + b33) * 100,
        rel=1e-10)
    assert rows["B33"]["external"] == [0.0, 0.0, 0.0]
    assert rows["B55"]["radiation"] == [100.0, 100.0, 100.0]
    for dof in rows.values():
        total = np.add(np.add(dof["radiation"], dof["viscous"]), dof["external"])
        assert total == pytest.approx(100.0, rel=1e-10)


def test_resonance_against_basis_and_hand_roots(committed):
    constant = committed["resonance"]["infinite-frequency added mass"]
    dependent = committed["resonance"]["frequency-dependent added mass"]
    # Damping basis E5: omega_n = 0.40824829, T_n = 15.39059796, zeta = 0.0102062073.
    for rows in (constant, dependent):
        roll = rows["roll"]
        assert round(roll["natural_frequency_rad_s"], 8) == 0.40824829
        assert round(roll["natural_period_s"], 8) == 15.39059796
        assert round(roll["zeta_at_natural_frequency"], 10) == 0.0102062073
        heave = rows["heave"]  # C = (I + A) 0.5^2 by construction
        assert heave["natural_frequency_rad_s"] == pytest.approx(0.5, rel=1e-11)
        assert heave["zeta_at_natural_frequency"] == pytest.approx(3.0e5 / (2 * 1.5e7 * 0.5),
                                                                   rel=1e-11)
    pitch = constant["pitch"]
    omega = math.sqrt(2.4e9 / 9.5e9)
    assert pitch["natural_frequency_rad_s"] == pytest.approx(omega, rel=1e-10)
    assert pitch["zeta_at_natural_frequency"] == pytest.approx(2.0e8 / (2 * 9.5e9 * omega),
                                                               rel=1e-10)
    # omega^2 (7e9 + 3e9 - 1e9 omega) = 2.4e9: the one root inside 0.2-0.8 rad/s.
    roots = np.roots([-1.0e9, 1.0e10, 0.0, -2.4e9])
    root = [r.real for r in roots if abs(r.imag) < 1e-9 and 0.2 < r.real < 0.8]
    assert len(root) == 1
    pitch = dependent["pitch"]
    assert pitch["natural_frequency_rad_s"] == pytest.approx(root[0], rel=1e-9)
    mass = 1.0e10 - 1.0e9 * root[0]
    assert pitch["effective_mass_at_resonance"] == pytest.approx(mass, rel=1e-9)
    assert pitch["zeta_at_natural_frequency"] == pytest.approx(2.0e8 / (2 * mass * root[0]),
                                                               rel=1e-9)


def test_lis_transform_returns_frame_for_every_flag(committed):
    rows = committed["lis_transform"]
    assert [r["returns_frame"] for r in rows] == [True] * 4
    for row in rows:
        assert row["heave_vel"] == ([0.6, 0.5] if row["velocity_flag"] else None)
        assert row["heave_acc"] == ([0.3, 1.0] if row["acceleration_flag"] else None)


def test_report_has_ten_sections_and_no_nonfinite_values(committed):
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    for number in range(1, 11):
        assert f'<h2 id="s{number}">{number}.' in page
    assert 'id="changes-panel"' in page

    def walk(value):
        if isinstance(value, float):
            assert math.isfinite(value)
        elif isinstance(value, dict):
            for item in value.values():
                walk(item)
        elif isinstance(value, list):
            for item in value:
                walk(item)

    walk(committed)
