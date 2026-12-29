# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Rebuild and independent value checks for the BEMRosetta module report (#3315).

Expected values come from hand arithmetic or numerical quadrature written here,
never from the builder. The causal pair is K(t) = exp(-0.3 t)(cos 0.6 t +
0.5 sin 0.6 t), quoted in the causality_checker module docstring.
"""
import hashlib
import importlib.util
import json
import math
from pathlib import Path

import numpy as np
import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_bemrosetta_module_report.py"
REPORT = ROOT / "docs/reports/modules/bemrosetta"
GENERATED = ("index.html", "results.json", "changes.json", "README.md")


def builder():
    spec = importlib.util.spec_from_file_location("bemrosetta_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


@pytest.fixture(scope="module")
def committed():
    return json.loads((REPORT / "results.json").read_text(encoding="utf-8"))


def retardation(t, a=0.3, b=0.6, c=0.5):
    return np.exp(-a * t) * (np.cos(b * t) + c * np.sin(b * t))


def quadrature_pair(w):
    """A(w) - A(inf) and B(w) by direct quadrature of K(t) (Ogilvie relations)."""
    from scipy.integrate import quad

    damping = quad(lambda t: retardation(t), 0, 200, weight="cos", wvar=w, limit=400)[0]
    k_sin = quad(lambda t: retardation(t), 0, 200, weight="sin", wvar=w, limit=400)[0]
    return -k_sin / w, damping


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


def test_builder_closed_form_matches_quadrature():
    w = np.array([0.1, 0.6, 1.3, 4.0])
    added, damping = builder().causal_pair(w)
    for i, wi in enumerate(w):
        a_q, b_q = quadrature_pair(wi)
        assert added[i] == pytest.approx(a_q, rel=1e-8, abs=1e-10)
        assert damping[i] == pytest.approx(b_q, rel=1e-8, abs=1e-10)


def test_kramers_kronig_transform_recovers_added_mass_on_fine_grid():
    """With A(inf) = 0 the transform alone must give A(w) at interior points."""
    from digitalmodel.hydrodynamics.bemrosetta.validators.causality_checker import (
        kramers_kronig_added_mass,
    )

    w = np.linspace(0.01, 20.0, 2000)
    added, damping = builder().causal_pair(w)
    residual = added[1:-1] - kramers_kronig_added_mass(w, damping)
    # Truncated tails and linear B between samples: 0.2 % of the A(w) range.
    assert np.max(np.abs(residual)) < 2e-3 * np.ptp(added)


def test_causality_indicator_matches_module_documentation(committed):
    fine, short = committed["kramers_kronig"]
    assert (fine["w_min"], fine["w_max"], fine["n"]) == (0.05, 5.0, 100)
    assert (short["w_min"], short["w_max"], short["n"]) == (0.3, 1.5, 13)
    # The docstring quotes 0.007 and 0.15 to the digits shown.
    assert round(fine["indicator"], 3) == 0.007
    assert round(short["indicator"], 2) == 0.15
    assert fine["exceeds_tolerance"] is False and short["exceeds_tolerance"] is True
    assert committed["inputs"]["kk_tolerance"] == 0.10


def test_open_box_area_against_hand_value(committed):
    length, beam, draft = 4.0, 2.0, 1.0
    hand = length * beam + 2 * draft * (length + beam)  # bottom + two sides + two ends
    assert hand == 20.0 and committed["box_hand_area_m2"] == hand
    outward, inward = committed["mesh"]
    for row in (outward, inward):
        assert (row["n_panels"], row["n_vertices"]) == (5, 8)
        assert row["total_area_m2"] == pytest.approx(hand, rel=1e-12)
        assert row["rewritten_area_m2"] == pytest.approx(hand, rel=1e-12)
        assert row["aspect_ratio_max"] == pytest.approx(length / draft, rel=1e-12)
    assert outward["consistent_normals"] is True and outward["quality_score"] == 100.0
    # Score rule in mesh_handler: minus 20 for inconsistent normals, nothing else.
    assert inward["consistent_normals"] is False and inward["quality_score"] == 80.0


def test_gdf_symmetry_labels_name_the_mirrored_axes(committed):
    """AQ-20 in #4979: ISX is the plane x = 0 and ISY is y = 0 (WAMIT v7.4, 6.1)."""
    rows = {row["flags"]: row["reader_label"] for row in committed["gdf_symmetry"]}
    assert rows == {"1 0": "x", "0 1": "y", "1 1": "xy"}


def test_coefficient_validator_block_threshold(committed):
    threshold = 0.01 * 2.0e6  # tolerance x largest |entry| of translation block
    low, high = committed["validator_tolerance"]
    assert low["threshold_kg"] == high["threshold_kg"] == threshold
    assert low["heave_added_mass_kg"] > -threshold and low["valid"] is True
    assert high["heave_added_mass_kg"] < -threshold and high["valid"] is False


def test_damping_counterexample_has_negative_eigenvalue(committed):
    psd = committed["damping_definiteness"]
    # Eigenvalues of [[1, 2], [2, 1]] are 1 +/- 2.
    assert psd["min_eigenvalue"] == -1.0
    assert psd["valid"] is True and psd["errors"] == []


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


def test_symmetry_uses_reduced_surfaces(committed):
    # WAMIT 7.4 section 6.1. Full wetted area 4*2 + 2*(4+2)*1 = 20.
    assert [row["supplied_area_m2"] for row in committed["gdf_symmetry"]] == [10, 10, 5]


def test_inward_open_surface_fails_validation(tmp_path):
    from digitalmodel.hydrodynamics.bemrosetta import GDFHandler

    module = builder()
    path = tmp_path / "open.gdf"
    path.write_text(module.gdf_text([face[::-1] for face in module.box_faces()[:-1]]))
    handler = GDFHandler()
    quality = handler.validate_mesh(handler.read(path))
    assert not quality.has_consistent_normals
    assert not quality.is_valid and quality.errors


@pytest.mark.parametrize("width", [12, 6, 4])
def test_panel_coordinates_across_records(tmp_path, width):
    from digitalmodel.hydrodynamics.bemrosetta import GDFHandler

    path = tmp_path / "box.gdf"
    lines = builder().gdf_text(builder().box_faces()).splitlines()
    values = " ".join(lines[4:]).split()
    rows = [" ".join(values[i:i+width]) for i in range(0, len(values), width)]
    path.write_text("\n".join(lines[:4] + rows))
    mesh = GDFHandler().read(path)
    assert mesh.n_panels == 5 and mesh.total_area == pytest.approx(20)


def test_gdf_ignores_text_only_after_panel_read(tmp_path):
    from digitalmodel.hydrodynamics.bemrosetta import GDFHandler
    from digitalmodel.hydrodynamics.bemrosetta.core.exceptions import MeshError

    path = tmp_path / "box.gdf"
    lines = builder().gdf_text(builder().box_faces()).splitlines()
    for i in range(7, len(lines), 4):
        lines[i] += " ! panel"
    path.write_text("\n".join(lines))
    assert GDFHandler().read(path).total_area == pytest.approx(20)
    for bad in ("! early", "NaN", "1j", "True", "1_0"):
        lines[4] = "0 0 " + bad
        path.write_text("\n".join(lines))
        with pytest.raises(MeshError, match="line 5"):
            GDFHandler().read(path)


def test_gdf_panels_require_separate_records(tmp_path):
    from digitalmodel.hydrodynamics.bemrosetta import GDFHandler
    from digitalmodel.hydrodynamics.bemrosetta.core.exceptions import MeshError

    path = tmp_path / "joined.gdf"
    lines = builder().gdf_text(builder().box_faces()).splitlines()
    lines[4:12] = [" ".join(lines[4:12])]
    path.write_text("\n".join(lines))
    with pytest.raises(MeshError, match="declares 5 panels"):
        GDFHandler().read(path)
