"""Offline checks for the CFDMESH1 mesh topology study (no OpenFOAM needed).

Covers the in-house triangle and median-dual mesher and polyMesh writer, the
sloshing and cavity post-processing helpers, the GCI reduction, and the
committed study results.
"""

import importlib.util
import json
import math
import sys
from pathlib import Path

import numpy as np
import pytest

ROOT = Path(__file__).resolve().parents[2]
STUDY = ROOT / "docs/api/cfd/cases/mesh_topology"
sys.path.insert(0, str(STUDY / "common"))

import foam  # noqa: E402
import meshgen  # noqa: E402
import tri2d  # noqa: E402


def _load(name: str, path: Path):
    spec = importlib.util.spec_from_file_location(name, path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


@pytest.fixture(scope="module")
def cavity():
    return _load("mesh_topology_cavity", STUDY / "cavity/case.py")


@pytest.fixture(scope="module")
def sloshing():
    return _load("mesh_topology_sloshing", STUDY / "sloshing/case.py")


@pytest.fixture(scope="module")
def report():
    return _load("mesh_topology_report", STUDY / "report.py")


def _poly_area(p):
    x, y = p[:, 0], p[:, 1]
    return 0.5 * np.sum(x * np.roll(y, -1) - np.roll(x, -1) * y)


@pytest.fixture(scope="module")
def triangulation():
    fh = tri2d.size_function(0.1, [(0.0, 0.0, 1.0, 0.2)])
    return tri2d.distmesh_rectangle(1.0, 1.0, fh, 0.05, seed=3)


def test_triangles_tile_the_rectangle_with_good_angles(triangulation):
    p, t = triangulation
    areas = np.array([_poly_area(p[tri]) for tri in t])
    assert np.all(areas > 0), "triangles must be counter-clockwise"
    assert areas.sum() == pytest.approx(1.0, rel=1e-9)
    angles = []
    for tri in t:
        for i in range(3):
            a, b, c = p[tri[i]], p[tri[(i + 1) % 3]], p[tri[(i + 2) % 3]]
            u, v = b - a, c - a
            angles.append(math.degrees(math.acos(np.dot(u, v) / np.linalg.norm(u) / np.linalg.norm(v))))
    assert min(angles) > 20.0


def test_triangles_are_finer_inside_the_refinement_box(triangulation):
    p, t = triangulation
    c = p[t].mean(axis=1)
    areas = np.array([_poly_area(p[tri]) for tri in t])
    inside = areas[c[:, 1] < 0.15].mean()
    outside = areas[c[:, 1] > 0.6].mean()
    assert 2.5 < outside / inside < 6.0  # size ratio 2 -> area ratio about 4


def test_median_dual_tiles_the_rectangle(triangulation):
    p, t = triangulation
    q, cells = tri2d.median_dual(p, t, 1.0, 1.0)
    areas = np.array([_poly_area(q[c]) for c in cells])
    assert np.all(areas > 0)
    assert areas.sum() == pytest.approx(1.0, rel=1e-9)
    assert len(cells) == len(p)  # one dual cell per triangle vertex


@pytest.mark.parametrize("kind", ["tri", "dual"])
def test_polymesh_writer_gives_closed_cells_and_ordered_faces(tmp_path, kind):
    patches = {"left": ("a", "wall"), "right": ("b", "wall"), "bottom": ("c", "wall"), "top": ("d", "patch")}
    info = tri2d.build(tmp_path / "polyMesh", kind, 1.0, 0.6, 0.1, [(0, 0.2, 1, 0.4)], patches, 0.01)
    mesh = tmp_path / "polyMesh"
    pts = foam.read_points(mesh / "points")
    faces = foam.read_faces(mesh / "faces")
    owner = foam.read_labels(mesh / "owner")
    neigh = foam.read_labels(mesh / "neighbour")
    bnd = foam.read_boundary(mesh / "boundary")
    assert len(faces) == len(owner) == info["faces"]
    assert sum(b["nFaces"] for b in bnd.values()) == len(faces) - len(neigh)
    assert bnd["frontAndBack"]["nFaces"] == 2 * info["cells"]
    # upper-triangular order of internal faces; two dual cells may share two
    # planar faces (centroid-midpoint-centroid kink), so keys may repeat
    assert np.all(owner[:len(neigh)] < neigh)
    keys = owner[:len(neigh)] * (info["cells"] + 1) + neigh
    assert np.all(np.diff(keys) >= 0)
    # each cell's outward face-area vectors sum to zero (closed cell)
    total = np.zeros((info["cells"], 3))
    for i, f in enumerate(faces):
        v = pts[f]
        a = 0.5 * sum(np.cross(v[k] - v[0], v[k + 1] - v[0]) for k in range(1, len(v) - 1))
        total[owner[i]] += a
        if i < len(neigh):
            total[neigh[i]] -= a
    assert np.abs(total).max() < 1e-12
    # boundary patches carry only faces on their side
    for name, side_x in (("a", 0.0), ("b", 1.0)):
        b = bnd[name]
        fx = [pts[f][:, 0].mean() for f in faces[b["startFace"]:b["startFace"] + b["nFaces"]]]
        assert np.allclose(fx, side_x)


def test_structured_divisions_refine_whole_rows():
    div = meshgen._divisions(0.0, 1.0, [(0.0, 0.1), (0.9, 1.0)], 0.05)
    assert [d[2] for d in div] == [4, 16, 4]
    assert sum(d[2] for d in div) == 24


def test_parabolic_peak_is_exact_for_a_parabola():
    x = np.linspace(0, 1, 11)
    y = -(x - 0.537) ** 2 + 2.0
    xp, yp = foam.parabolic_peak(x, y)
    assert xp == pytest.approx(0.537, abs=1e-12)
    assert yp == pytest.approx(2.0, abs=1e-12)


def test_cavity_properties_give_the_benchmark_rayleigh_number(cavity):
    ra = cavity.G * cavity.BETA * cavity.DT * cavity.L ** 3 / (cavity.NU * cavity.ALPHA)
    assert ra == pytest.approx(1.0e5, rel=1e-12)
    assert cavity.NU / cavity.ALPHA == pytest.approx(0.71)


def test_sloshing_reference_is_the_linear_tank_frequency(sloshing):
    ref = sloshing.reference()
    g, L, h = 9.80665, 1.0, 0.3
    f = math.sqrt(math.pi * g / L * math.tanh(math.pi * h / L)) / (2 * math.pi)
    assert ref["f1_hz"] == pytest.approx(f, rel=1e-6)


def test_sloshing_reducers_recover_a_synthetic_damped_mode(sloshing):
    f1, zeta = 0.7581, 0.004
    t = np.arange(0, 16, 0.01)
    w = 2 * math.pi * f1
    eta = 0.3 + 0.02 * np.exp(-zeta * w * t) * np.cos(w * math.sqrt(1 - zeta ** 2) * t)
    assert sloshing.zero_crossing_frequency(t, eta) == pytest.approx(f1 * math.sqrt(1 - zeta ** 2), rel=2e-4)
    d = sloshing.damping(t, eta, f1)
    assert d["damping_ratio"] == pytest.approx(zeta, rel=0.05)


def test_gci_reduction_recovers_second_order(report):
    rows = {}
    # Celik et al. (2008), eq. 2, two dimensions: h = (A / N)^(1/2). The 1 m x 1 m
    # cavity has A = 1 m^2, so h^2 = 1 / N exactly. Building f from 1/N, not from
    # report.h_rep, keeps the expected order independent of the code under test.
    for lv, cells in (("coarse", 900), ("medium", 2025), ("fine", 4556)):
        h2 = 1.0 / cells
        rows[("hex", lv)] = {
            "status": "completed", "mesh": {"cells": cells},
            "result": {"Nu_avg": 4.5 + 3.0 * h2, "u_max": 34.7 - 20 * h2, "v_max": 68.6 + 50 * h2},
        }
    assert report.h_rep("cavity", 900) == pytest.approx(1 / 30, rel=1e-12)
    g = report.gci_table("cavity", rows)["hex"]["Nu_avg"]
    assert g["status"] == "ok"
    assert g["p"] == pytest.approx(2.0, rel=1e-6)
    assert g["f_ext"] == pytest.approx(4.5, rel=1e-9)


def test_committed_results_meet_the_study_contract():
    """Every committed run is reduced, and every completed cavity run sits
    within 2 % of de Vahl Davis (1983) on Nu_avg, u_max and v_max."""
    files = sorted((STUDY / "results").glob("*/*_*.json"))
    if not files:
        pytest.skip("no committed results")
    for f in files:
        d = json.loads(f.read_text())
        assert d["mesh"]["cells"] > 0
        assert d["status"] in {"completed", "failed"}
        if d["case"] == "cavity" and d["status"] == "completed":
            for k in ("Nu_avg", "u_max", "v_max"):
                assert abs(d["result"][f"{k}_err_pct"]) < 2.0, (f.name, k)
