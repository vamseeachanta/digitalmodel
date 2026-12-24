"""C3D20 solid mesh of the 90 degree elbow benchmark (#6444)."""

import datetime
import itertools
import math
import shutil
import subprocess

import numpy as np
import pytest

from digitalmodel.fea.mesh_machine.components.elbow_solid import elbow_solid_mesh
from digitalmodel.solvers.calculix import INPWriter

R, r, t, L = 300.0, 100.0, 10.0, 250.0
SIGNS = np.array(
    [(-1, -1, -1), (1, -1, -1), (1, 1, -1), (-1, 1, -1),
     (-1, -1, 1), (1, -1, 1), (1, 1, 1), (-1, 1, 1)]
)


def _radius_from_centreline(p):
    x, y, z = p
    if y < 0:
        return math.hypot(x - R, z)
    if x < 0:
        return math.hypot(y - R, z)
    return math.hypot(math.hypot(x, y) - R, z)


def _jacobians(corners):
    """Trilinear Jacobian determinants at the 2 x 2 x 2 Gauss points."""
    g = 1 / math.sqrt(3)
    dets = []
    for xi in itertools.product((-g, g), repeat=3):
        d = np.empty((3, 8))
        for k in range(3):
            others = [q for q in range(3) if q != k]
            d[k] = SIGNS[:, k] / 8 * np.prod(1 + SIGNS[:, others] * np.array(xi)[others], axis=1)
        dets.append(np.linalg.det(d @ corners))
    return np.array(dets)


def _corner_volume(mesh):
    return sum(_jacobians(mesh.nodes[e[:8]]).sum() for e in mesh.elements)


def test_counts_and_shared_nodes():
    mesh = elbow_solid_mesh(
        R, r, t, circumferential=8, along_bend=4, through_thickness=2,
        tangent_length=L, along_tangent=2,
    )
    rows, nc, nl = 4 + 2 * 2, 8, 2
    assert mesh.elements.shape == (rows * nc * nl, 20)
    # Even rows: full rings on corner layers, corner nodes on mid layers;
    # odd rows: corner-angle nodes on corner layers only.
    expected = (rows + 1) * ((nl + 1) * 2 * nc + nl * nc) + rows * (nl + 1) * nc
    assert len(mesh.nodes) == expected
    assert set(mesh.elements.ravel()) == set(range(len(mesh.nodes)))
    assert len(np.unique(np.round(mesh.nodes, 9), axis=0)) == len(mesh.nodes)


def test_nodes_lie_on_the_wall_layers():
    mesh = elbow_solid_mesh(R, r, t, through_thickness=2, tangent_length=L, along_tangent=2)
    radii = np.array([_radius_from_centreline(p) for p in mesh.nodes])
    layers = r - t / 2 + np.arange(5) * t / 4
    assert np.allclose(np.abs(radii[:, None] - layers).min(axis=1), 0, atol=1e-9)


def test_every_jacobian_positive():
    mesh = elbow_solid_mesh(
        R, r, t, circumferential=8, along_bend=4, tangent_length=L, along_tangent=1
    )
    for e in mesh.elements:
        assert (_jacobians(mesh.nodes[e[:8]]) > 0).all()


def test_midside_nodes_sit_on_their_edges():
    # C3D20 edge table (1-based node numbers 9 to 20 sit on these corner pairs).
    edges = [(1, 2), (2, 3), (3, 4), (4, 1), (5, 6), (6, 7), (7, 8), (8, 5),
             (1, 5), (2, 6), (3, 7), (4, 8)]
    mesh = elbow_solid_mesh(R, r, t, circumferential=16, along_bend=8)
    for e in mesh.elements:
        p = mesh.nodes[e]
        for k, (a, b) in enumerate(edges, 8):
            chord = np.linalg.norm(p[a - 1] - p[b - 1])
            gap = np.linalg.norm(p[k] - (p[a - 1] + p[b - 1]) / 2)
            assert gap < 0.05 * chord  # arc sag only, far below a wrong node


def test_volume_converges_to_pappus():
    # Annulus area 2 pi r t; bend path R pi/2 (Pappus) plus two tangents L.
    exact = 2 * math.pi * r * t * (R * math.pi / 2 + 2 * L)
    kw = {"tangent_length": L, "along_tangent": 2, "through_thickness": 1}
    coarse = _corner_volume(elbow_solid_mesh(R, r, t, circumferential=8, along_bend=4, **kw))
    fine = _corner_volume(elbow_solid_mesh(R, r, t, circumferential=32, along_bend=16, **kw))
    assert abs(fine - exact) < abs(coarse - exact)
    assert fine == pytest.approx(exact, rel=0.01)


def test_faces_and_mid_bend_ring():
    mesh = elbow_solid_mesh(R, r, t, circumferential=8, tangent_length=L, along_tangent=2)
    assert np.allclose(mesh.nodes[mesh.start_face][:, 1], -L)
    assert np.allclose(mesh.nodes[mesh.end_face][:, 0], -L)
    assert len(mesh.start_face) == len(mesh.end_face) == 3 * 16 + 2 * 8
    mid = mesh.nodes[mesh.mid_bend_outer]
    assert np.allclose(np.arctan2(mid[:, 1], mid[:, 0]), math.pi / 4)
    assert np.hypot(*mid[0, :2]) == pytest.approx(R + r + t / 2)  # extrados
    assert np.hypot(*mid[8, :2]) == pytest.approx(R - r - t / 2)  # intrados


def test_numpy_numbers_accepted():
    mesh = elbow_solid_mesh(
        np.float32(R), np.int32(100), np.float64(t),
        circumferential=np.int32(8), along_bend=np.int64(4), through_thickness=np.int16(1),
    )
    assert mesh.elements.shape == (32, 20)


@pytest.mark.skipif(shutil.which("ccx") is None, reason="CalculiX not installed")
def test_calculix_solves_the_mesh(tmp_path):
    mesh = elbow_solid_mesh(R, r, t, circumferential=8, along_bend=4, through_thickness=1)
    writer = INPWriter(mesh.nodes, {"Hexahedron 20": {"connectivity": mesh.elements}})
    writer.add_material("STEEL", 207000.0, 0.3)
    writer.add_solid_section("EALL", "STEEL")
    text = writer.write(tmp_path / "mesh.inp").read_text()
    assert "TYPE=C3D20" in text.upper().replace(" ", "")
    nodes = "\n".join(
        f"{i},{x:.12g},{y:.12g},{z:.12g}" for i, (x, y, z) in enumerate(mesh.nodes, 1)
    )
    elements = "\n".join(
        f"{k}," + ",".join(str(n + 1) for n in e[:15]) + ",\n" + ",".join(str(n + 1) for n in e[15:])
        for k, e in enumerate(mesh.elements, 1)
    )
    deck = "\n".join([
        "*NODE", nodes, "*ELEMENT,TYPE=C3D20,ELSET=EALL", elements,
        "*NSET,NSET=START", "\n".join(str(n + 1) for n in mesh.start_face),
        "*MATERIAL,NAME=STEEL", "*ELASTIC", "207000.,0.3",
        "*SOLID SECTION,ELSET=EALL,MATERIAL=STEEL",
        "*BOUNDARY", "START,1,3",
        "*STEP", "*STATIC", "*CLOAD", f"{mesh.end_face[0] + 1},3,1000.",
        "*NODE PRINT,NSET=NALL", "U", "*END STEP",
    ]).replace("*NODE\n", "*NODE,NSET=NALL\n", 1)
    (tmp_path / "elbow.inp").write_text(deck + "\n")
    run = subprocess.run(
        ["ccx", "elbow"], cwd=tmp_path, capture_output=True, text=True, timeout=120
    )
    log = run.stdout + run.stderr
    assert run.returncode == 0 and "jacobian" not in log.lower(), log[-2000:]
    assert "displacements" in (tmp_path / "elbow.dat").read_text()


BAD_REALS = [
    True, np.bool_(True), float("nan"), float("inf"), None, "10", 1 + 2j,
    datetime.timedelta(1), datetime.datetime(2026, 1, 1), np.ma.masked,
    np.timedelta64(1, "s"), -1.0, 0.0,
]


@pytest.mark.parametrize("bad", BAD_REALS)
@pytest.mark.parametrize("name", ["bend_radius", "pipe_radius", "thickness"])
def test_reals_refused(name, bad):
    args = {"bend_radius": R, "pipe_radius": r, "thickness": t, name: bad}
    with pytest.raises((TypeError, ValueError)):
        elbow_solid_mesh(args["bend_radius"], args["pipe_radius"], args["thickness"])


@pytest.mark.parametrize("bad", [b for b in BAD_REALS if b != 0.0])
def test_tangent_length_refused(bad):
    with pytest.raises((TypeError, ValueError)):
        elbow_solid_mesh(R, r, t, tangent_length=bad, along_tangent=2)


@pytest.mark.parametrize(
    "kwargs",
    [
        {"through_thickness": 0},
        {"through_thickness": True},
        {"through_thickness": np.bool_(True)},
        {"through_thickness": 2.0},
        {"through_thickness": None},
        {"through_thickness": "2"},
        {"through_thickness": np.nan},
        {"circumferential": 7},
        {"along_bend": 3},
        {"tangent_length": L},
        {"along_tangent": 2},
    ],
)
def test_counts_refused(kwargs):
    with pytest.raises((TypeError, ValueError)):
        elbow_solid_mesh(R, r, t, **kwargs)


def test_wall_must_fit():
    with pytest.raises(ValueError, match="twice"):
        elbow_solid_mesh(R, r, 2 * r)
    with pytest.raises(ValueError, match="bend_radius"):
        elbow_solid_mesh(105.0, 100.0, 10.0)  # 100 + 5 is not below 105
