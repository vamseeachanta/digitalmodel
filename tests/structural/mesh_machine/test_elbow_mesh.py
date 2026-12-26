"""S8R shell mesh of the 90 degree elbow benchmark (#6444)."""

import datetime
import math

import numpy as np
import pytest

from digitalmodel.fea.mesh_machine.components.elbow import elbow_mesh
from digitalmodel.solvers.calculix import INPWriter

R, r, L = 300.0, 100.0, 250.0


def _distance_to_centreline(p):
    x, y, z = p
    if y < 0:  # first tangent, along +y at x = R
        return math.hypot(x - R, z)
    if x < 0:  # second tangent, along -x at y = R
        return math.hypot(y - R, z)
    return math.hypot(math.hypot(x, y) - R, z)


def _corner_area(mesh):
    total = 0.0
    for e in mesh.elements:
        a, b, c, d = mesh.nodes[e[:4]]
        total += 0.5 * np.linalg.norm(np.cross(c - a, d - b))
    return total


def test_counts_and_shared_nodes():
    mesh = elbow_mesh(
        R, r, circumferential=8, along_bend=4, tangent_length=L, along_tangent=2
    )
    rows = 4 + 2 * 2
    assert mesh.elements.shape == (rows * 8, 8)
    assert len(mesh.nodes) == (rows + 1) * 16 + rows * 8
    assert set(mesh.elements.ravel()) == set(range(len(mesh.nodes)))
    assert len(np.unique(np.round(mesh.nodes, 9), axis=0)) == len(mesh.nodes)


@pytest.mark.parametrize("length, rows", [(0.0, 0), (L, 3)])
def test_every_node_on_the_mid_surface(length, rows):
    mesh = elbow_mesh(R, r, tangent_length=length, along_tangent=rows)
    distances = [_distance_to_centreline(p) for p in mesh.nodes]
    assert np.allclose(distances, r, rtol=0, atol=1e-9)


def test_normals_point_outward():
    mesh = elbow_mesh(R, r, tangent_length=L, along_tangent=2)
    for e in mesh.elements:
        a, b, c, d = mesh.nodes[e[:4]]
        normal = np.cross(c - a, d - b)
        centroid = (a + b + c + d) / 4
        x, y, z = centroid
        if y < 0:
            axis = np.array([R, y, 0.0])
        elif x < 0:
            axis = np.array([x, R, 0.0])
        else:
            axis = np.array([x, y, 0.0]) * R / math.hypot(x, y)
        assert normal @ (centroid - axis) > 0


def test_area_converges_to_pappus():
    # Bend: 2 pi r * R pi/2 (Pappus); each tangent adds 2 pi r L.
    exact = 2 * math.pi * r * (R * math.pi / 2 + 2 * L)
    coarse = _corner_area(
        elbow_mesh(
            R, r, circumferential=8, along_bend=4, tangent_length=L, along_tangent=2
        )
    )
    fine = _corner_area(
        elbow_mesh(
            R, r, circumferential=32, along_bend=16, tangent_length=L, along_tangent=2
        )
    )
    assert abs(fine - exact) < abs(coarse - exact)
    assert fine == pytest.approx(exact, rel=0.01)


def test_rings_sit_at_the_ends_and_mid_bend():
    mesh = elbow_mesh(R, r, circumferential=8, tangent_length=L, along_tangent=2)
    start, end, mid = (
        mesh.nodes[ring]
        for ring in (mesh.start_ring, mesh.end_ring, mesh.mid_bend_ring)
    )
    assert np.allclose(start[:, 1], -L) and np.allclose(end[:, 0], -L)
    assert np.allclose(start[0], [R + r, -L, 0]) and np.allclose(
        start[8], [R - r, -L, 0]
    )
    angle = np.arctan2(mid[:, 1], mid[:, 0])
    assert np.allclose(angle, math.pi / 4)
    radius = np.hypot(mid[:, 0], mid[:, 1])
    assert radius[0] == pytest.approx(R + r)  # extrados
    assert radius[8] == pytest.approx(R - r)  # intrados
    assert mid[4, 2] == pytest.approx(r)  # +z flank


def test_numpy_integers_and_floats_accepted():
    mesh = elbow_mesh(
        np.float32(R),
        np.int32(100),
        circumferential=np.int32(8),
        along_bend=np.int64(4),
    )
    assert mesh.elements.shape == (32, 8)


def test_deck_writes(tmp_path):
    mesh = elbow_mesh(R, r, circumferential=8, along_bend=4)
    writer = INPWriter(mesh.nodes, {"Quadrilateral 8": {"connectivity": mesh.elements}})
    writer.add_material("STEEL", 207000.0, 0.3)
    writer.add_shell_section("ESHELL_S8R", "STEEL", 10.0)
    writer.add_node_set("START", mesh.start_ring)
    text = writer.write(tmp_path / "elbow.inp").read_text()
    assert "TYPE=S8R" in text.upper().replace(" ", "")


BAD_REALS = [
    True,
    np.bool_(True),
    float("nan"),
    float("inf"),
    None,
    "300",
    1 + 2j,
    datetime.timedelta(1),
    datetime.datetime(2026, 1, 1),
    np.ma.masked,
    np.timedelta64(1, "s"),
    -1.0,
    0.0,
]


@pytest.mark.parametrize("bad", BAD_REALS)
@pytest.mark.parametrize("name", ["bend_radius", "pipe_radius"])
def test_radii_refused(name, bad):
    args = {"bend_radius": R, "pipe_radius": r, name: bad}
    with pytest.raises((TypeError, ValueError)):
        elbow_mesh(args["bend_radius"], args["pipe_radius"])


@pytest.mark.parametrize("bad", [b for b in BAD_REALS if b != 0.0])
def test_tangent_length_refused(bad):
    with pytest.raises((TypeError, ValueError)):
        elbow_mesh(R, r, tangent_length=bad, along_tangent=2)


@pytest.mark.parametrize(
    "bad",
    [
        True,
        np.bool_(True),
        8.0,
        None,
        "8",
        np.nan,
        np.ma.masked,
        1 + 0j,
        datetime.timedelta(1),
        7,
        2,
        -8,
    ],
)
def test_circumferential_refused(bad):
    with pytest.raises((TypeError, ValueError)):
        elbow_mesh(R, r, circumferential=bad)


@pytest.mark.parametrize(
    "kwargs",
    [
        {"along_bend": 3},
        {"along_bend": 0},
        {"along_bend": np.bool_(True)},
        {"along_tangent": True},
        {"along_tangent": -1},
        {"along_tangent": 2.0},
        {"tangent_length": L},
        {"along_tangent": 2},
    ],
)
def test_counts_refused(kwargs):
    with pytest.raises((TypeError, ValueError)):
        elbow_mesh(R, r, **kwargs)


def test_pipe_radius_must_be_below_bend_radius():
    with pytest.raises(ValueError, match="below"):
        elbow_mesh(100.0, 100.0)
