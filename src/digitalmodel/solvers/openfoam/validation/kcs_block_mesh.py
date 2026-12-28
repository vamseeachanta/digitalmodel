"""Graded blockMesh grid with a fitted, logically Cartesian KCS cutout.

Use the single half-domain block's native ordering (x fastest). Remove whole
solid cells. Move the remaining boundary nodes toward the workshop surface
without changing the connectivity or introducing hanging nodes.
"""

from pathlib import Path

import numpy as np
from scipy.ndimage import gaussian_filter
from scipy.spatial import cKDTree

from digitalmodel.naval_architecture import kcs_geometry as geometry

from . import ship_resistance as ship

NX, NY, NZ = 80, 21, 32

BLOCK = """
vertices
(
    (-26 -19 -16) (16 -19 -16) (16 0 -16) (-26 0 -16)
    (-26 -19 4)   (16 -19 4)   (16 0 4)   (-26 0 4)
);
blocks
(
    hex (0 1 2 3 4 5 6 7) (80 21 32)
    simpleGrading
    (
        ((25.7 11 0.015) (6.65 60 1) (9.65 9 35))
        ((18.4 11 0.012) (0.6 10 1))
        ((15.764 12 0.012) (0.48 8 1) (0.18 3 1) (3.576 9 20))
    )
);
boundary
(
    atmosphere { type patch; faces ((4 5 6 7)); }
    inlet { type patch; faces ((1 2 6 5)); }
    outlet { type patch; faces ((0 4 7 3)); }
    bottom { type symmetryPlane; faces ((0 3 2 1)); }
    side { type symmetryPlane; faces ((0 1 5 4)); }
    midPlane { type symmetryPlane; faces ((3 7 6 2)); }
    hull { type wall; faces (); }
);
"""


def configure(case: Path, config: ship.ShipResistanceConfig):
    if config.lpp != geometry.KCS_MODEL_LPP:
        raise ValueError("Block mesh is calibrated only for the small KCS")
    path = case / "system/blockMeshDict"
    path.write_text(
        path.read_text().split("scale   1;")[0]
        + f"scale {config.hull_scale};\n"
        + BLOCK
    )


def solid_cells(grid, triangles):
    """Parity of ray crossings from the outer side in +y at each Cartesian cell centre."""
    centres = (grid[1:, 1:, 1:] + grid[:-1, :-1, :-1]) / 2
    x = centres[0, 0, :, 0]
    z = centres[:, 0, 0, 2]
    inside = np.zeros(centres.shape[:-1], dtype=bool)
    for t in triangles:
        if t[:, 1].min() >= 0:
            continue
        i = np.flatnonzero((x >= t[:, 0].min()) & (x <= t[:, 0].max()))
        if not i.size:
            continue
        k = np.flatnonzero((z >= t[:, 2].min()) & (z <= t[:, 2].max()))
        if not k.size:
            continue
        u, v = t[1:] - t[0]
        det = u[0] * v[2] - u[2] * v[0]
        if abs(det) < 1e-15:
            continue
        for a in i:
            for c in k:
                dx, dz = x[a] - t[0, 0], z[c] - t[0, 2]
                r, s = (dx * v[2] - dz * v[0]) / det, (dz * u[0] - dx * u[2]) / det
                if min(r, s, 1 - r - s) >= 0:
                    inside[c, :, a] ^= (
                        centres[c, :, a, 1] >= t[0, 1] + r * u[1] + s * v[1]
                    )
    return inside


def shell(inside):
    """Outward quad winding. The mirror supplies the other half at y=0."""
    labels = np.arange((NX + 1) * (NY + 1) * (NZ + 1)).reshape(NZ + 1, NY + 1, NX + 1)
    faces = []
    for axis, offsets in enumerate(
        ((1, NX + 1), ((NY + 1) * (NX + 1), 1), (NX + 1, (NY + 1) * (NX + 1)))
    ):
        diff = np.diff(inside.astype(int), axis=axis)
        start = np.nonzero(diff)
        ijk = list(start)
        ijk[axis] = ijk[axis] + 1
        base = labels[tuple(ijk)]
        a, b = offsets
        face = np.stack([base, base + a, base + a + b, base + b], axis=1)
        face[diff[start] > 0] = face[diff[start] > 0, ::-1]
        faces.append(face)
    return np.concatenate(faces)


def fit(grid, faces, triangles):
    """Relax staircase corners, project to local facet planes, diffuse into fluid."""
    nodes, indices = np.unique(faces.ravel(), return_inverse=True)
    indices = indices.reshape(-1, 4)
    pts = grid.reshape(-1, 3)[nodes]
    symmetry = np.isclose(pts[:, 1], 0)
    count = np.bincount(indices.ravel())[:, None]
    tree = cKDTree(triangles.mean(axis=1))
    moved = pts.copy()
    for _ in range(5):
        mean = np.zeros_like(pts)
        for n in (-1, 1):
            np.add.at(mean, indices, moved[np.roll(indices, n, axis=1)])
        moved = 0.55 * moved + 0.45 * mean / (2 * count)
        moved[symmetry, 1] = 0
        nearest = triangles[tree.query(moved)[1]]
        normal = np.cross(nearest[:, 1] - nearest[:, 0], nearest[:, 2] - nearest[:, 0])
        normal /= np.linalg.norm(normal, axis=1)[:, None]
        moved += (
            0.7 * normal * np.sum((nearest[:, 0] - moved) * normal, axis=1)[:, None]
        )
        moved[symmetry, 1] = 0
    # Limit motion to less than half the local pitch to avoid folding the centreplane.
    moved = pts + np.clip(moved - pts, [-0.048, -0.030, -0.030], [0.048, 0.030, 0.030])
    delta = np.zeros_like(grid)
    for _ in range(6):
        delta.reshape(-1, 3)[nodes] = moved - pts
        delta = gaussian_filter(delta, (0.72, 0.72, 0.72, 0))
        delta[:, -1, :, 1] = 0
    delta.reshape(-1, 3)[nodes] = moved - pts
    return grid + delta


def prepare():
    mesh = Path("constant/polyMesh")
    path = mesh / "points"
    header, raw = path.read_bytes().split(b"\n(", 1)
    if b"LSB;label=32;scalar=64" not in header or b"binary" not in header:
        raise ValueError("Requires v2606 binary 64-bit points")
    if int(header.splitlines()[-1]) != (NX + 1) * (NY + 1) * (NZ + 1):
        raise ValueError("Unexpected blockMesh dimensions")
    grid = np.frombuffer(
        raw, dtype="<f8", count=(NX + 1) * (NY + 1) * (NZ + 1) * 3
    ).reshape(NZ + 1, NY + 1, NX + 1, 3)
    if not all(np.all(np.diff(grid[..., n], axis=2 - n) > 0) for n in range(3)):
        raise ValueError("Unexpected blockMesh point ordering")
    ref = geometry.build_kcs_model_surface()
    place = ship.hull_placement(ship.ShipResistanceConfig())
    triangles = geometry.transform_surface(
        ref.triangles, mirror_x=True, translate=place["translate"]
    )
    triangles = np.asarray(triangles)
    solid = solid_cells(grid, triangles)
    faces = shell(solid)
    fitted = fit(grid, faces, triangles)
    quads = fitted.reshape(-1, 3)[faces]
    tris = quads[:, [[0, 1, 2], [2, 3, 0]]].reshape(-1, 3, 3).tolist()
    # Both missing caps have zero vertical flux (mirror plane and waterline).
    area = 2 * geometry.wetted_surface_area(tris, place["waterline_z"])
    volume = 2 * geometry.enclosed_volume(tris, place["waterline_z"])
    print("area_m2", area, "displacement_m3", volume, "cells", (~solid).sum())
    if (
        abs(area / ref.wetted_surface - 1) > 0.05
        or abs(volume / ref.displaced_volume - 1) > 0.05
    ):
        raise ValueError("Structured cutout misses the 5% geometry gate")
    path.write_bytes(header + b"\n(" + fitted.tobytes() + raw[grid.nbytes :])
    (mesh / "sets").mkdir(exist_ok=True)
    ids = np.flatnonzero(~solid)
    (mesh / "sets/water").write_text(
        "FoamFile { version 2.0; format ascii; class cellSet; object water; }\n"
        + f"{len(ids)}\n(\n"
        + "\n".join(map(str, ids))
        + "\n)\n"
    )


if __name__ == "__main__":
    prepare()
