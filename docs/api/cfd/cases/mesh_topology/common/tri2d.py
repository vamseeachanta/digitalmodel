"""Unstructured 2-D triangle meshes, their median duals, and a one-layer
OpenFOAM polyMesh writer.

Why this exists: on the study host gmsh is not installed, cfMesh ``tetMesh``
builds tetrahedra by splitting octree cubes (front-face triangles a quarter of
the requested size, 2.6 M tets for a 1 x 1 x 0.1 slab at h = 0.025), and
``polyDualMesh`` on a one-layer prism mesh does not return a valid 2-D mesh
(non-planar dual cells across the empty direction). The 2-D analogues of the
tetrahedral and polyhedral topologies are therefore built here:

* triangles by the distmesh force-equilibrium method (Persson and Strang,
  "A simple mesh generator in MATLAB", SIAM Review 46(2), 2004), with
  Delaunay connectivity from matplotlib (qhull);
* polygons as the median dual of that triangulation: each cell surrounds one
  triangle vertex and joins the triangle centroids and edge midpoints around
  it, the same construction ``polyDualMesh`` applies to a tet mesh in 3-D.

Each 2-D cell is extruded one layer in z; front and back faces form the
``frontAndBack`` empty patch.
"""

from __future__ import annotations

from pathlib import Path
from typing import Callable

import numpy as np
from matplotlib.tri import Triangulation

HEADER = """FoamFile
{{
    version     2.0;
    format      ascii;
    class       {cls};
    note        "{note}";
    location    "constant/polyMesh";
    object      {obj};
}}
"""


# --------------------------------------------------------------------------- #
# distmesh for a rectangle
# --------------------------------------------------------------------------- #


def size_function(h: float, boxes, grading: float = 0.3) -> Callable[[np.ndarray], np.ndarray]:
    """Target edge length: h/2 inside any box, growing at ``grading`` per unit
    distance outside, capped at h."""
    boxes = np.asarray(boxes, float).reshape(-1, 4)

    def fh(p: np.ndarray) -> np.ndarray:
        if len(boxes) == 0:
            return np.full(len(p), h)
        d = np.full(len(p), np.inf)
        for x0, y0, x1, y1 in boxes:
            dx = np.maximum(np.maximum(x0 - p[:, 0], p[:, 0] - x1), 0.0)
            dy = np.maximum(np.maximum(y0 - p[:, 1], p[:, 1] - y1), 0.0)
            d = np.minimum(d, np.hypot(dx, dy))
        return np.minimum(h, 0.5 * h + grading * d)

    return fh


def distmesh_rectangle(width: float, height: float, fh, h0: float, seed: int = 1,
                       max_iter: int = 600, dptol: float = 1e-3):
    """Triangulate [0, W] x [0, H]; returns points (N, 2) and CCW triangles (M, 3)."""
    rng = np.random.default_rng(seed)
    geps = 1e-3 * h0
    deltat, fscale, ttol = 0.2, 1.2, 0.1

    def fd(p):
        return -np.minimum(np.minimum(np.minimum(p[:, 1], height - p[:, 1]), p[:, 0]), width - p[:, 0])

    # equilateral starting grid at the smallest size, thinned by (h_min / h)^2
    xs = np.arange(0.0, width + 1e-12, h0)
    ys = np.arange(0.0, height + 1e-12, h0 * np.sqrt(3) / 2)
    X, Y = np.meshgrid(xs, ys)
    X[1::2, :] += h0 / 2
    p = np.column_stack([X.ravel(), Y.ravel()])
    p = p[fd(p) < geps]
    r0 = 1.0 / fh(p) ** 2
    p = p[rng.random(len(p)) < r0 / r0.max()]
    pfix = np.array([[0, 0], [width, 0], [width, height], [0, height]], float)
    # fixed points on the edges at the local size keep the boundary resolved
    edge_pts = [pfix]
    for a, b in ((pfix[0], pfix[1]), (pfix[1], pfix[2]), (pfix[2], pfix[3]), (pfix[3], pfix[0])):
        s, pts = 0.0, []
        length = np.linalg.norm(b - a)
        t = (b - a) / length
        while True:
            s += fh((a + s * t)[None, :])[0]
            if s > length - 0.5 * fh((a + s * t)[None, :])[0]:
                break
            pts.append(a + s * t)
        if pts:
            edge_pts.append(np.array(pts))
    pfix = np.vstack(edge_pts)
    nfix = len(pfix)
    keep = np.ones(len(p), bool)
    for q in pfix:
        keep &= np.hypot(*(p - q).T) > 0.5 * h0
    p = np.vstack([pfix, p[keep & (fd(p) < -0.25 * h0)]])

    pold = np.full_like(p, np.inf)
    t = None
    for _ in range(max_iter):
        if np.max(np.hypot(*(p - pold).T)) / h0 > ttol:
            pold = p.copy()
            tri = Triangulation(p[:, 0], p[:, 1]).triangles
            c = p[tri].mean(axis=1)
            t = tri[fd(c) < -geps]
            bars = np.sort(np.vstack([t[:, [0, 1]], t[:, [1, 2]], t[:, [2, 0]]]), axis=1)
            bars = np.unique(bars, axis=0)
        barvec = p[bars[:, 0]] - p[bars[:, 1]]
        L = np.hypot(*barvec.T)
        hbars = fh(0.5 * (p[bars[:, 0]] + p[bars[:, 1]]))
        L0 = hbars * fscale * np.sqrt(np.sum(L ** 2) / np.sum(hbars ** 2))
        F = np.maximum(L0 - L, 0.0)
        Fvec = (F / L)[:, None] * barvec
        Ftot = np.zeros_like(p)
        np.add.at(Ftot, bars[:, 0], Fvec)
        np.add.at(Ftot, bars[:, 1], -Fvec)
        Ftot[:nfix] = 0.0
        p = p + deltat * Ftot
        # project escaped points back onto the rectangle
        p[:, 0] = np.clip(p[:, 0], 0.0, width)
        p[:, 1] = np.clip(p[:, 1], 0.0, height)
        d = fd(p)
        inner = d < -geps
        if np.max(np.hypot(*(deltat * Ftot[inner]).T), initial=0.0) / h0 < dptol:
            break
    tri = Triangulation(p[:, 0], p[:, 1]).triangles
    c = p[tri].mean(axis=1)
    t = tri[fd(c) < -geps]
    # drop slivers along straight edges (three boundary points)
    area = 0.5 * ((p[t[:, 1], 0] - p[t[:, 0], 0]) * (p[t[:, 2], 1] - p[t[:, 0], 1])
                  - (p[t[:, 2], 0] - p[t[:, 0], 0]) * (p[t[:, 1], 1] - p[t[:, 0], 1]))
    t = t[np.abs(area) > 1e-6 * h0 ** 2]
    area = area[np.abs(area) > 1e-6 * h0 ** 2]
    t[area < 0] = t[area < 0][:, [0, 2, 1]]
    used = np.unique(t)
    remap = -np.ones(len(p), int)
    remap[used] = np.arange(len(used))
    return p[used], remap[t]


# --------------------------------------------------------------------------- #
# median dual
# --------------------------------------------------------------------------- #


def median_dual(p: np.ndarray, t: np.ndarray, width: float, height: float):
    """Polygon cells around every triangle vertex. Returns (points, cells) where
    cells are CCW index loops into the new points."""
    n = len(p)
    edges = {}
    for k, tri in enumerate(t):
        for i in range(3):
            a, b = int(tri[i]), int(tri[(i + 1) % 3])
            edges.setdefault((min(a, b), max(a, b)), []).append(k)
    eid = {e: i for i, e in enumerate(edges)}
    mids = np.array([0.5 * (p[a] + p[b]) for a, b in edges])
    cents = p[t].mean(axis=1)
    # new point numbering: [vertices (only boundary ones used), midpoints, centroids]
    off_m, off_c = n, n + len(mids)
    pts = np.vstack([p, mids, cents])

    vert_tris = [[] for _ in range(n)]
    for k, tri in enumerate(t):
        for v in tri:
            vert_tris[int(v)].append(k)
    boundary_edges = {e for e, ks in edges.items() if len(ks) == 1}
    on_bnd = np.zeros(n, bool)
    for a, b in boundary_edges:
        on_bnd[a] = on_bnd[b] = True

    cells = []
    for v in range(n):
        tris = vert_tris[v]
        if not tris:
            continue
        # walk the fan of triangles around v in CCW order
        nxt = {}
        for k in tris:
            tri = list(t[k])
            i = tri.index(v)
            a, b = int(tri[(i + 1) % 3]), int(tri[(i + 2) % 3])  # CCW: v -> a -> b
            nxt[a] = (k, b)
        if on_bnd[v]:
            # start at the neighbour whose edge with v is a boundary edge and
            # that is not the target of any triangle (the fan's first spoke)
            targets = {b for _, b in nxt.values()}
            start = next(a for a in nxt if a not in targets)
        else:
            start = next(iter(nxt))
        loop = []
        if on_bnd[v]:
            loop.append(v)
        a = start
        for _ in range(len(nxt)):
            k, b = nxt[a]
            loop.append(off_m + eid[(min(v, a), max(v, a))])
            loop.append(off_c + k)
            a = b
            if a == start:
                break
        if on_bnd[v]:
            loop.append(off_m + eid[(min(v, a), max(v, a))])
        cells.append(loop)

    used = sorted({i for c in cells for i in c})
    remap = {old: new for new, old in enumerate(used)}
    return pts[used], [[remap[i] for i in c] for c in cells]


# --------------------------------------------------------------------------- #
# polyMesh writer
# --------------------------------------------------------------------------- #


def write_polymesh(mesh_dir: Path, p: np.ndarray, cells: list[list[int]], depth: float,
                   width: float, height: float, patches: dict[str, tuple[str, str]]) -> dict:
    """Extrude CCW 2-D cells one layer and write points/faces/owner/neighbour/boundary.

    ``patches`` maps side (left/right/bottom/top) to (name, type)."""
    mesh_dir = Path(mesh_dir)
    mesh_dir.mkdir(parents=True, exist_ok=True)
    n = len(p)
    edge_cells: dict[tuple[int, int], list[tuple[int, int, int]]] = {}
    for c, loop in enumerate(cells):
        for i in range(len(loop)):
            a, b = loop[i], loop[(i + 1) % len(loop)]
            edge_cells.setdefault((min(a, b), max(a, b)), []).append((c, a, b))

    internal, bnd = [], {s: [] for s in ("left", "right", "bottom", "top")}
    tol = 1e-9 * max(width, height)
    for (lo, hi), owners in edge_cells.items():
        if len(owners) == 2:
            (c0, a0, b0), (c1, a1, b1) = sorted(owners)
            internal.append((c0, c1, (a0, b0, b0 + n, a0 + n)))
        elif len(owners) == 1:
            c0, a0, b0 = owners[0]
            m = 0.5 * (p[a0] + p[b0])
            if abs(m[0]) < tol:
                side = "left"
            elif abs(m[0] - width) < tol:
                side = "right"
            elif abs(m[1]) < tol:
                side = "bottom"
            elif abs(m[1] - height) < tol:
                side = "top"
            else:
                raise ValueError(f"boundary edge {lo}-{hi} at {m} is not on the rectangle")
            bnd[side].append((c0, (a0, b0, b0 + n, a0 + n)))
        else:
            raise ValueError(f"edge {lo}-{hi} shared by {len(owners)} cells")
    internal.sort(key=lambda r: (r[0], r[1]))
    faces, owner, neigh = [], [], []
    for c0, c1, f in internal:
        faces.append(f)
        owner.append(c0)
        neigh.append(c1)
    patch_rows = []
    for side in ("left", "right", "bottom", "top"):
        start = len(faces)
        for c0, f in sorted(bnd[side]):
            faces.append(f)
            owner.append(c0)
        name, ptype = patches[side]
        patch_rows.append((name, ptype, len(faces) - start, start))
    start = len(faces)
    for c, loop in enumerate(cells):
        faces.append(tuple(reversed(loop)))            # z = 0, normal -z
        owner.append(c)
        faces.append(tuple(i + n for i in loop))       # z = depth, normal +z
        owner.append(c)
    patch_rows.append(("frontAndBack", "empty", len(faces) - start, start))

    pts3 = np.vstack([np.column_stack([p, np.zeros(n)]), np.column_stack([p, np.full(n, depth)])])
    note = f"nPoints:{len(pts3)} nCells:{len(cells)} nFaces:{len(faces)} nInternalFaces:{len(internal)}"

    def hdr(cls, obj):
        return HEADER.format(cls=cls, note=note, obj=obj)

    (mesh_dir / "points").write_text(
        hdr("vectorField", "points") + f"{len(pts3)}\n(\n"
        + "\n".join(f"({x:.12g} {y:.12g} {z:.12g})" for x, y, z in pts3) + "\n)\n")
    (mesh_dir / "faces").write_text(
        hdr("faceList", "faces") + f"{len(faces)}\n(\n"
        + "\n".join(f"{len(f)}({' '.join(map(str, f))})" for f in faces) + "\n)\n")
    (mesh_dir / "owner").write_text(
        hdr("labelList", "owner") + f"{len(owner)}\n(\n" + "\n".join(map(str, owner)) + "\n)\n")
    (mesh_dir / "neighbour").write_text(
        hdr("labelList", "neighbour") + f"{len(neigh)}\n(\n" + "\n".join(map(str, neigh)) + "\n)\n")
    rows = []
    for name, ptype, nf, sf in patch_rows:
        extra = "    inGroups 1(wall);\n" if ptype == "wall" else ""
        rows.append(f"{name}\n{{\n    type {ptype};\n{extra}    nFaces {nf};\n    startFace {sf};\n}}")
    (mesh_dir / "boundary").write_text(
        HEADER.format(cls="polyBoundaryMesh", note="", obj="boundary")
        + f"{len(rows)}\n(\n" + "\n".join(rows) + "\n)\n")
    return {"cells": len(cells), "points": len(pts3), "faces": len(faces)}


def build(mesh_dir: Path, kind: str, width: float, height: float, h: float, boxes,
          patches: dict[str, tuple[str, str]], depth: float, seed: int = 1) -> dict:
    """kind 'tri' (triangular prisms) or 'dual' (median-dual polygonal prisms).

    Both are built from the same triangulation at edge length h (h/2 in the
    boxes), as a polyhedral mesh is converted from a tet mesh of the same
    size; the dual therefore has fewer, larger cells (one per vertex)."""
    fh = size_function(h, boxes)
    h0 = 0.5 * h if len(boxes) else h
    p, t = distmesh_rectangle(width, height, fh, h0, seed=seed)
    if kind == "tri":
        cells = [list(map(int, tri)) for tri in t]
        return write_polymesh(mesh_dir, p, cells, depth, width, height, patches)
    if kind == "dual":
        q, cells = median_dual(p, t, width, height)
        return write_polymesh(mesh_dir, q, cells, depth, width, height, patches)
    raise ValueError(kind)
