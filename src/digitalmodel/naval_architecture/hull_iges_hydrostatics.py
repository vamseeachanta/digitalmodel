"""
ABOUTME: Holtrop-Mennen hull inputs (waterplane area, bulb area and height,
immersed transom area) integrated from an IGES hull of rational B-spline
surfaces (entity 128), with stated-value cross-checks (issue 7715).

Method
------
Each patch is evaluated on a uniform (u, v) grid and split into triangles.
The integrals below are taken over the wetted part of the half-hull surface
(triangles clipped at the still-water plane ``z = T``), with the normal of
every patch turned to point out of the hull. The closure is stated, not
assumed from a solid: the wetted surface, the still-water plane and the
centre plane ``y = 0`` bound the half-volume. The centre plane has
``n_x = n_z = 0`` and the still-water plane has ``T - z = 0``, so neither
adds to the integrals used here:

* displaced half-volume ``V/2 = -sum (T - z) n_z dS``;
* waterplane half-area ``Awp/2 = -sum n_z dS``;
* transverse section half-area at ``x = xs`` (hull forward of ``xs``,
  ``x`` positive aft) ``A(xs)/2 = -sum n_x dS`` and its first moment
  ``-sum z n_x dS``;
* immersed transom area: the transverse projection ``sum |n_x| dS`` of the
  wetted part of the patch the caller names as the transom.

The patch is clipped at the plane exactly; the error is that of the
triangulated surface, which the caller bounds by repeating the run at a
finer grid (``grid``). This module reads geometry only. It establishes
neither towing-tank resistance nor the stern-shape coefficient Cstern.
"""

from __future__ import annotations

from dataclasses import dataclass
from pathlib import Path
from typing import Dict, List, Sequence

import numpy as np


@dataclass(frozen=True)
class BSplinePatch:
    """One IGES entity 128 rational B-spline surface."""

    degree_u: int
    degree_v: int
    knots_u: np.ndarray
    knots_v: np.ndarray
    weights: np.ndarray  # shape (n_v, n_u)
    points: np.ndarray  # shape (n_v, n_u, 3)
    u_range: tuple
    v_range: tuple


def read_iges_bspline_surfaces(path) -> List[BSplinePatch]:
    """Entity 128 surfaces of a fixed-format IGES file, in file order."""
    lines = Path(path).read_text(encoding="latin-1").splitlines()
    d_lines = [ln for ln in lines if ln[72:73] == "D"]
    p_lines = [ln for ln in lines if ln[72:73] == "P"]
    if len(d_lines) % 2:
        raise ValueError("directory section has an odd number of lines")
    patches = []
    for i in range(0, len(d_lines), 2):
        etype = int(d_lines[i][0:8])
        if etype != 128:
            continue
        ptr = int(d_lines[i][8:16])
        count = int(d_lines[i + 1][24:32])
        text = "".join(ln[:64] for ln in p_lines[ptr - 1:ptr - 1 + count])
        fields = text.strip().rstrip(";").split(",")
        if int(fields[0]) != 128:
            raise ValueError(f"parameter record at P{ptr} is not entity 128")
        v = [float(f.replace("D", "E")) for f in fields[1:] if f.strip()]
        k1, k2, m1, m2 = (int(x) for x in v[:4])
        n1, n2 = k1 + 1, k2 + 1
        j = 9
        s = np.array(v[j:j + n1 + m1 + 1])
        j += n1 + m1 + 1
        t = np.array(v[j:j + n2 + m2 + 1])
        j += n2 + m2 + 1
        w = np.array(v[j:j + n1 * n2]).reshape(n2, n1)
        j += n1 * n2
        c = np.array(v[j:j + 3 * n1 * n2]).reshape(n2, n1, 3)
        j += 3 * n1 * n2
        u0, u1, v0, v1 = v[j:j + 4]
        patches.append(BSplinePatch(m1, m2, s, t, w, c, (u0, u1), (v0, v1)))
    if not patches:
        raise ValueError("no entity 128 surface in the file")
    return patches


def _basis(knots: np.ndarray, degree: int, params: np.ndarray) -> np.ndarray:
    """Cox-de Boor basis matrix, shape (len(params), n_ctrl)."""
    n = len(knots) - degree - 1
    params = np.asarray(params, dtype=float)
    last = knots[n]  # end of the valid range
    b = np.zeros((len(params), len(knots) - 1))
    for i in range(len(knots) - 1):
        lo, hi = knots[i], knots[i + 1]
        b[:, i] = (params >= lo) & (params < hi)
    # the end parameter belongs to the last non-empty span
    at_end = params >= last
    if np.any(at_end):
        span = max(i for i in range(len(knots) - 1) if knots[i] < knots[i + 1] <= last)
        b[at_end, :] = 0.0
        b[at_end, span] = 1.0
    for p in range(1, degree + 1):
        nb = np.zeros((len(params), len(knots) - 1 - p))
        for i in range(len(knots) - 1 - p):
            d1 = knots[i + p] - knots[i]
            d2 = knots[i + p + 1] - knots[i + 1]
            if d1 > 0:
                nb[:, i] += (params - knots[i]) / d1 * b[:, i]
            if d2 > 0:
                nb[:, i] += (knots[i + p + 1] - params) / d2 * b[:, i + 1]
        b = nb
    return b[:, :n]


def evaluate_grid(patch: BSplinePatch, n_u: int, n_v: int) -> np.ndarray:
    """Surface points on a uniform parameter grid, shape (n_v, n_u, 3)."""
    us = np.linspace(*patch.u_range, n_u)
    vs = np.linspace(*patch.v_range, n_v)
    bu = _basis(patch.knots_u, patch.degree_u, us)  # (n_u, cu)
    bv = _basis(patch.knots_v, patch.degree_v, vs)  # (n_v, cv)
    w = patch.weights
    num = np.einsum("au,bv,vuk->bak", bu, bv, patch.points * w[..., None])
    den = np.einsum("au,bv,vu->ba", bu, bv, w)
    return num / den[..., None]


def triangulate(grid: np.ndarray) -> np.ndarray:
    """Triangles (n, 3, 3) of a point grid, two per cell."""
    a = grid[:-1, :-1]
    b = grid[:-1, 1:]
    c = grid[1:, 1:]
    d = grid[1:, :-1]
    t1 = np.stack([a, b, c], axis=-2).reshape(-1, 3, 3)
    t2 = np.stack([a, c, d], axis=-2).reshape(-1, 3, 3)
    tri = np.concatenate([t1, t2])
    area2 = np.linalg.norm(np.cross(tri[:, 1] - tri[:, 0], tri[:, 2] - tri[:, 0]), axis=1)
    return tri[area2 > 0]


def _clip(tri: np.ndarray, axis: int, limit: float) -> List[np.ndarray]:
    """Parts of the triangles with coordinate ``axis`` <= limit, as polygons
    fanned back into triangles (orientation kept)."""
    val = tri[:, :, axis] - limit
    inside = np.all(val <= 0, axis=1)
    outside = np.all(val > 0, axis=1)
    out = [tri[inside]]
    extra = []
    for t, f in zip(tri[~inside & ~outside], val[~inside & ~outside]):
        poly = []
        for k in range(3):
            p, q = t[k], t[(k + 1) % 3]
            fp, fq = f[k], f[(k + 1) % 3]
            if fp <= 0:
                poly.append(p)
            if (fp <= 0) != (fq <= 0):
                s = fp / (fp - fq)
                r = p + s * (q - p)
                r[axis] = limit
                poly.append(r)
        for k in range(1, len(poly) - 1):
            extra.append([poly[0], poly[k], poly[k + 1]])
    if extra:
        out.append(np.array(extra))
    return [o for o in out if len(o)]


def _clip_all(tri: np.ndarray, axis: int, limit: float) -> np.ndarray:
    parts = _clip(tri, axis, limit)
    return np.concatenate(parts) if parts else np.zeros((0, 3, 3))


def clip_half_space(tri: np.ndarray, axis: int, limit: float, keep: str = "below") -> np.ndarray:
    """Parts of the triangles on one side of the plane ``coord[axis] = limit``
    (``keep`` is ``"below"`` or ``"above"``), cut at the plane exactly."""
    if keep == "below":
        return _clip_all(tri, axis, limit)
    if keep != "above":
        raise ValueError("keep must be 'below' or 'above'")
    flip = tri.copy()
    flip[:, :, axis] *= -1.0
    out = _clip_all(flip, axis, -limit)
    out[:, :, axis] *= -1.0
    return out


def _vector_area(tri: np.ndarray) -> np.ndarray:
    """Normal times area of each triangle (n, 3)."""
    return 0.5 * np.cross(tri[:, 1] - tri[:, 0], tri[:, 2] - tri[:, 0])


def oriented_patch_triangles(patch: BSplinePatch, grid: int, outward: Sequence[float]) -> np.ndarray:
    """Triangles of a patch with normals turned so that their area-weighted
    mean points along ``outward`` (a direction out of the hull)."""
    tri = triangulate(evaluate_grid(patch, grid, grid))
    if np.dot(_vector_area(tri).sum(axis=0), outward) < 0:
        tri = tri[:, ::-1]
    return tri


def hydrostatics(triangles: Dict[str, np.ndarray], draft_z: float, section_x: Sequence[float],
                 transom: str = "transom") -> Dict[str, float]:
    """Full-hull (both sides) integrals at the still-water plane ``z = draft_z``.

    ``triangles`` maps patch names to outward-oriented triangles of the
    half-hull (``y >= 0``). ``section_x`` lists stations for transverse
    section area and centroid height.
    """
    allt = np.concatenate(list(triangles.values()))
    wet = _clip_all(allt, 2, draft_z)
    va = _vector_area(wet)
    cz = wet[:, :, 2].mean(axis=1)
    out = {
        "volume": 2.0 * float(-np.sum((draft_z - cz) * va[:, 2])),
        "waterplane_area": 2.0 * float(-np.sum(va[:, 2])),
        "wetted_surface": 2.0 * float(np.sum(np.linalg.norm(va, axis=1))),
    }
    # Triangle averages of barycentric products are 1/6 on the diagonal
    # and 1/12 off it. Integrate x * depth, including their covariance.
    x = wet[:, :, 0]
    depth = draft_z - wet[:, :, 2]
    xd = (x.sum(axis=1) * depth.sum(axis=1) + (x * depth).sum(axis=1)) / 12
    out["lcb_x"] = float(-2 * np.dot(xd, va[:, 2]) / out["volume"])
    for xs in section_x:
        fwd = _clip_all(wet, 0, xs)
        if len(wet) and xs == wet[:, :, 0].max():
            # Leave out the closing face at the last station.
            fwd = fwd[~np.all(fwd[:, :, 0] == xs, axis=1)]
        fva = _vector_area(fwd)
        area = 2.0 * float(-np.sum(fva[:, 0]))
        moment = 2.0 * float(-np.sum(fwd[:, :, 2].mean(axis=1) * fva[:, 0]))
        out[f"section_area@{xs:.6f}"] = area
        out[f"section_zc@{xs:.6f}"] = moment / area if area else float("nan")
    if transom in triangles:
        tw = _clip_all(triangles[transom], 2, draft_z)
        out["transom_area"] = 2.0 * float(np.sum(np.abs(_vector_area(tw)[:, 0])))
    return out


def waterline_extent(triangles: Dict[str, np.ndarray], draft_z: float) -> Dict[str, float]:
    """Forward and aft ends and the largest half-breadth of the waterline,
    from the triangle edges that cross ``z = draft_z``."""
    allt = np.concatenate(list(triangles.values()))
    pts = []
    for k in range(3):
        p, q = allt[:, k], allt[:, (k + 1) % 3]
        fp, fq = p[:, 2] - draft_z, q[:, 2] - draft_z
        pts.append(p[fp == 0])
        cross = ((fp < 0) & (fq > 0)) | ((fq < 0) & (fp > 0))
        s = fp[cross] / (fp[cross] - fq[cross])
        pts.append(p[cross] + s[:, None] * (q[cross] - p[cross]))
    pts = np.concatenate(pts)
    if not len(pts):
        raise ValueError("waterline does not intersect the hull")
    return {"x_fwd": float(pts[:, 0].min()), "x_aft": float(pts[:, 0].max()),
            "half_breadth_max": float(pts[:, 1].max())}


def transverse_section(triangles: Dict[str, np.ndarray], x: float, draft_z: float) -> Dict[str, float]:
    """Full-hull area below ``z = draft_z`` of the cut of the hull by the
    plane at ``x``, and the height of its centroid.

    The cut is taken from the outward-oriented triangles, so every segment
    runs the same way round the section. The region is closed by the
    centre plane (``y = 0``) and the still-water line (``z = draft_z``);
    neither adds to ``area = sum y dz`` or ``moment = sum y z dz``.
    """
    allt = clip_half_space(np.concatenate(list(triangles.values())), 2, draft_z, "below")
    if not len(allt):
        return {"area": 0.0, "zc": float("nan")}
    f = allt[:, :, 0] - x
    # At the first station take the right-hand limit. Elsewhere take the left.
    if x == allt[:, :, 0].min():
        f = -f
    normal = _vector_area(allt)
    area = 0.0
    moment = 0.0
    for t, fv, n in zip(allt, f, normal):
        pts = []
        for k in range(3):
            p, q = t[k], t[(k + 1) % 3]
            fp, fq = fv[k], fv[(k + 1) % 3]
            if (fp < 0) != (fq < 0):
                s = fp / (fp - fq)
                pts.append(p + s * (q - p))
        if len(pts) != 2:
            continue
        p, q = pts
        # direction of travel round the section: n x e_x
        d = np.array([0.0, n[2], -n[1]])
        if np.dot(q - p, d) < 0:
            p, q = q, p
        y1, z1, y2, z2 = p[1], p[2], q[1], q[2]
        area += 0.5 * (y1 + y2) * (z2 - z1)
        moment += (z2 - z1) * (2 * y1 * z1 + y1 * z2 + y2 * z1 + 2 * y2 * z2) / 6.0
    if area == 0.0:
        return {"area": 0.0, "zc": float("nan")}
    return {"area": abs(2 * area), "zc": moment / area}
