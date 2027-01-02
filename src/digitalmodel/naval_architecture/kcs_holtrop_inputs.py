"""
ABOUTME: Holtrop-Mennen hull inputs for KCS derived from the committed workshop
surface grid (issue 7715): waterline length, CWP, CM, LCB, bulb area ABT and
its centre height hB, and the immersed transom area AT.

Every value is integrated from the tessellated surface built by
``kcs_geometry.build_kcs_surface`` at full scale (Lpp 230 m), with the design
waterline at Z = 0. The integrators are exact for the triangulation:

* sections and the waterplane are cut from the closed, consistently oriented
  surface and integrated by the shoelace formula about a point on the
  waterline, so the waterline closing edge contributes nothing;
* displaced volume and its longitudinal centre use the divergence theorem with
  the field (0, 0, x (z - z0)), which vanishes on the waterline plane.

The stern-shape coefficient Cstern (H82 p. 166) is a judgement of section
shape, not a quantity the grid defines, so it is reported as not established
and left to the caller.

Definitions follow J. Holtrop and G.G.J. Mennen, An approximate power
prediction method, International Shipbuilding Progress 29 (335), 1982,
pp. 166-168. LCB is positive forward from the waterline midpoint as a
percentage of the waterline length (p. 166). ABT is the bulb section area
where the still-water surface meets the stem (p. 167). Its centre is hB
above the keel line (p. 168).
"""

from __future__ import annotations

from typing import Dict, Iterable, List, Optional, Sequence, Tuple

from digitalmodel.common import validate as v
from digitalmodel.naval_architecture import kcs_geometry as kg
from digitalmodel.naval_architecture._checks import finite

Vec3 = Tuple[float, float, float]
Tri = Tuple[Vec3, Vec3, Vec3]

#: KCS full-scale length between perpendiculars (m), Tokyo 2015 particulars.
KCS_LPP_M = kg.KCS_FULL_SCALE["lpp"]


def _normal(tri: Tri) -> Vec3:
    a, b, c = tri
    u = (b[0] - a[0], b[1] - a[1], b[2] - a[2])
    v = (c[0] - a[0], c[1] - a[1], c[2] - a[2])
    return (u[1] * v[2] - u[2] * v[1], u[2] * v[0] - u[0] * v[2],
            u[0] * v[1] - u[1] * v[0])


def _cut(tri: Tri, axis: int, value: float) -> Optional[Tuple[Vec3, Vec3]]:
    """The segment where a triangle crosses the plane coordinate[axis] = value.

    Vertices are classed half-open (below: < value), so a vertex lying exactly
    on the plane is counted once across its neighbouring triangles.
    """
    pts: List[Vec3] = []
    for i in range(3):
        a, b = tri[i], tri[(i + 1) % 3]
        if (a[axis] < value) != (b[axis] < value):
            t = (value - a[axis]) / (b[axis] - a[axis])
            pts.append(tuple(a[k] + t * (b[k] - a[k]) for k in range(3)))
    if len(pts) != 2:
        return None
    return pts[0], pts[1]


def _below(tris: Iterable[Tri], z0: float) -> List[Tri]:
    finite(waterline_z=z0)
    out: List[Tri] = []
    for tri in tris:
        out.extend(kg._clip_polygon_below(tri, z0))
    return out


def section(tris: Sequence[Tri], x: float, waterline_z: float = 0.0) -> Dict:
    """Area [m^2] and centroid height [m] of the immersed section at ``x``.

    ``tris`` contains finite real XYZ coordinates in metres, shape (N, 3, 3),
    for a closed, consistently oriented surface. Either winding is valid.
    ``x`` and ``waterline_z`` are finite real coordinates in metres. An empty
    mesh or a station with no immersed area gives zero area and no centroid.
    At a flat immersed end the section is the limit from inside the hull,
    even when a dry overhang touches the waterline.
    """
    x = v.finite("x", x)
    waterline_z = v.finite("waterline_z", waterline_z)
    faces = v.finite_values("tris", tris)
    if faces.shape == (0,):
        return {"x_m": x, "area_m2": 0.0, "centroid_z_m": None}
    if faces.ndim != 3 or faces.shape[1:] != (3, 3):
        raise ValueError("tris must have shape (N, 3, 3)")

    # A face that only touches the waterline can project past the first
    # immersed station. Keep faces with at least one vertex strictly below it.
    xs = faces[:, :, 0]
    reaches = (xs.min(axis=1) <= x) & (x <= xs.max(axis=1))
    immersed = (faces[:, :, 2] < waterline_z).any(axis=1)
    wet = _below(faces[reaches & immersed].tolist(), waterline_z)
    first = all(p[0] >= x for tri in wet for p in tri)
    area2 = 0.0
    moment6 = 0.0
    for tri in wet:
        if first:
            # The inward limit consists of side edges on the plane. Exclude
            # point contacts and coplanar end-cap triangles.
            edge = [p for p in tri if p[0] == x]
            if len(edge) != 2:
                continue
            p, q = edge
        else:
            seg = _cut(tri, 0, x)
            if seg is None:
                continue
            p, q = seg
        n = _normal(tri)
        # In-plane direction of the cut, e_x cross n, in (y, z): (-nz, ny).
        if (q[1] - p[1]) * -n[2] + (q[2] - p[2]) * n[1] < 0:
            p, q = q, p
        y1, z1 = p[1], p[2] - waterline_z
        y2, z2 = q[1], q[2] - waterline_z
        cross = y1 * z2 - y2 * z1
        area2 += cross
        moment6 += (z1 + z2) * cross
    area = 0.5 * area2
    if area == 0.0:
        return {"x_m": x, "area_m2": 0.0, "centroid_z_m": None}
    return {"x_m": x, "area_m2": abs(area),
            "centroid_z_m": waterline_z + (moment6 / 6.0) / area}


def waterplane(tris: Sequence[Tri], waterline_z: float = 0.0) -> Dict:
    """Waterplane area [m^2], waterline length and beam [m], and X extent."""
    area2 = 0.0
    finite(waterline_z=waterline_z)
    xs: List[float] = []
    ys: List[float] = []
    for tri in tris:
        seg = _cut(tri, 2, waterline_z)
        if seg is None:
            continue
        n = _normal(tri)
        p, q = seg
        # In-plane direction e_z cross n, in (x, y): (-ny, nx).
        if (q[0] - p[0]) * -n[1] + (q[1] - p[1]) * n[0] < 0:
            p, q = q, p
        area2 += p[0] * q[1] - q[0] * p[1]
        xs += [p[0], q[0]]
        ys += [p[1], q[1]]
    if not xs:
        raise ValueError(f"surface does not cross the waterline Z = {waterline_z}")
    return {"area_m2": abs(0.5 * area2), "length_m": max(xs) - min(xs),
            "beam_m": max(ys) - min(ys), "x_min_m": min(xs), "x_max_m": max(xs)}


def volume_and_lcb(tris: Sequence[Tri], waterline_z: float = 0.0) -> Dict:
    """Displaced volume [m^3] and the X of its centre [m], divergence theorem."""
    vol = 0.0
    mom = 0.0
    for tri in _below(tris, waterline_z):
        nz = _normal(tri)[2]
        xs = [p[0] for p in tri]
        ws = [p[2] - waterline_z for p in tri]
        vol += 0.5 * nz * sum(ws) / 3.0
        mom += 0.5 * nz / 12.0 * (sum(x * w for x, w in zip(xs, ws)) + sum(xs) * sum(ws))
    if vol == 0.0:
        raise ValueError("no volume below the waterline")
    return {"volume_m3": abs(vol), "centroid_x_m": mom / vol}


def kcs_holtrop_inputs() -> Dict:
    """KCS full-scale inputs for ``hull_resistance_holtrop``, from the grid.

    Returns ``hull_inputs`` (keyword arguments of the tool except Cstern and
    the appendages), ``derived`` diagnostics and ``not_established`` items.
    Takes no arguments. The committed grid is at even keel at the design
    waterline, so TF = T.
    """
    grid = kg.workshop_grid_dir()
    surf = kg.build_kcs_surface(grid / "kcs_bow2.dat", grid / "kcs_stn2.dat",
                                scale=KCS_LPP_M)
    draft = -surf.check.bounds["z"][0]
    wp = waterplane(surf.triangles)
    lwl, beam = wp["length_m"], wp["beam_m"]
    vol = volume_and_lcb(surf.triangles)
    # Reuse the numeric array across all four station cuts.
    tris = v.finite_values("tris", surf.triangles)
    mid = section(tris, 0.0)
    x_stem = wp["x_min_m"]
    bulb = section(tris, x_stem)
    bulb_fp = section(tris, -0.5 * KCS_LPP_M)
    transom = section(tris, kg.KCS_TRANSOM_X * KCS_LPP_M - 1e-9)
    x_mid_wl = 0.5 * (wp["x_min_m"] + wp["x_max_m"])
    lcb_pct = (x_mid_wl - vol["centroid_x_m"]) / lwl * 100.0  # X runs aft
    keel_z = -draft
    hull_inputs = {
        "length_waterline_m": lwl,
        "beam_m": beam,
        "draft_m": draft,
        "draft_forward_m": draft,
        "displacement_volume_m3": vol["volume_m3"],
        "midship_coefficient": mid["area_m2"] / (beam * draft),
        "waterplane_coefficient": wp["area_m2"] / (lwl * beam),
        "lcb_percent_lwl_forward": lcb_pct,
        "bulb_transverse_area_m2": bulb["area_m2"],
        "bulb_centre_height_m": bulb["centroid_z_m"] - keel_z,
        "transom_area_m2": transom["area_m2"],
    }
    return {
        "hull_inputs": hull_inputs,
        "derived": {
            "waterplane_area_m2": wp["area_m2"],
            "midship_section_area_m2": mid["area_m2"],
            "stem_waterline_x_m": x_stem,
            "waterline_midpoint_x_m": x_mid_wl,
            "bulb_area_at_fp_m2": bulb_fp["area_m2"],
            "lcb_x_m": vol["centroid_x_m"],
            "block_coefficient_lpp": vol["volume_m3"] / (KCS_LPP_M * beam * draft),
        },
        "not_established": {
            "stern_shape_cstern": (
                "Cstern (H82 p. 166) depends on afterbody section shape. "
                "The grid does not define it, so the caller supplies it."
            ),
        },
        "basis": (
            "KCS workshop surface grid kcs_bow2.dat/kcs_stn2.dat at Lpp 230 m, "
            "design waterline Z = 0, even keel. X is positive aft from the Lpp "
            "midpoint (midships). Holtrop LCB is positive forward from the Lwl "
            "midpoint in percent of Lwl. CWP uses Lwl and waterline beam."
        ),
    }
