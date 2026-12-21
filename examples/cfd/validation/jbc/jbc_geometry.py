"""JBC hull: public NMRI IGES to a closed, scaled, attitude-set STL for snappyHexMesh.

Source: Tokyo 2015 CFD Workshop, JBC geometry ``JBC_IGES.zip`` (NMRI),
https://t2015.nmri.go.jp/file/Geometry_IGES_files/jbc/JBC_IGES.zip . The file
``jbc.igs`` is the bare hull (no ESD, rudder or propeller), model scale in mm,
origin at midship on the keel line, x forward, both sides, open at the deck.

The script:
  1. reads and sews the IGES faces (OpenCASCADE, the repo's ``cadquery-ocp``);
  2. closes the deck with a planar cap built from the free boundary;
  3. tessellates, converts mm to m and moves the origin to AP on the calm
     waterline (x forward, z up, AP at x = 0, FP at x = Lpp);
  4. applies sinkage and trim (rigid rotation about midship on the waterline);
  5. checks the surface is closed and manifold, and checks scale against the
     published hydrostatics (volume and wetted area at the design draft);
  6. writes ``hull.stl`` (ASCII, solid ``hull``) and ``geometry_check.json``.

The geometry is not redistributed: run this script against the downloaded zip.

    python jbc_geometry.py --zip JBC_IGES.zip --out <dir> \
        --sinkage-pct -0.086 --trim-pct -0.18

Any other hull: pass ``--igs`` for a closed or deck-open IGES/STEP and the
particulars with ``--lpp-m --draft-m --x-ap-mm``; the checks are reported, and
the volume/area references are optional.
"""

from __future__ import annotations

import argparse
import json
import math
import zipfile
from pathlib import Path

import numpy as np

# Published particulars, Tokyo 2015 JBC page (https://t2015.nmri.go.jp/jbc_gc.html).
JBC = {
    "lpp_full_m": 280.0,
    "draft_full_m": 16.5,
    "volume_full_m3": 178369.9,
    "wetted_area_full_m2": 19556.1,  # hull without ESD, bilge keel not included
    "lpp_model_m": 7.0,
    "x_ap_mm": -3500.0,
    "lcb_pct_fwd": 2.5475,  # LCB, %Lpp forward of midship
    "kg_full_m": 13.29,  # added to the JBC page after the workshop  # IGES x of AP (origin at midship); checked against the boss position
}


def _occ_read(path: Path):
    from OCP.IGESControl import IGESControl_Reader
    from OCP.STEPControl import STEPControl_Reader
    from OCP.IFSelect import IFSelect_RetDone

    reader = STEPControl_Reader() if path.suffix.lower() in (".stp", ".step") else IGESControl_Reader()
    if reader.ReadFile(str(path)) != IFSelect_RetDone:
        raise SystemExit(f"cannot read {path}")
    reader.TransferRoots()
    return reader.OneShape()


def closed_shape(path: Path, tol_mm: float = 0.1):
    """Sew the faces and cap the open deck; returns (shape, n_free_edges_before, cap_area_mm2)."""
    from OCP.BRepBuilderAPI import BRepBuilderAPI_MakeFace, BRepBuilderAPI_Sewing
    from OCP.ShapeAnalysis import ShapeAnalysis_FreeBounds
    from OCP.TopExp import TopExp_Explorer
    from OCP.TopAbs import TopAbs_WIRE
    from OCP.TopoDS import TopoDS
    from OCP.GProp import GProp_GProps
    from OCP.BRepGProp import BRepGProp

    raw = _occ_read(path)
    sew = BRepBuilderAPI_Sewing(tol_mm)
    sew.Add(raw)
    sew.Perform()
    shell = sew.SewedShape()
    n_free = sew.NbFreeEdges()
    caps = []
    if n_free:
        fb = ShapeAnalysis_FreeBounds(shell, tol_mm, False, False)
        exp = TopExp_Explorer(fb.GetClosedWires(), TopAbs_WIRE)
        while exp.More():
            wire = TopoDS.Wire_s(exp.Current())
            mk = BRepBuilderAPI_MakeFace(wire, True)
            if not mk.IsDone():  # B-spline boundary: fit the plane from the wire bounding box
                from OCP.Bnd import Bnd_Box
                from OCP.BRepBndLib import BRepBndLib
                from OCP.gp import gp_Pln, gp_Pnt, gp_Dir
                bb = Bnd_Box()
                BRepBndLib.Add_s(wire, bb)
                x0, y0, z0, x1, y1, z1 = bb.Get()
                if z1 - z0 > 10 * tol_mm:
                    raise SystemExit("free boundary is not a horizontal plane; cap it in CAD first")
                mk = BRepBuilderAPI_MakeFace(gp_Pln(gp_Pnt(0, 0, 0.5 * (z0 + z1)), gp_Dir(0, 0, 1)), wire, True)
            if not mk.IsDone():
                raise SystemExit("free boundary is not planar; cap it in CAD first")
            caps.append(mk.Face())
            exp.Next()
        sew2 = BRepBuilderAPI_Sewing(tol_mm)
        sew2.Add(shell)
        for c in caps:
            sew2.Add(c)
        sew2.Perform()
        if sew2.NbFreeEdges():
            raise SystemExit(f"{sew2.NbFreeEdges()} free edges remain after capping")
        shell = sew2.SewedShape()
    cap_area = 0.0
    for c in caps:
        g = GProp_GProps()
        BRepGProp.SurfaceProperties_s(c, g)
        cap_area += g.Mass()
    return shell, n_free, cap_area


def tessellate(shape, lin_defl_mm: float, ang_defl_rad: float, min_face_area: float = 0.0):
    """Triangles (n, 3, 3) in source units; faces below ``min_face_area`` (source units^2) are dropped.

    Default keeps every face: JBC's two boss-end faces (x = -3298 mm) report near-zero area from
    OCC but close the hull there. Returns (triangles, dropped face count).
    """
    from OCP.GProp import GProp_GProps
    from OCP.BRepGProp import BRepGProp
    from OCP.BRepMesh import BRepMesh_IncrementalMesh
    from OCP.TopExp import TopExp_Explorer
    from OCP.TopAbs import TopAbs_FACE, TopAbs_REVERSED
    from OCP.TopoDS import TopoDS
    from OCP.BRep import BRep_Tool
    from OCP.TopLoc import TopLoc_Location

    BRepMesh_IncrementalMesh(shape, lin_defl_mm, False, ang_defl_rad, True)
    tris = []
    dropped = 0
    exp = TopExp_Explorer(shape, TopAbs_FACE)
    while exp.More():
        face = TopoDS.Face_s(exp.Current())
        gp = GProp_GProps()
        BRepGProp.SurfaceProperties_s(face, gp)
        if gp.Mass() < min_face_area:
            dropped += 1
            exp.Next()
            continue
        loc = TopLoc_Location()
        tri = BRep_Tool.Triangulation_s(face, loc)
        if tri is not None:
            trsf = loc.Transformation()
            pts = np.array([[p.X(), p.Y(), p.Z()] for p in
                            (tri.Node(i).Transformed(trsf) for i in range(1, tri.NbNodes() + 1))])
            rev = face.Orientation() == TopAbs_REVERSED
            for i in range(1, tri.NbTriangles() + 1):
                a, b, c = tri.Triangle(i).Get()
                idx = (a - 1, c - 1, b - 1) if rev else (a - 1, b - 1, c - 1)
                tris.append(pts[list(idx)])
        exp.Next()
    return np.asarray(tris), dropped


def weld(tris: np.ndarray, tol: float):
    """Shared vertex list and faces (merge points closer than tol)."""
    pts = tris.reshape(-1, 3)
    key = np.round(pts / tol).astype(np.int64)
    _, first, inv = np.unique(key, axis=0, return_index=True, return_inverse=True)
    faces = inv.reshape(-1, 3)
    keep = (faces[:, 0] != faces[:, 1]) & (faces[:, 1] != faces[:, 2]) & (faces[:, 0] != faces[:, 2])
    faces = faces[keep]
    # A triangle present twice (coincident faces) is internal: drop every copy.
    _, inv2, cnt = np.unique(np.sort(faces, axis=1), axis=0, return_inverse=True, return_counts=True)
    faces = faces[cnt[inv2.ravel()] == 1]
    used, faces = np.unique(faces, return_inverse=True)
    return pts[first][used], faces.reshape(-1, 3)


def recap_plane_x(v: np.ndarray, f: np.ndarray, x0: float, tol: float):
    """Remove every triangle lying in the plane x = x0 (within tol); fill_holes then re-caps it.

    JBC: the shaft-boss end at x = -3298.226 mm is built from overlapping trimmed faces whose
    tessellations overlap (non-manifold edges); one fan cap replaces them.
    """
    on = (np.abs(v[f][:, :, 0] - x0) < tol).all(axis=1)
    return f[~on], int(on.sum())


def _ear_clip(v: np.ndarray, loop: list) -> np.ndarray:
    """Triangulate one planar loop (vertex ids in order) by ear clipping, keeping the loop's orientation."""
    p3 = v[loop]
    n = np.zeros(3)
    for i in range(len(p3)):  # Newell normal
        a, b = p3[i], p3[(i + 1) % len(p3)]
        n += [(a[1] - b[1]) * (a[2] + b[2]), (a[2] - b[2]) * (a[0] + b[0]), (a[0] - b[0]) * (a[1] + b[1])]
    n /= np.linalg.norm(n)
    u = np.cross(n, [1, 0, 0] if abs(n[0]) < 0.9 else [0, 1, 0])
    u /= np.linalg.norm(u)
    w = np.cross(n, u)
    p = np.c_[p3 @ u, p3 @ w]  # loop is counter-clockwise in (u, w) about n
    idx = list(range(len(loop)))
    tris = []

    def cross(o, a, b):
        return (a[0] - o[0]) * (b[1] - o[1]) - (a[1] - o[1]) * (b[0] - o[0])

    guard = 0
    while len(idx) > 3 and guard < 10 * len(loop) ** 2:
        guard += 1
        for k in range(len(idx)):
            i0, i1, i2 = idx[k - 1], idx[k], idx[(k + 1) % len(idx)]
            if cross(p[i0], p[i1], p[i2]) <= 0:
                continue
            inside = any(cross(p[i0], p[i1], p[j]) > 0 and cross(p[i1], p[i2], p[j]) > 0
                         and cross(p[i2], p[i0], p[j]) > 0 for j in idx if j not in (i0, i1, i2))
            if inside:
                continue
            tris.append([loop[i0], loop[i1], loop[i2]])
            idx.pop(k)
            break
        else:
            return None  # not a simple polygon
    tris.append([loop[i] for i in idx])
    return np.array(tris)


def fill_holes(v: np.ndarray, f: np.ndarray, max_loop: int = 200):
    """Close small planar boundary loops by ear clipping. Returns (v, f, loops filled)."""
    e = np.concatenate([f[:, [0, 1]], f[:, [1, 2]], f[:, [2, 0]]])
    key = np.sort(e, axis=1)
    _, inv, cnt = np.unique(key, axis=0, return_inverse=True, return_counts=True)
    open_dir = e[cnt[inv.ravel()] == 1]  # boundary edges with the owning triangle's direction
    nxt = {}
    for a, b in open_dir:
        nxt[b] = a  # walk opposite to the owner so the fill gets consistent orientation
    loops, seen = [], set()
    for start in list(nxt):
        if start in seen:
            continue
        loop, cur = [], start
        while cur not in seen and cur in nxt:
            seen.add(cur)
            loop.append(cur)
            cur = nxt[cur]
        if len(loop) >= 3:
            loops.append(loop)
    new_f = [f]
    fans = []
    for loop in loops:
        if len(loop) > max_loop:
            raise SystemExit(f"boundary loop of {len(loop)} edges is not a small hole")
        t = _ear_clip(v, loop)
        if t is None:  # self-overlapping loop (overlapping CAD trims): fan from the centroid
            fans.append({"edges": len(loop), "bbox": [v[loop].min(0).tolist(), v[loop].max(0).tolist()]})
            c = len(v)
            v = np.vstack([v, v[loop].mean(0)])
            t = np.array([[loop[i], loop[(i + 1) % len(loop)], c] for i in range(len(loop))])
        new_f.append(t)
    return v, np.vstack(new_f), {"loops": len(loops), "centroid_fans": fans}


def topology(faces: np.ndarray) -> dict:
    e = np.sort(np.concatenate([faces[:, [0, 1]], faces[:, [1, 2]], faces[:, [2, 0]]]), axis=1)
    _, counts = np.unique(e, axis=0, return_counts=True)
    return {"edges": int(len(counts)), "open_edges": int((counts == 1).sum()),
            "non_manifold_edges": int((counts > 2).sum()), "closed": bool((counts == 2).all())}


def orient_outward(v: np.ndarray, f: np.ndarray) -> np.ndarray:
    vol = signed_volume(v, f)
    return f if vol > 0 else f[:, ::-1]


def signed_volume(v, f) -> float:
    a, b, c = v[f[:, 0]], v[f[:, 1]], v[f[:, 2]]
    return float(np.einsum("ij,ij->i", a, np.cross(b, c)).sum() / 6.0)


def clip_below(v, f, z0=0.0):
    """Volume and wetted area of the closed surface below the plane z = z0 (exact polygon clip)."""
    vol = 0.0
    area = 0.0
    for tri in v[f]:
        d = tri[:, 2] - z0
        below = d <= 0
        if below.all():
            polys = [tri]
        elif not below.any():
            continue
        else:
            poly = []
            for i in range(3):
                p, q = tri[i], tri[(i + 1) % 3]
                dp, dq = d[i], d[(i + 1) % 3]
                if dp <= 0:
                    poly.append(p)
                if (dp <= 0) != (dq <= 0):
                    t = dp / (dp - dq)
                    poly.append(p + t * (q - p))
            polys = [np.array(poly)]
        for poly in polys:
            for k in range(1, len(poly) - 1):
                a, b, c = poly[0], poly[k], poly[k + 1]
                area += 0.5 * np.linalg.norm(np.cross(b - a, c - a))
                # divergence theorem with z-flux relative to z0: closed by the waterplane (zero flux)
                n2 = np.cross(b - a, c - a)
                vol += n2[2] * ((a[2] + b[2] + c[2]) / 3.0 - z0) / 2.0
    return vol, area


def waterplane(v: np.ndarray, f: np.ndarray, xc: float, z0: float = 0.0) -> dict:
    """Waterplane area, centroid and longitudinal second moment about x = xc (Green's theorem on the cut)."""
    A = Mx = Ix = 0.0
    for tri in v[f]:
        d = tri[:, 2] - z0
        if (d > 0).all() or (d <= 0).all():
            continue
        pts = []
        for i in range(3):
            p, q = tri[i], tri[(i + 1) % 3]
            if (d[i] <= 0) != (d[(i + 1) % 3] <= 0):
                t = d[i] / (d[i] - d[(i + 1) % 3])
                pts.append(p + t * (q - p))
        if len(pts) != 2:
            continue
        n = np.cross(tri[1] - tri[0], tri[2] - tri[0])
        a, b = pts
        # orient the segment so the waterplane (inside the hull) lies to its left
        if np.cross(np.r_[b[:2] - a[:2], 0], np.r_[n[:2], 0])[2] > 0:
            a, b = b, a
        x1, y1, x2, y2 = a[0] - xc, a[1], b[0] - xc, b[1]
        cr = x1 * y2 - x2 * y1
        A += 0.5 * cr
        Mx += (x1 + x2) * cr / 6.0
        Ix += (x1 * x1 + x1 * x2 + x2 * x2) * cr / 12.0
    s = 1.0 if A > 0 else -1.0
    A, Mx, Ix = s * A, s * Mx, s * Ix
    xf = Mx / A
    return {"Awp_m2": A, "xF_m": xc + xf, "IL_about_xc_m4": Ix, "IL_m4": Ix - A * xf * xf}


def write_stl(path: Path, v, f, regions: dict[str, np.ndarray]):
    """ASCII STL with one solid per region (boolean triangle masks)."""
    tri = v[f]
    n = np.cross(tri[:, 1] - tri[:, 0], tri[:, 2] - tri[:, 0])
    n /= np.linalg.norm(n, axis=1, keepdims=True) + 1e-300
    with path.open("w", encoding="utf-8") as fh:
        for name, mask in regions.items():
            fh.write(f"solid {name}\n")
            for nn, t in zip(n[mask], tri[mask]):
                fh.write(f" facet normal {nn[0]:.6e} {nn[1]:.6e} {nn[2]:.6e}\n  outer loop\n")
                for p in t:
                    fh.write(f"   vertex {p[0]:.7f} {p[1]:.7f} {p[2]:.7f}\n")
                fh.write("  endloop\n endfacet\n")
            fh.write(f"endsolid {name}\n")


def main(argv=None) -> int:
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--zip", type=Path, help="JBC_IGES.zip from NMRI")
    ap.add_argument("--igs", type=Path, help="hull IGES/STEP (instead of --zip)")
    ap.add_argument("--out", type=Path, required=True)
    ap.add_argument("--lpp-m", type=float, default=JBC["lpp_model_m"])
    ap.add_argument("--lpp-src", type=float, default=7000.0, help="Lpp in source units")
    ap.add_argument("--x-ap-src", type=float, default=JBC["x_ap_mm"], help="x of AP in source units")
    ap.add_argument("--draft-m", type=float, default=JBC["draft_full_m"] * JBC["lpp_model_m"] / JBC["lpp_full_m"])
    ap.add_argument("--sinkage-pct", type=float, default=0.0, help="sinkage at midship, %%Lpp, up +")
    ap.add_argument("--trim-pct", type=float, default=0.0,
                    help="trim, %%Lpp = 100 (zFP - zAP)/Lpp, bow up +")
    ap.add_argument("--min-face-area", type=float, default=0.0,
                    help="drop CAD faces below this area (source units^2); JBC: the two boss-end slivers")
    ap.add_argument("--recap-x-src", type=float, default=-3298.226,
                    help="re-cap the planar end face at this x (source units); JBC boss end. 'none' to skip")
    ap.add_argument("--lin-defl-mm", type=float, default=0.25)
    ap.add_argument("--ang-defl", type=float, default=0.15)
    args = ap.parse_args(argv)

    args.out.mkdir(parents=True, exist_ok=True)
    if args.zip:
        with zipfile.ZipFile(args.zip) as z:
            z.extract("jbc.igs", args.out / "_src")
        igs = args.out / "_src" / "jbc.igs"
    else:
        igs = args.igs
    shape, n_free, cap_area = closed_shape(igs)
    tris, dropped = tessellate(shape, args.lin_defl_mm, args.ang_defl, args.min_face_area)
    v, f = weld(tris, tol=1e-3)
    topo_src = topology(f)
    n_recap = 0
    if args.recap_x_src is not None:
        f, n_recap = recap_plane_x(v, f, args.recap_x_src, 0.01)
    v, f, n_filled = fill_holes(v, f)
    f = orient_outward(v, f)
    # Deck region: the planar cap at the top of the source surface (its own patch, not refined).
    tz = v[f][:, :, 2]
    deck = (np.abs(tz - v[:, 2].max()) < 1e-3 * args.lpp_src).all(axis=1)

    s = args.lpp_m / args.lpp_src
    v = v * s
    v[:, 0] -= args.x_ap_src * s
    v[:, 2] -= args.draft_m  # calm waterline at z = 0 for the design draft

    # Hydrostatic check at the design draft, before the attitude change.
    vol0, wsa0 = clip_below(v, f, 0.0)
    lam = JBC["lpp_full_m"] / args.lpp_m
    ref_vol = JBC["volume_full_m3"] / lam**3
    ref_wsa = JBC["wetted_area_full_m2"] / lam**2

    # Attitude: sinkage at midship (up +) and trim (bow up +) as a rotation about midship on the waterline.
    sink = args.sinkage_pct / 100.0 * args.lpp_m
    theta = math.atan(args.trim_pct / 100.0)  # bow-up angle
    xm = 0.5 * args.lpp_m
    x, z = v[:, 0] - xm, v[:, 2].copy()
    c, sn = math.cos(theta), math.sin(theta)
    v[:, 0] = xm + c * x - sn * z
    v[:, 2] = sn * x + c * z + sink
    vol1, wsa1 = clip_below(v, f, 0.0)
    wp = waterplane(v, f, xm)
    # Centre of gravity (published KG; LCG = LCB at rest), moved with the hull.
    xg0 = xm + JBC["lcb_pct_fwd"] / 100.0 * args.lpp_m
    zg0 = JBC["kg_full_m"] / lam - args.draft_m
    wp["xG_m"] = xm + c * (xg0 - xm) - sn * zg0
    wp["zG_m"] = sn * (xg0 - xm) + c * zg0 + sink

    topo = topology(f)
    stl = args.out / "hull.stl"
    write_stl(stl, v, f, {"hull": ~deck, "deck": deck})
    rep = {
        "source": str(igs.name),
        "iges_free_edges_before_cap": n_free,
        "deck_cap_area_src_units2": cap_area,
        "degenerate_faces_dropped": dropped,
        "plane_triangles_recapped": n_recap,
        "holes_filled": n_filled,
        "triangles": int(len(f)),
        "deck_triangles": int(deck.sum()),
        "topology": topo,
        "topology_source_weld": topo_src,
        "scale_m_per_src": s,
        "bbox_m": [v.min(0).round(5).tolist(), v.max(0).round(5).tolist()],
        "design_draft_m": args.draft_m,
        "even_keel": {"volume_m3": vol0, "volume_ref_m3": ref_vol, "volume_err_pct": 100 * (vol0 / ref_vol - 1),
                      "wetted_area_m2": wsa0, "wetted_area_ref_m2": ref_wsa,
                      "wetted_area_err_pct": 100 * (wsa0 / ref_wsa - 1)},
        "attitude": {"sinkage_pct_lpp": args.sinkage_pct, "sinkage_m": sink, "trim_pct_lpp": args.trim_pct,
                     "trim_deg": math.degrees(theta), "pivot": "midship on calm waterline"},
        "set_attitude": {"volume_m3": vol1, "wetted_area_m2": wsa1},
        "waterplane": wp,
        "s0_ref_m2": 0.2494 * args.lpp_m**2,
    }
    (args.out / "geometry_check.json").write_text(json.dumps(rep, indent=2))
    print(json.dumps(rep, indent=2))
    ok = topo["closed"] and topo["non_manifold_edges"] == 0
    return 0 if ok else 2


if __name__ == "__main__":
    raise SystemExit(main())
