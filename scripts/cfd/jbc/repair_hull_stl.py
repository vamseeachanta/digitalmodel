"""Close the tessellated JBC bare hull into a watertight STL in the case frame.

    uv run --no-project --python 3.12 --with numpy --with scipy --with triangle \
        python -I scripts/cfd/jbc/repair_hull_stl.py IN_mm.stl OUT_dir

Steps, each reported in ``hull_stl_repair.json``:

1. weld vertices closer than WELD_MM (exact duplicates on shared edges);
2. clip at z = CLIP_MM, 137 mm above the dynamic waterline (the deck at
   630.4 mm is absent from the IGES and the topsides above the clip carry no
   hydrodynamic load at Fr 0.142);
3. repair T-junctions: an open-edge vertex lying on another open edge within
   TJ_MM splits the triangle that owns that edge;
4. cap the remaining planar holes (the transom at x = -3625 mm and the clip
   plane) by constrained Delaunay triangulation of the hole boundary;
5. verify every edge is used exactly twice (closed, manifold) and orient the
   normals outward (positive signed volume);
6. convert to the case frame: metres, x from the aft perpendicular
   (IGES x = -3500 mm), keel on z = 0, then apply the measured case 1.1a
   attitude (``jbc_reference.attitude_transform``) for the fixed-attitude runs.
"""
from __future__ import annotations

import hashlib
import json
import sys
from collections import Counter, defaultdict
from pathlib import Path

import numpy as np
from scipy.spatial import cKDTree

WELD_MM = 0.02
CLIP_MM = 550.0
TJ_MM = 0.6
SLIVER_MM2 = 0.05
AP_X_MM = -3500.0
TRANSOM_X_MM = -3625.0
#: Spacer front face (the hull stub end is at -3373.2 mm, radius 21.1 mm; the
#: spacer and boss have radius 20.7 mm). Moved 1.7 mm into the stub.
SPACER_FRONT_MM = -3373.23
BOSS_FRONT_TO_MM = -3371.5


def read_stl(path: Path) -> np.ndarray:
    data = path.read_bytes()
    if data[:5] == b"solid" and b"facet" in data[:400]:
        v = [l.split()[1:4] for l in data.decode().splitlines() if l.strip().startswith("vertex")]
        return np.array(v, float).reshape(-1, 3, 3)
    n = int(np.frombuffer(data[80:84], "<u4")[0])
    rec = np.frombuffer(data[84:84 + 50 * n], dtype=np.dtype(
        [("n", "<f4", 3), ("v", "<f4", (3, 3)), ("a", "<u2")]))
    return rec["v"].astype(float)


def weld(tri: np.ndarray, tol: float) -> tuple[np.ndarray, np.ndarray]:
    pts = tri.reshape(-1, 3)
    parent = np.arange(len(pts))

    def find(i):
        while parent[i] != i:
            parent[i] = parent[parent[i]]
            i = parent[i]
        return i

    for i, j in cKDTree(pts).query_pairs(tol):
        a, b = find(i), find(j)
        if a != b:
            parent[max(a, b)] = min(a, b)
    roots = np.array([find(i) for i in range(len(pts))])
    uniq, inv = np.unique(roots, return_inverse=True)
    return pts[uniq], drop_degenerate(inv.reshape(-1, 3))


def drop_degenerate(t: np.ndarray) -> np.ndarray:
    ok = (t[:, 0] != t[:, 1]) & (t[:, 1] != t[:, 2]) & (t[:, 0] != t[:, 2])
    t = t[ok]
    _, first = np.unique(np.sort(t, axis=1), axis=0, return_index=True)
    return t[np.sort(first)]


def clip_below(x: np.ndarray, t: np.ndarray, zc: float) -> tuple[np.ndarray, np.ndarray]:
    """Keep the part of the surface with z <= zc; cut points shared per edge."""
    x = x.copy()
    x[np.abs(x[:, 2] - zc) < 1e-6, 2] = zc
    pts = list(map(tuple, x))
    cut: dict = {}

    def cut_point(a, b):
        key = (min(a, b), max(a, b))
        if key not in cut:
            pa, pb = x[a], x[b]
            s = (zc - pa[2]) / (pb[2] - pa[2])
            p = pa + s * (pb - pa)
            p[2] = zc
            pts.append(tuple(p))
            cut[key] = len(pts) - 1
        return cut[key]

    out = []
    for tri in t:
        below = [x[v, 2] <= zc for v in tri]
        if all(below):
            out.append(tri)
            continue
        if not any(below):
            continue
        k = below.index(False) if sum(below) == 2 else below.index(True)
        a, b, c = tri[k], tri[(k + 1) % 3], tri[(k + 2) % 3]
        pab, pac = cut_point(a, b), cut_point(a, c)
        if sum(below) == 2:        # a above: quad b, c, pac, pab
            out += [(pab, b, c), (pab, c, pac)]
        else:                      # a below alone
            out.append((a, pab, pac))
    return np.array(pts), drop_degenerate(np.array(out))


def edge_use(t: np.ndarray) -> Counter:
    e = np.sort(np.concatenate([t[:, [0, 1]], t[:, [1, 2]], t[:, [2, 0]]]), axis=1)
    return Counter(map(tuple, e))


def open_edges(t: np.ndarray) -> np.ndarray:
    return np.array([k for k, v in edge_use(t).items() if v == 1], dtype=int).reshape(-1, 2)


def fix_t_junctions(x: np.ndarray, t: np.ndarray, tol: float, rounds: int = 50) -> np.ndarray:
    """Split triangles owning an open edge that has an open vertex on it."""
    for _ in range(rounds):
        op = open_edges(t)
        if not len(op):
            return t
        verts = np.unique(op)
        tree = cKDTree(x[verts])
        owner = {}
        for i, tri in enumerate(t):
            for a, b in ((tri[0], tri[1]), (tri[1], tri[2]), (tri[2], tri[0])):
                owner.setdefault((min(a, b), max(a, b)), []).append(i)
        split = {}
        for a, b in op:
            pa, pb = x[a], x[b]
            seg = pb - pa
            length = np.linalg.norm(seg)
            cand = tree.query_ball_point((pa + pb) / 2, length / 2 + tol)
            best = None
            for ci in cand:
                v = verts[ci]
                if v in (a, b):
                    continue
                s = np.dot(x[v] - pa, seg) / length**2
                if not (1e-6 < s < 1 - 1e-6):
                    continue
                d = np.linalg.norm(pa + s * seg - x[v])
                if d < tol and (best is None or s < best[0]):
                    best = (s, v)
            if best is not None:
                tri_i = owner[(min(a, b), max(a, b))][0]
                split.setdefault(tri_i, (a, b, best[1]))
        if not split:
            return t
        keep = [tri for i, tri in enumerate(t) if i not in split]
        for i, (a, b, v) in split.items():
            tri = list(t[i])
            ia = tri.index(a)
            if tri[(ia + 1) % 3] == b:          # orientation a -> b
                c = tri[(ia + 2) % 3]
                keep += [(a, v, c), (v, b, c)]
            else:                               # orientation b -> a
                c = tri[(ia + 1) % 3]
                keep += [(b, v, c), (v, a, c)]
        t = drop_degenerate(np.array(keep))
    return t


def drop_folded_slivers(x: np.ndarray, t: np.ndarray) -> np.ndarray:
    """Remove near-zero-area triangles on edges used more than twice.

    T-junction splits next to a nearly collinear vertex can fold a sliver over
    an edge; the sliver carries no area, and the hole it leaves is capped with
    the other small holes.
    """
    a, b, c = x[t[:, 0]], x[t[:, 1]], x[t[:, 2]]
    area = 0.5 * np.linalg.norm(np.cross(b - a, c - a), axis=1)
    bad = {k for k, v in edge_use(t).items() if v > 2}
    drop = np.zeros(len(t), bool)
    for i, tri in enumerate(t):
        if area[i] < SLIVER_MM2:
            for k in range(3):
                u, v = tri[k], tri[(k + 1) % 3]
                if (min(u, v), max(u, v)) in bad:
                    drop[i] = True
    return t[~drop]


def boundary_loops(t: np.ndarray) -> list[list[int]]:
    op = open_edges(t)
    adj = defaultdict(list)
    for a, b in op:
        adj[a].append(b)
        adj[b].append(a)
    seen, loops = set(), []
    for start in adj:
        if start in seen:
            continue
        loop, prev, cur = [start], None, start
        seen.add(start)
        while True:
            nxt = [n for n in adj[cur] if n != prev and n not in seen]
            if not nxt:
                break
            prev, cur = cur, nxt[0]
            seen.add(cur)
            loop.append(cur)
        loops.append(loop)
    return loops


def report_loops(x, loops):
    rows = []
    for lp in loops:
        p = x[lp]
        rows.append({"n": len(lp), "min": p.min(0).round(2).tolist(), "max": p.max(0).round(2).tolist()})
    return rows



def harmonize(t: np.ndarray) -> np.ndarray:
    """Flip triangles so every manifold edge is traversed in opposite senses."""
    t = t.copy()
    owner = defaultdict(list)
    for i, tri in enumerate(t):
        for k in range(3):
            a, b = tri[k], tri[(k + 1) % 3]
            owner[(min(a, b), max(a, b))].append(i)
    done = np.zeros(len(t), bool)
    for seed in range(len(t)):
        if done[seed]:
            continue
        done[seed] = True
        stack = [seed]
        while stack:
            i = stack.pop()
            for k in range(3):
                a, b = t[i][k], t[i][(k + 1) % 3]
                tris = owner[(min(a, b), max(a, b))]
                if len(tris) != 2:
                    continue
                j = tris[0] if tris[1] == i else tris[1]
                if done[j]:
                    continue
                tj = list(t[j])
                kj = tj.index(a)
                if tj[(kj + 1) % 3] == b:     # same sense: flip j
                    t[j] = t[j][::-1]
                done[j] = True
                stack.append(j)
    return t


def directed_loops(t: np.ndarray) -> list[list[int]]:
    """Hole boundaries walked opposite to the owning triangles' sense."""
    use = edge_use(t)
    nxt = defaultdict(list)
    for tri in t:
        for k in range(3):
            a, b = tri[k], tri[(k + 1) % 3]
            if use[(min(a, b), max(a, b))] == 1:
                nxt[b].append(a)
    loops = []
    while any(nxt.values()):
        start = next(v for v, n in nxt.items() if n)
        loop, cur = [start], nxt[start].pop()
        while cur != start:
            loop.append(cur)
            if not nxt[cur]:
                break
            cur = nxt[cur].pop()
        loops.append(loop)
    return loops


def ear_clip(p2: np.ndarray) -> list[tuple[int, int, int]]:
    """Ear clipping of a simple polygon (indices into p2), CCW or CW."""
    idx = list(range(len(p2)))
    area = 0.5 * np.sum(p2[:, 0] * np.roll(p2[:, 1], -1) - np.roll(p2[:, 0], -1) * p2[:, 1])
    sign = 1.0 if area >= 0 else -1.0
    out = []
    guard = 0
    while len(idx) > 3 and guard < 10 * len(p2) ** 2:
        guard += 1
        n = len(idx)
        clipped = False
        for k in range(n):
            i0, i1, i2 = idx[k - 1], idx[k], idx[(k + 1) % n]
            a, b, c = p2[i0], p2[i1], p2[i2]
            cross = (b[0] - a[0]) * (c[1] - a[1]) - (b[1] - a[1]) * (c[0] - a[0])
            if sign * cross <= 0:
                continue
            ok = True
            for j in idx:
                if j in (i0, i1, i2):
                    continue
                q = p2[j]
                d1 = (b[0]-a[0])*(q[1]-a[1]) - (b[1]-a[1])*(q[0]-a[0])
                d2 = (c[0]-b[0])*(q[1]-b[1]) - (c[1]-b[1])*(q[0]-b[0])
                d3 = (a[0]-c[0])*(q[1]-c[1]) - (a[1]-c[1])*(q[0]-c[0])
                if sign * d1 >= 0 and sign * d2 >= 0 and sign * d3 >= 0:
                    ok = False
                    break
            if ok:
                out.append((i0, i1, i2))
                idx.pop(k)
                clipped = True
                break
        if not clipped:            # degenerate sliver: fan the rest
            break
    for k in range(1, len(idx) - 1):
        out.append((idx[0], idx[k], idx[k + 1]))
    return out


def project(points: np.ndarray) -> np.ndarray:
    c = points - points.mean(0)
    _, _, vt = np.linalg.svd(c, full_matrices=False)
    return c @ vt[:2].T


def cap_small(x: np.ndarray, loop: list[int]) -> list[tuple[int, int, int]]:
    """Triangulate a hole; triangles follow the loop's sense (outward-consistent)."""
    p2 = project(x[loop])
    tris = ear_clip(p2)
    area = 0.5 * np.sum(p2[:, 0] * np.roll(p2[:, 1], -1) - np.roll(p2[:, 0], -1) * p2[:, 1])
    out = []
    for i, j, k in tris:
        a, b, c = p2[i], p2[j], p2[k]
        cross = (b[0] - a[0]) * (c[1] - a[1]) - (b[1] - a[1]) * (c[0] - a[0])
        if (cross > 0) != (area > 0):
            j, k = k, j
        out.append((loop[i], loop[j], loop[k]))
    return out


def cap_transom_and_clip(x: np.ndarray, loop: list[int], transom_x: float, zc: float,
                         step: float = 2.0) -> tuple[np.ndarray, list]:
    """Split the big loop at the two transom corners on the clip plane, add a
    shared straight seam (x = transom, z = zc) and cap both planar parts."""
    loop = list(loop)
    on_clip = np.isclose(x[loop, 2], zc, atol=1e-6)
    on_tr = np.isclose(x[loop, 0], transom_x, atol=1e-3)
    corners = [i for i in range(len(loop)) if on_clip[i] and on_tr[i]]
    if len(corners) != 2:
        raise RuntimeError(f"expected 2 transom/clip corners, found {len(corners)}")
    i0, i1 = corners
    part_a = loop[i0:i1 + 1]
    part_b = loop[i1:] + loop[:i0 + 1]
    tr_part = part_a if np.all(np.isclose(x[part_a, 0], transom_x, atol=1e-3)) else part_b
    cl_part = part_b if tr_part is part_a else part_a
    pa, pb = x[tr_part[-1]], x[tr_part[0]]
    n = max(2, int(np.ceil(np.linalg.norm(pb - pa) / step)))
    seam_pts = [pa + (pb - pa) * s for s in np.linspace(0, 1, n + 1)[1:-1]]
    base = len(x)
    x = np.vstack([x, np.array(seam_pts)]) if seam_pts else x
    seam = list(range(base, base + len(seam_pts)))
    tr_loop = tr_part + seam                      # tr_part ends at pa, seam pa->pb
    cl_loop = cl_part + seam[::-1]                # cl_part ends at pb, seam pb->pa
    return x, cap_small(x, tr_loop) + cap_small(x, cl_loop)


def signed_volume(x: np.ndarray, t: np.ndarray) -> float:
    a, b, c = x[t[:, 0]], x[t[:, 1]], x[t[:, 2]]
    return float(np.einsum("ij,ij->i", a, np.cross(b, c)).sum() / 6.0)


def write_stl(path: Path, x: np.ndarray, t: np.ndarray, name: str = "hull") -> None:
    a, b, c = x[t[:, 0]], x[t[:, 1]], x[t[:, 2]]
    nrm = np.cross(b - a, c - a)
    nrm /= np.maximum(np.linalg.norm(nrm, axis=1, keepdims=True), 1e-300)
    rec = np.zeros(len(t), dtype=np.dtype([("n", "<f4", 3), ("v", "<f4", (3, 3)), ("a", "<u2")]))
    rec["n"], rec["v"] = nrm, np.stack([a, b, c], 1)
    header = name.encode().ljust(80, b" ")
    path.write_bytes(header + np.uint32(len(t)).tobytes() + rec.tobytes())


def close_surface(tri_mm: np.ndarray, clip: bool = True) -> tuple[np.ndarray, np.ndarray, dict]:
    x, t = weld(tri_mm, WELD_MM)
    log = {"input_triangles": int(len(tri_mm)), "welded_points": int(len(x))}
    if clip:
        x, t = clip_below(x, t, CLIP_MM)
    t = fix_t_junctions(x, t, TJ_MM)
    t = drop_folded_slivers(x, t)
    t = harmonize(t)
    loops = directed_loops(t)
    log["holes_before_capping"] = len(loops)
    caps = []
    big = max(loops, key=len) if (clip and loops) else None
    if big is not None:
        x, caps = cap_transom_and_clip(x, big, TRANSOM_X_MM, CLIP_MM)
    for lp in loops:
        if lp is not big and len(lp) >= 3:
            caps += cap_small(x, lp)
    if caps:
        t = drop_degenerate(np.vstack([t, np.array(caps)]))
    t = harmonize(t)
    if signed_volume(x, t) < 0:
        t = t[:, ::-1]
    used, t = np.unique(t, return_inverse=True)   # drop unreferenced vertices
    x, t = x[used], t.reshape(-1, 3)
    use = Counter(edge_use(t).values())
    log.update({"triangles": int(len(t)), "edge_use_histogram": {str(k): v for k, v in sorted(use.items())},
                "watertight": set(use) == {2}, "volume_mm3": signed_volume(x, t)})
    return x, t, log


def stretch_front(x: np.ndarray, from_mm: float, to_mm: float) -> np.ndarray:
    """Move the planar front face of the boss assembly forward into the hull's
    stern-tube stub so the two closed regions overlap (snappy forms the union)."""
    x = x.copy()
    x[np.abs(x[:, 0] - from_mm) < 1e-3, 0] = to_mm
    return x


def area_below(x: np.ndarray, t: np.ndarray, z: float) -> float:
    xc, tc = clip_below(x, t, z)
    a, b, c = xc[tc[:, 0]], xc[tc[:, 1]], xc[tc[:, 2]]
    keep = ~np.all(np.isclose(np.stack([a[:, 2], b[:, 2], c[:, 2]], 1), z), axis=1)
    return float(0.5 * np.linalg.norm(np.cross(b - a, c - a), axis=1)[keep].sum())


def load_reference():
    import importlib.util
    path = Path(__file__).resolve().parents[3] / "src/digitalmodel/solvers/openfoam/jbc_reference.py"
    spec = importlib.util.spec_from_file_location("jbc_reference", path)
    mod = importlib.util.module_from_spec(spec)
    sys.modules["jbc_reference"] = mod
    spec.loader.exec_module(mod)
    return mod


def to_case_frame(x_mm: np.ndarray) -> np.ndarray:
    out = x_mm / 1000.0
    out[:, 0] = (x_mm[:, 0] - AP_X_MM) / 1000.0
    return out


def sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def main(argv: list[str]) -> int:
    import argparse
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--hull", type=Path, required=True, help="tessellated jbc.igs, mm")
    ap.add_argument("--boss", type=Path, required=True, help="tessellated spacer+boss+cap, mm")
    ap.add_argument("--out-dir", type=Path, required=True)
    a = ap.parse_args(argv)
    ref = load_reference()
    a.out_dir.mkdir(parents=True, exist_ok=True)
    xh, th, log_h = close_surface(read_stl(a.hull), clip=True)
    xb, tb, log_b = close_surface(read_stl(a.boss), clip=False)
    xb = stretch_front(xb, SPACER_FRONT_MM, BOSS_FRONT_TO_MM)
    log_b["volume_mm3"] = signed_volume(xb, tb)
    if not (log_h["watertight"] and log_b["watertight"]):
        raise SystemExit(f"not watertight: hull {log_h}, boss {log_b}")
    hull_m, boss_m = to_case_frame(xh), to_case_frame(xb)
    moved_h, att = ref.attitude_transform(hull_m)
    moved_b = ref.apply_attitude(boss_m, att)
    draft = ref.HULL["draft_m"]
    record = {"hull": log_h, "boss": log_b, "attitude": att.__dict__, "files": {},
              "clip_mm": CLIP_MM, "weld_mm": WELD_MM, "t_junction_mm": TJ_MM,
              "boss_front_moved_mm": [SPACER_FRONT_MM, BOSS_FRONT_TO_MM],
              "wetted_area_static_m2": {
                  "hull": area_below(hull_m, th, draft),
                  "boss": area_below(boss_m, tb, draft),
                  "reference_S0": ref.HULL["wetted_surface_m2"]}}
    for tag, xs in (("static", (hull_m, boss_m)), ("dynamic", (moved_h, moved_b))):
        for name, pts, tri in (("hull", xs[0], th), ("boss", xs[1], tb)):
            path = a.out_dir / f"jbc_{name}_{tag}.stl"
            write_stl(path, pts, tri, name)
            record["files"][path.name] = {"sha256": sha256(path), "bbox_min_m": pts.min(0).tolist(),
                                          "bbox_max_m": pts.max(0).tolist(), "triangles": int(len(tri))}
    (a.out_dir / "hull_stl_repair.json").write_text(json.dumps(record, indent=1, default=float) + "\n")
    print(json.dumps(record, indent=1, default=float))
    return 0


if __name__ == "__main__":
    raise SystemExit(main(sys.argv[1:]))
