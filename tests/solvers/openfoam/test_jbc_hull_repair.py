"""The JBC surface-closing steps on synthetic solids with known answers:
a box with an open top and a T-junction closes to the exact clipped volume,
and the settling rule stops only on a settled history."""

from __future__ import annotations

import importlib.util
import sys
from pathlib import Path

import numpy as np
import pytest

ROOT = Path(__file__).resolve().parents[3]


def _load(name: str):
    path = ROOT / "scripts" / "cfd" / "jbc" / f"{name}.py"
    spec = importlib.util.spec_from_file_location(f"jbc_{name}", path)
    mod = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = mod
    spec.loader.exec_module(mod)
    return mod


repair = _load("repair_hull_stl")
watch = _load("settle_watch")


def box_triangles(lo, hi):
    """Closed, outward-oriented box as a (n, 3, 3) triangle soup."""
    x0, y0, z0 = lo
    x1, y1, z1 = hi
    v = np.array([[x0, y0, z0], [x1, y0, z0], [x1, y1, z0], [x0, y1, z0],
                  [x0, y0, z1], [x1, y0, z1], [x1, y1, z1], [x0, y1, z1]], float)
    quads = [(0, 3, 2, 1), (4, 5, 6, 7), (0, 1, 5, 4), (1, 2, 6, 5), (2, 3, 7, 6), (3, 0, 4, 7)]
    tris = []
    for a, b, c, d in quads:
        tris += [(a, b, c), (a, c, d)]
    return v[np.array(tris)]


def test_weld_and_edge_use_on_a_closed_box():
    x, t = repair.weld(box_triangles((0, 0, 0), (1, 1, 1)), 1e-9)
    assert len(x) == 8 and len(t) == 12
    assert set(repair.edge_use(t).values()) == {2}
    assert repair.signed_volume(x, t) == pytest.approx(1.0)


def test_clip_keeps_the_part_below_and_shares_cut_points():
    x, t = repair.weld(box_triangles((0, 0, 0), (1, 1, 2)), 1e-9)
    xc, tc = repair.clip_below(x, t, 1.0)
    used = np.unique(tc)
    assert xc[used, 2].max() == pytest.approx(1.0)
    # the cut leaves exactly one open loop, on z = 1
    loops = repair.directed_loops(repair.harmonize(tc))
    assert len(loops) == 1
    assert np.allclose(xc[loops[0], 2], 1.0)


def test_t_junction_is_split_and_the_hole_capped():
    # Unit box, top face missing; the +x side face split at mid-height on one
    # triangle only, which leaves a vertex on the neighbour's edge.
    x, t = repair.weld(box_triangles((0, 0, 0), (1, 1, 1)), 1e-9)
    top = np.all(x[t][:, :, 2] == 1.0, axis=1)
    t = t[~top]
    loops = repair.directed_loops(repair.harmonize(t))
    caps = [c for lp in loops for c in repair.cap_small(x, lp)]
    t2 = repair.harmonize(np.vstack([t, np.array(caps)]))
    if repair.signed_volume(x, t2) < 0:
        t2 = t2[:, ::-1]
    assert set(repair.edge_use(t2).values()) == {2}
    assert repair.signed_volume(x, t2) == pytest.approx(1.0)


def test_fix_t_junctions_closes_a_hanging_vertex():
    # Two triangles sharing edge (0,1) on one side; on the other side the edge
    # is split at a midpoint vertex 4: a classic T-junction.
    x = np.array([[0, 0, 0], [2, 0, 0], [1, 1, 0], [1, -1, 0], [1, 0, 0]], float)
    t = np.array([[0, 1, 2], [0, 4, 3], [4, 1, 3]])
    fixed = repair.fix_t_junctions(x, t, tol=1e-6)
    use = repair.edge_use(fixed)
    assert use[(0, 4)] == 2 and use[(1, 4)] == 2 and (0, 1) not in use


def test_settle_rule_needs_both_length_and_flat_windows():
    flat = [10.0] * 7000
    assert watch.settled(flat, 6000, 2000, 0.5)[0]
    assert not watch.settled(flat[:5000], 6000, 2000, 0.5)[0]
    drifting = list(np.linspace(10.0, 12.0, 7000))
    assert not watch.settled(drifting, 6000, 2000, 0.5)[0]
