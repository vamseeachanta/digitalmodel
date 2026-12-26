"""Stiffened deck patch written to APDL and CalculiX from one definition (#6788)."""

import math

import numpy as np
import pytest

from digitalmodel.structural.fe.deck_patch import (
    DeckPatch, build_mesh, mesh_ladder, write_apdl, write_calculix,
)


def _patch(**kw):
    base = dict(length=1000.0, bay_spacing=500.0, n_bays=2, plate_t=10.0,
                web_h=200.0, web_t=8.0, e_mpa=210000.0, nu=0.3,
                footprint=(250.0, 750.0, 250.0, 750.0), load_n=100000.0,
                supports={"x0": (1, 2, 3), "x1": (2, 3)})
    base.update(kw)
    return DeckPatch(**base)


def _apdl(text):
    nodes, elems, fz = {}, {}, 0.0
    for line in text.splitlines():
        p = line.split(",")
        if p[0] == "N":
            nodes[int(p[1])] = tuple(float(v) for v in p[2:5])
        elif p[0] == "EN":
            elems[int(p[1])] = tuple(int(v) for v in p[2:])
        elif p[0] == "F" and p[2] == "FZ":
            fz += float(p[3])
    return nodes, elems, fz


def _inp(text):
    nodes, elems, sets, fz, block, name = {}, {}, {}, 0.0, "", ""
    for line in text.split("*END STEP")[0].splitlines():  # first (static) step
        if line.startswith("*"):
            block = line.split(",")[0].upper()
            name = line.split("=")[-1].strip() if block == "*NSET" else ""
            continue
        p = [v.strip() for v in line.split(",")]
        if block == "*NODE":
            nodes[int(p[0])] = tuple(float(v) for v in p[1:4])
        elif block == "*ELEMENT":
            elems[int(p[0])] = tuple(int(v) for v in p[1:])
        elif block == "*NSET":
            sets.setdefault(name, []).extend(int(v) for v in p)
        elif block == "*CLOAD" and p[1] == "3":
            fz += float(p[2]) * len(sets[p[0]])
    return nodes, elems, fz


def test_hand_counted_mesh():
    # 250 mm elements: plate 4x4 quads -> 9*9 - 16 = 65 nodes (serendipity);
    # one web 4x1 quads -> 9*3 - 4 = 23 nodes, 9 shared with the plate -> 14.
    mesh = build_mesh(_patch(), per_bay=2)
    assert mesh.nodes.shape == (79, 3)
    assert len(mesh.elements) == 20 and mesh.n_plate == 16


def test_both_decks_share_nodes_connectivity_and_load(tmp_path):
    patch = _patch(buckling_modes=3)
    mesh = build_mesh(patch, per_bay=4)
    an, ae, afz = _apdl(write_apdl(patch, mesh))
    cn, ce, cfz = _inp(write_calculix(patch, mesh, tmp_path / "d.inp").read_text())
    assert an == cn and ae == ce and len(ae) == len(mesh.elements)
    assert all(len(c) == 8 for c in ae.values())
    assert afz == pytest.approx(-1.0e5, rel=1e-3) and cfz == pytest.approx(-1.0e5, rel=1e-3)
    text = write_apdl(patch, mesh)
    assert "ET,1,SHELL281" in text and "BUCOPT,LANB,3" in text
    assert "*BUCKLE" in (tmp_path / "d.inp").read_text()


def test_ladder_from_stiffener_spacing():
    assert mesh_ladder(_patch()) == (2, 4, 8)
    counts = [len(build_mesh(_patch(), per_bay=n).elements) for n in (2, 4)]
    assert counts == [20, 4 * 20]


@pytest.mark.parametrize("bad", [math.nan, None, True, -1.0, "10", math.inf])
def test_refuses_unusual_thickness(bad):
    with pytest.raises(ValueError):
        _patch(plate_t=bad)


@pytest.mark.parametrize("kw", [dict(n_bays=True), dict(n_bays=0), dict(n_bays=2.0),
                                dict(footprint=(0.0, 2000.0, 0.0, 10.0)),
                                dict(footprint=(600.0, 600.0, 600.0, 610.0)),
                                dict(supports={}), dict(supports={"x0": (7,)}),
                                dict(buckling_modes=np.bool_(True))])
def test_refuses_bad_definition(kw):
    with pytest.raises(ValueError):
        build_mesh(_patch(**kw), per_bay=2)


def test_accepts_numpy_scalars():
    patch = _patch(plate_t=np.float32(10.0), n_bays=np.int64(2))
    assert patch.plate_t == 10.0 and type(patch.n_bays) is int


# Girders crossing the stiffeners (#6808).
def _girdered(**kw):
    return _patch(girder_x=(500.0,), girder_h=400.0, girder_t=12.0, **kw)


def test_hand_counted_mesh_with_girder():
    # Girder web at x = 500 mm, 4 x 2 quads (250 mm rows to 200 and 400 mm):
    # 9*5 - 8 = 37 nodes; 9 on the plate and 2 more on the stiffener web at
    # y = 500 (z = -100, -200) are shared -> 26 new on top of 79.
    mesh = build_mesh(_girdered(), per_bay=2)
    assert mesh.nodes.shape == (105, 3)
    assert len(mesh.elements) == 28 and mesh.n_plate == 16 and mesh.n_girder == 8


def test_girder_shares_nodes_with_stiffener_web():
    mesh = build_mesh(_girdered(), per_bay=4)
    webs = mesh.elements[mesh.n_plate:len(mesh.elements) - mesh.n_girder]
    girders = mesh.elements[len(mesh.elements) - mesh.n_girder:]
    # Intersection line x = y = 500 mm: 125 mm elements, 9 half-step levels to
    # -400 mm; the upper 5 (to the -200 mm stiffener bottom) are shared.
    line = {n for n, (x, y, z) in enumerate(mesh.nodes) if x == 500.0 and y == 500.0}
    upper = {n for n in line if mesh.nodes[n, 2] >= -200.0}
    assert len(line) == 9 and len(upper) == 5
    assert {n for e in webs for n in e} & line == upper
    assert {n for e in girders for n in e} & line == line
    assert min(mesh.nodes[:, 2]) == -400.0


def test_girdered_decks_identical_and_load_total(tmp_path):
    patch = _girdered(buckling_modes=2)
    mesh = build_mesh(patch, per_bay=4)
    text = write_apdl(patch, mesh)
    an, ae, afz = _apdl(text)
    cn, ce, cfz = _inp(write_calculix(patch, mesh, tmp_path / "g.inp").read_text())
    assert an == cn and ae == ce and len(ae) == len(mesh.elements)
    assert afz == pytest.approx(-1.0e5, rel=1e-3) and cfz == pytest.approx(-1.0e5, rel=1e-3)
    assert "SECTYPE,3,SHELL" in text and "SECDATA,12.0" in text
    assert "-0.00000000E+00" not in text      # plate z written as +0.0, as on main
    assert "ELSET=GIRDERS" in (tmp_path / "g.inp").read_text()


@pytest.mark.parametrize("kw", [
    dict(girder_x=(0.0,), girder_h=400.0, girder_t=12.0),
    dict(girder_x=(1000.0,), girder_h=400.0, girder_t=12.0),
    dict(girder_x=(600.0, 400.0), girder_h=400.0, girder_t=12.0),
    dict(girder_x=(500.0, 500.0), girder_h=400.0, girder_t=12.0),
    dict(girder_x=(500.0,), girder_h=100.0, girder_t=12.0),
    dict(girder_x=(500.0,), girder_t=12.0),
    dict(girder_x=(500.0,), girder_h=400.0),
    dict(girder_x=(math.nan,), girder_h=400.0, girder_t=12.0),
    dict(girder_x=(True,), girder_h=400.0, girder_t=12.0),
    dict(girder_x=(None,), girder_h=400.0, girder_t=12.0),
    dict(girder_x=(500 + 1j,), girder_h=400.0, girder_t=12.0),
    dict(girder_x=("500",), girder_h=400.0, girder_t=12.0),
    dict(girder_x=500.0, girder_h=400.0, girder_t=12.0),
    dict(girder_x=np.ma.masked_array([500.0], mask=[True]), girder_h=400.0, girder_t=12.0),
    dict(girder_x=(np.timedelta64(500, "s"),), girder_h=400.0, girder_t=12.0),
    dict(girder_x=(500.0,), girder_h=math.nan, girder_t=12.0),
    dict(girder_x=(500.0,), girder_h=np.bool_(True), girder_t=12.0),
    dict(girder_x=(500.0,), girder_h=400.0, girder_t=-1.0),
    dict(girder_h=400.0),
])
def test_refuses_bad_girders(kw):
    with pytest.raises(ValueError):
        _patch(**kw)


def test_girders_accept_numpy_integers():
    patch = _patch(girder_x=np.array([500], dtype=np.int32), girder_h=np.int32(400),
                   girder_t=np.float32(12.0))
    assert patch.girder_x == (500.0,) and patch.girder_h == 400.0
    assert type(patch.girder_h) is float


def test_girder_planes_exact_when_float_sum_rounds():
    # 0.2 + (0.9 - 0.2) != 0.9 in binary floating point.
    mesh = build_mesh(_patch(girder_x=(0.2, 0.9), girder_h=200.0, girder_t=12.0), per_bay=2)
    xs = {mesh.nodes[n, 0] for e in mesh.elements[-mesh.n_girder:] for n in e}
    assert xs == {0.2, 0.9}


# Pedestal shell on the plate, load at its top (#6808).
_LOAD = (5.0e3, -3.0e3, -2.0e5, 4.0e7, -6.0e7, 1.5e7)   # N and N*mm


def _pedestal(**kw):
    return _patch(pedestal=(250.0, 250.0, 120.0, 300.0, 15.0), pedestal_load=_LOAD, **kw)


def test_pedestal_base_ring_is_plate_nodes_on_circle():
    # 125 mm elements; grid lines at 250 +- 100 give a 2 x 2 element square,
    # 8 edges -> 16 ring nodes; height 300 mm -> 3 rows -> 8 * 3 = 24 elements.
    mesh = build_mesh(_pedestal(), per_bay=4)
    ped = mesh.elements[len(mesh.elements) - mesh.n_pedestal:]
    plate = {n for e in mesh.elements[:mesh.n_plate] for n in e}
    base = {n for e in ped for n in e if mesh.nodes[n, 2] == 0.0}
    assert mesh.n_pedestal == 24 and len(base) == 16 and base <= plate
    radius = np.hypot(*(mesh.nodes[sorted(base), :2] - 250.0).T)
    assert np.allclose(radius, 120.0, rtol=0, atol=1e-9)
    webs = {n for e in mesh.elements[mesh.n_plate:-mesh.n_pedestal] for n in e}
    assert all(mesh.nodes[n, 1] in (500.0,) for n in webs)   # stiffener plane exact


def _loads(nodes, forces):
    pts = np.array([nodes[n] for n in forces]) - (250.0, 250.0, 300.0)
    f = np.array(list(forces.values()))
    return np.concatenate([f.sum(axis=0), np.cross(pts, f).sum(axis=0)])


def test_pedestal_decks_identical_and_load_totals(tmp_path):
    patch = _pedestal(girder_x=(600.0,), girder_h=400.0, girder_t=12.0)
    mesh = build_mesh(patch, per_bay=4)
    text = write_apdl(patch, mesh)
    an, ae, _ = _apdl(text)
    inp = write_calculix(patch, mesh, tmp_path / "p.inp").read_text()
    cn, ce, _ = _inp(inp)
    assert an == cn and ae == ce and len(ae) == len(mesh.elements)
    top = {n + 1 for n in mesh.nodal_f}
    assert all(an[n][2] == 300.0 for n in top)
    af, cf, sets = {}, {}, {}
    for line in text.splitlines():
        p = line.split(",")
        if p[0] == "F" and int(p[1]) in top:
            af.setdefault(int(p[1]), [0.0] * 3)["XYZ".index(p[2][1])] += float(p[3])
    block = ""
    for line in inp.split("*END STEP")[0].splitlines():
        if line.startswith("*"):
            block, name = line.split(",")[0].upper(), line.split("=")[-1].strip()
            continue
        p = [v.strip() for v in line.split(",")]
        if block == "*NSET":
            sets[name] = [int(v) for v in p]
        elif block == "*CLOAD" and p[0].startswith("PED"):
            (n,) = sets[p[0]]
            cf.setdefault(n, [0.0] * 3)[int(p[1]) - 1] += float(p[2])
    for forces in (af, cf):
        assert set(forces) == top
        np.testing.assert_allclose(_loads(an, forces), _LOAD, rtol=1e-3)
    assert "SECTYPE,4,SHELL" in text and "ELSET=PEDESTAL" in inp


@pytest.mark.parametrize("kw", [
    dict(pedestal=(250.0, 250.0, math.nan, 300.0, 15.0)),
    dict(pedestal=(250.0, 250.0, True, 300.0, 15.0)),
    dict(pedestal=(250.0, 250.0, None, 300.0, 15.0)),
    dict(pedestal=(250.0, 250.0, 120 + 1j, 300.0, 15.0)),
    dict(pedestal=(250.0, 250.0, "120", 300.0, 15.0)),
    dict(pedestal=(250.0, 250.0, np.timedelta64(1, "s"), 300.0, 15.0)),
    dict(pedestal=np.ma.masked_array([250.0, 250.0, 120.0, 300.0, 15.0], mask=[0, 0, 1, 0, 0])),
    dict(pedestal=(250.0, 250.0, 120.0, 300.0)),
    dict(pedestal=(250.0, 250.0, -120.0, 300.0, 15.0)),
    dict(pedestal=(250.0, 250.0, 120.0, 0.0, 15.0)),
    dict(pedestal=(250.0, 250.0, 120.0, 300.0, np.bool_(True))),
    dict(pedestal=(250.0, 400.0, 120.0, 300.0, 15.0)),     # reaches the stiffener
    dict(pedestal=(100.0, 250.0, 120.0, 300.0, 15.0)),     # reaches edge x0
    dict(pedestal=(500.0, 250.0, 120.0, 300.0, 15.0), girder_x=(600.0,),
         girder_h=400.0, girder_t=12.0),                   # reaches the girder
    dict(pedestal_load=_LOAD),
    dict(pedestal=(250.0, 250.0, 120.0, 300.0, 15.0), pedestal_load=(0.0,) * 5),
    dict(pedestal=(250.0, 250.0, 120.0, 300.0, 15.0), pedestal_load=(math.nan,) * 6),
    dict(pedestal=(250.0, 250.0, 120.0, 300.0, 15.0), pedestal_load=(False,) * 6),
])
def test_refuses_bad_pedestal(kw):
    with pytest.raises(ValueError):
        _patch(**kw)


def test_pedestal_accepts_numpy_integers_and_no_load():
    patch = _patch(pedestal=np.array([250, 250, 120, 300, 15], dtype=np.int32))
    assert patch.pedestal == (250.0, 250.0, 120.0, 300.0, 15.0)
    assert patch.pedestal_load == (0.0,) * 6
    mesh = build_mesh(patch, per_bay=2)
    assert mesh.n_pedestal > 0 and not any(any(v) for v in mesh.nodal_f.values())


# After-merge read of #6809: the loaded area is the footprint, and time values are refused.
def _loaded_area(mesh):
    """Plan area of plate elements that carry footprint load (rectangles here)."""
    total = 0.0
    for e in mesh.elements[:mesh.n_plate]:
        if all(n in mesh.nodal_fz for n in e):              # all 8 nodes carry footprint load
            xs, ys = mesh.nodes[list(e[:4]), 0], mesh.nodes[list(e[:4]), 1]
            total += (xs.max() - xs.min()) * (ys.max() - ys.min())
    return total


@pytest.mark.parametrize("fp", [(240.0, 760.0, 240.0, 760.0), (300.0, 700.0, 300.0, 700.0),
                                (125.0, 875.0, 125.0, 875.0), (100.0, 130.0, 100.0, 130.0),
                                (600.0, 610.0, 600.0, 610.0), (0.0, 1000.0, 0.0, 1000.0),
                                (np.int64(240), np.int32(760), np.float32(240.0), 760)])
@pytest.mark.parametrize("per_bay", [2, 4, 8])
def test_loaded_area_is_the_footprint(fp, per_bay):
    mesh = build_mesh(_patch(footprint=fp), per_bay=per_bay)
    loaded = [n for n in mesh.nodal_fz]
    xs, ys = mesh.nodes[loaded, 0], mesh.nodes[loaded, 1]
    assert (xs.min(), xs.max(), ys.min(), ys.max()) == fp
    area = (fp[1] - fp[0]) * (fp[3] - fp[2])
    assert _loaded_area(mesh) == pytest.approx(area, rel=1e-12)
    assert sum(mesh.nodal_fz.values()) == pytest.approx(-1.0e5, rel=1e-12)


def test_uneven_elements_get_load_by_area():
    # Footprint 240..760 x 240..900 at per_bay=2 (250 mm target size): x 520 mm in
    # 3 x 173.33; y 240..500 in 2 x 130 and 500..900 in 2 x 200. Pressure
    # 1e5 / (520 * 660) N/mm2, so a 173.33 x 130 element carries
    # 1e5 * 130 / 1980 = 6565.66 N and a 173.33 x 200 one 1e5 * 200 / 1980 = 10101.01 N
    # (6 of each: 6 * 16666.67 = 1e5). Corner (240, 240) is on one small element:
    # +6565.66 / 12 = +547.14 N. Mid-side (326.67, 900) is on one large element:
    # -10101.01 / 3 = -3367.00 N. An equal split per element would give 694.44 and 2777.78.
    mesh = build_mesh(_patch(footprint=(240.0, 760.0, 240.0, 900.0)), per_bay=2)

    def force(x, y):
        (n,) = [n for n, p in enumerate(mesh.nodes) if np.allclose(p, (x, y, 0.0))]
        return mesh.nodal_fz[n]
    assert force(240.0, 240.0) == pytest.approx(1e5 * 130 / 1980 / 12, rel=1e-12)
    assert force(240.0 + 520.0 / 6, 900.0) == pytest.approx(-1e5 * 200 / 1980 / 3, rel=1e-12)


@pytest.mark.parametrize("name", ["length", "bay_spacing", "plate_t", "web_h", "web_t",
                                  "e_mpa", "load_n"])
@pytest.mark.parametrize("bad", [np.timedelta64(10), np.timedelta64(10, "ns"),
                                 np.timedelta64(10, "s"), np.timedelta64("NaT"),
                                 np.datetime64("2026-12-24")])
def test_refuses_time_values(name, bad):
    with pytest.raises(ValueError):
        _patch(**{name: bad})


@pytest.mark.parametrize("kw", [dict(n_bays=np.timedelta64(2)), dict(buckling_modes=np.timedelta64(2)),
                                dict(footprint=(np.timedelta64(0), np.timedelta64(500), 0.0, 500.0)),
                                dict(supports={"x0": (np.timedelta64(3),)}),
                                dict(supports={"x0": (3.0,)}), dict(supports={"x0": ("3",)}),
                                dict(supports={"x0": (np.float64(3.0),)}), dict(plate_t=10 ** 400),
                                dict(supports={"x0": 3}), dict(supports={"x0": None}),
                                dict(footprint=None), dict(footprint=250.0),
                                dict(footprint=(math.nan, 750.0, 250.0, 750.0))])
def test_refuses_time_counts_and_float_dofs(kw):
    with pytest.raises(ValueError):
        _patch(**kw)


def test_refuses_time_per_bay():
    with pytest.raises(ValueError):
        build_mesh(_patch(), per_bay=np.timedelta64(2))


def test_support_dofs_written_as_integers(tmp_path):
    patch = _patch(supports={"x0": (np.int64(3),), "x1": (np.int32(2), 3)})
    assert patch.supports == {"x0": (3,), "x1": (2, 3)}
    assert all(type(d) is int for dofs in patch.supports.values() for d in dofs)
    inp = write_calculix(patch, build_mesh(patch, per_bay=2), tmp_path / "s.inp").read_text()
    lines = inp.splitlines()
    assert "SUP_X0, 3, 3, 0.0" in lines and "SUP_X1, 2, 2, 0.0" in lines


# After-merge read of #6869, note 3: a girder within np.isclose's 0.01 mm of
# x = length put its own nodes into the x1 support set.
@pytest.mark.parametrize("gx", [999.98, 999.995, 999.9975, np.float64(999.995)])
def test_support_sets_hold_only_edge_plane_nodes(gx):
    # per_bay 2 (250 mm): the x1 plane holds 9 plate nodes (y half-steps
    # 0..1000 by 125) and 2 stiffener web nodes below y = 500 (z -100, -200),
    # 11 in all, as without a girder. A girder at 999.98 has its mid-side
    # line at 999.99 mm, which np.isclose(x, 1000) also took.
    mesh = build_mesh(_patch(girder_x=(gx,), girder_h=400.0, girder_t=12.0), per_bay=2)
    x1 = mesh.edge_nodes["x1"]
    assert len(x1) == 11 and all(mesh.nodes[n, 0] == 1000.0 for n in x1)


def test_y_support_sets_hold_girder_web_ends():
    # Documented choice (note 2): y0/y1 hold every node on the plane. Girder at
    # 500, depth 400, per_bay 2: y = 1000 has 9 plate nodes (x half-steps by
    # 125) and girder web nodes at z -200, -400 (corners) and -100, -300
    # (mid-sides on the edge), 13 in all; y1 = n_bays * bay_spacing for
    # NumPy integer input too.
    mesh = build_mesh(_patch(n_bays=np.int64(2), girder_x=(np.int32(500),),
                             girder_h=np.int64(400), girder_t=12.0, supports={"y1": (3,)}),
                      per_bay=2)
    y1 = mesh.edge_nodes["y1"]
    assert len(y1) == 13 and all(mesh.nodes[n, 1] == 1000.0 for n in y1)
    assert sorted({mesh.nodes[n, 2] for n in y1 if mesh.nodes[n, 0] == 500.0}) == [
        -400.0, -300.0, -200.0, -100.0, 0.0]


@pytest.mark.parametrize("kw", [
    # One ulp from an edge or another girder: the mid-side x rounds onto a
    # corner, so two nodes would share one coordinate.
    dict(girder_x=(np.nextafter(1000.0, 0.0),)),
    dict(girder_x=(np.nextafter(0.0, 1.0),)),
    dict(girder_x=(500.0, np.nextafter(500.0, 1000.0))),
])
def test_refuses_girder_planes_that_collapse_nodes(kw):
    with pytest.raises(ValueError, match="coincide"):
        build_mesh(_patch(girder_h=400.0, girder_t=12.0, **kw), per_bay=2)


# Fix round 2 of #7182, point 1: a footprint edge within 1e-3 of an element
# (per_bay 2: 250 mm, so 0.25 mm) of a bay line, girder or patch edge snaps
# onto that line, so no sliver elements and no coincident nodes.
def _min_gap(mesh):
    xs = np.unique(mesh.nodes[:, 0])
    ys = np.unique(mesh.nodes[:, 1])
    return min(np.diff(xs).min(), np.diff(ys).min())


@pytest.mark.parametrize("kw, loaded", [
    # (0.1 + 0.2) * 1000 = 300.00000000000006 against a bay line at 300.
    (dict(bay_spacing=300.0, n_bays=3, footprint=(250.0, 750.0, 0.0, (0.1 + 0.2) * 1000)),
     (250.0, 750.0, 0.0, 300.0)),
    (dict(footprint=(250.0, 750.0, 250.0, np.nextafter(500.0, 1000.0))), (250.0, 750.0, 250.0, 500.0)),
    (dict(footprint=(250.0, np.nextafter(1000.0, 0.0), 250.0, 750.0)), (250.0, 1000.0, 250.0, 750.0)),
    (dict(girder_x=(500.0,), girder_h=400.0, girder_t=12.0,
          footprint=(np.nextafter(500.0, 1000.0), 750.0, 250.0, 750.0)), (500.0, 750.0, 250.0, 750.0)),
    (dict(footprint=(250.0, 750.0, 250.0, 500.01)), (250.0, 750.0, 250.0, 500.0)),
    (dict(footprint=(np.float32(0.01), 750.0, 250.0, 750.0)), (0.0, 750.0, 250.0, 750.0)),
])
@pytest.mark.parametrize("per_bay", [2, 8])
def test_footprint_edge_near_a_grid_line_snaps_onto_it(kw, loaded, per_bay):
    mesh = build_mesh(_patch(**kw), per_bay=per_bay)
    size = _patch(**kw).bay_spacing / per_bay
    assert _min_gap(mesh) >= size / 4 - 1e-9          # no sliver: every half-step >= size / 4
    xs, ys = mesh.nodes[list(mesh.nodal_fz), 0], mesh.nodes[list(mesh.nodal_fz), 1]
    assert (xs.min(), xs.max(), ys.min(), ys.max()) == loaded
    area = (loaded[1] - loaded[0]) * (loaded[3] - loaded[2])
    assert _loaded_area(mesh) == pytest.approx(area, rel=1e-12)
    assert sum(mesh.nodal_fz.values()) == pytest.approx(-1.0e5, rel=1e-12)


def test_footprint_edge_just_beyond_the_snap_tolerance_is_kept():
    # 0.26 mm from the bay line at per_bay 2 (tolerance 0.25 mm): a grid line of its own.
    mesh = build_mesh(_patch(footprint=(250.0, 750.0, 250.0, 500.26)), per_bay=2)
    assert max(mesh.nodes[list(mesh.nodal_fz), 1]) == 500.26


def test_refuses_footprint_that_snaps_to_zero_width():
    with pytest.raises(ValueError, match="footprint"):
        build_mesh(_patch(footprint=(250.0, 750.0, 499.9, 500.1)), per_bay=2)


@pytest.mark.parametrize("bad", [None, "2", 2.0, True, np.True_, math.nan, np.timedelta64(2)])
def test_build_mesh_refuses_bad_inputs(bad):
    with pytest.raises(ValueError):
        build_mesh(_patch(), per_bay=bad)
    with pytest.raises(ValueError):
        build_mesh(bad, per_bay=2)


# #7182 round 3: on-grid footprints change too when the loaded elements differ in size.
def test_on_grid_footprint_with_off_centre_girder_loads_by_area():
    # Full patch, girder at x = 300, per_bay 2 (250 mm target): x elements 2 x 150
    # and 3 x 233.33, y elements 4 x 250. Pressure 1e5 / 1e6 = 0.1 N/mm2, so a
    # 150 x 250 element carries 3750 N and a 233.33 x 250 one 5833.33 N
    # (8 * 3750 + 12 * 5833.33 = 1e5). Mid-side (225, 250) is on two small
    # elements: 2 * -3750 / 3 = -2500 N; (416.67, 250) on two large: -3888.89 N.
    # The old equal split (1e5 / 20 = 5000 N each) gave -3333.33 N at both.
    patch = _patch(girder_x=(300.0,), girder_h=400.0, girder_t=12.0,
                   footprint=(0.0, 1000.0, 0.0, 1000.0))
    mesh = build_mesh(patch, per_bay=2)

    def force(x, y):
        (n,) = [n for n, p in enumerate(mesh.nodes) if np.allclose(p, (x, y, 0.0))]
        return mesh.nodal_fz[n]
    assert force(225.0, 250.0) == pytest.approx(-2500.0, rel=1e-12)
    assert force(300.0 + 700.0 / 6, 250.0) == pytest.approx(-2.0 * 1e5 * 700 / 3 * 250 / 1e6 / 3,
                                                            rel=1e-12)
    assert sum(mesh.nodal_fz.values()) == pytest.approx(-1.0e5, rel=1e-12)


@pytest.mark.parametrize("per_bay", [2, 4, 8])
def test_pedestal_move_zone_bends_the_loaded_footprint(per_bay):
    # Documented exception: the pedestal map moves plate nodes after the load is
    # set, so footprint edges at 150 and 350 inside the move zone of a pedestal
    # at (250, 250), r 120, end up at 130 and 370. The total is still load_n.
    mesh = build_mesh(_pedestal(footprint=(150.0, 350.0, 150.0, 350.0)), per_bay=per_bay)
    xs = mesh.nodes[list(mesh.nodal_fz), 0]
    assert xs.min() == pytest.approx(130.0, abs=1e-9) and xs.max() == pytest.approx(370.0, abs=1e-9)
    assert sum(mesh.nodal_fz.values()) == pytest.approx(-1.0e5, rel=1e-12)
