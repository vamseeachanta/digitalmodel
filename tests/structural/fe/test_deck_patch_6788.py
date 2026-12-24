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
                                dict(footprint=(600.0, 610.0, 600.0, 610.0)),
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
