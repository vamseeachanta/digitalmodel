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
