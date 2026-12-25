"""NAFEMS LE1 MAPDL deck: offline generation checks (#6790)."""

import math
import re
from datetime import timedelta

import numpy as np
import pytest

from digitalmodel.ansys import nafems_le1_deck as le1
from digitalmodel.ansys.apdl_deck import parse_deck


def _rows(text, name):
    return [line.split(",") for line in text.splitlines() if line.startswith(name + ",")]


def _nodes(text):
    return {int(r[1]): (float(r[2]), float(r[3])) for r in _rows(text, "N")}


@pytest.mark.parametrize("element, corners", [("PLANE183", 8), ("PLANE182", 4)])
@pytest.mark.parametrize("nr", [1, 2, np.int32(4), np.int64(3)])
def test_deck_counts_point_d_and_material(tmp_path, nr, element, corners):
    text = le1.write_deck(tmp_path / "le1.dat", nr, element).read_text()
    n, nt = int(nr), 3 * int(nr)
    nodes = _nodes(text)
    if element == "PLANE183":  # no centre nodes
        expected = (2 * n + 1) * (2 * nt + 1) - n * nt
    else:
        expected = (n + 1) * (nt + 1)
    assert len(nodes) == expected
    elems = _rows(text, "E")
    assert len(elems) == n * nt and all(len(r) == 1 + corners for r in elems)
    assert {int(v) for r in elems for v in r[1:]} == set(nodes)
    assert nodes[le1.POINT_D_NODE] == (2000.0, 0.0)
    for x, y in nodes.values():  # every node lies between the two ellipses
        assert (x / 2000.0) ** 2 + (y / 1000.0) ** 2 >= 1 - 1e-9
        assert (x / 3250.0) ** 2 + (y / 2750.0) ** 2 <= 1 + 1e-9
    deck = parse_deck(text)
    assert deck.element_types == {"1": element}
    assert deck.solves == 1
    assert "KEYOPT,1,3,3" in text  # plane stress with thickness
    assert ("KEYOPT,1,1,2" in text) == (element == "PLANE182")  # enhanced strain
    assert "MP,EX,1,210000.0" in text and "MP,PRXY,1,0.3" in text
    assert "SECTYPE,1,PLANE" in text and "SECDATA,100.0" in text
    assert f"*GET,SYYD,NODE,{le1.POINT_D_NODE},S,Y" in text


@pytest.mark.parametrize("element", le1.ELEMENTS)
def test_symmetry_and_outer_pressure(tmp_path, element):
    nr = 2
    text = le1.write_deck(tmp_path / "le1.dat", nr, element).read_text()
    nodes = _nodes(text)
    fixed = {(int(r[1]), r[2]) for r in _rows(text, "D")}
    assert {k for k, d in fixed if d == "UY"} == {k for k, p in nodes.items() if p[1] == 0.0}
    assert {k for k, d in fixed if d == "UX"} == {k for k, p in nodes.items() if p[0] == 0.0}
    loads = _rows(text, "SFE")
    assert len(loads) == 3 * nr
    elems = {i + 1: [int(v) for v in r[1:]] for i, r in enumerate(_rows(text, "E"))}
    for r in loads:
        assert r[2:] == ["2", "PRES", "0", "-10.0"]  # face 2 (J-K), outward 10 MPa
        j, k = elems[int(r[1])][1:3]
        for node in (j, k):
            x, y = nodes[node]
            assert (x / 3250.0) ** 2 + (y / 2750.0) ** 2 == pytest.approx(1.0, abs=1e-12)


def test_deck_hash_is_stable_and_tracks_content(tmp_path):
    a = le1.write_deck(tmp_path / "a.dat", 2)
    b = le1.write_deck(tmp_path / "b.dat", 2)
    c = le1.write_deck(tmp_path / "c.dat", 2, "PLANE182")
    assert re.fullmatch(r"[0-9a-f]{64}", le1.deck_sha256(a))
    assert le1.deck_sha256(a) == le1.deck_sha256(b) != le1.deck_sha256(c)


@pytest.mark.parametrize("bad", [True, np.bool_(True), 2.0, float("nan"), None, "4",
                                 1 + 0j, timedelta(1), np.ma.masked])
def test_refuses_non_integer_radial(tmp_path, bad):
    with pytest.raises(TypeError):
        le1.write_deck(tmp_path / "le1.dat", bad)


@pytest.mark.parametrize("bad", [0, -1, 33, np.int32(0)])
def test_refuses_out_of_range_radial(tmp_path, bad):
    with pytest.raises(ValueError):
        le1.write_deck(tmp_path / "le1.dat", bad)


@pytest.mark.parametrize("bad", ["plane183", "PLANE42", "", None, True, float("nan"), 183,
                                 timedelta(1)])
def test_refuses_unknown_element(tmp_path, bad):
    with pytest.raises(ValueError):
        le1.write_deck(tmp_path / "le1.dat", 1, bad)


def test_reads_point_d_stress_and_error(tmp_path):
    out = tmp_path / "le1_syy_d.txt"
    out.write_text("  0.936570000000000E+02\n")
    assert le1.read_point_d_stress(out) == pytest.approx(93.657)
    assert le1.relative_error(92.7) == 0.0
    assert le1.relative_error(92.7 * 1.02) == pytest.approx(0.02)
    for bad in ("", "nan\n", "abc\n", "inf\n"):
        out.write_text(bad)
        with pytest.raises(ValueError):
            le1.read_point_d_stress(out)
    assert math.isclose(le1.REFERENCE_STRESS, 92.7)


@pytest.mark.parametrize("bad", [True, np.bool_(False), float("nan"), None, "92.7", 1 + 0j,
                                 timedelta(1), np.ma.masked])
def test_relative_error_refuses_non_finite_or_non_real(bad):
    with pytest.raises((TypeError, ValueError)):
        le1.relative_error(bad)
