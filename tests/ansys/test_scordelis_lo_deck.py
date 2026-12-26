"""Scordelis-Lo roof MAPDL deck: offline generation checks (#6790)."""

import math
import re
from datetime import timedelta

import numpy as np
import pytest

from digitalmodel.ansys import scordelis_lo_deck as sl
from digitalmodel.ansys.apdl_deck import parse_deck


def _rows(text, name):
    return [line.split(",") for line in text.splitlines() if line.startswith(name + ",")]


@pytest.mark.parametrize("element, corners", [("SHELL281", 8), ("SHELL181", 4)])
@pytest.mark.parametrize("q", [1, 4, np.int32(2), np.int64(3)])
def test_deck_counts_tip_and_load(tmp_path, q, element, corners):
    text = sl.write_deck(tmp_path / "roof.dat", q, element).read_text()
    n = 2 * int(q)
    nodes = {int(r[1]): tuple(float(v) for v in r[2:5]) for r in _rows(text, "N")}
    side = 2 * n + 1 if element == "SHELL281" else n + 1
    expected = side**2 - (n * n if element == "SHELL281" else 0)  # 281: no centre nodes
    assert len(nodes) == expected
    elems = _rows(text, "E")
    assert len(elems) == n * n and all(len(r) == 1 + corners for r in elems)
    assert {int(v) for r in elems for v in r[1:]} == set(nodes)
    angle = math.radians(40.0)
    assert nodes[sl.tip_node(q, element)] == pytest.approx(
        (0.0, 25 * math.sin(angle), 25 * math.cos(angle)), abs=1e-9)
    assert all(math.hypot(p[1], p[2]) == pytest.approx(25.0, rel=1e-12) for p in nodes.values())
    deck = parse_deck(text)
    assert deck.element_types == {"1": element}
    assert deck.acel == [(0.0, 0.0, 1.0)]  # gravity 1 acting in -Z
    assert deck.solves == 1
    assert "MP,DENS,1,360.0" in text  # 90 per unit area / thickness 0.25
    assert "MP,EX,1,432000000.0" in text and "MP,PRXY,1,0.0" in text
    assert "SECDATA,0.25" in text
    assert f"*GET,TIPUZ,NODE,{sl.tip_node(q, element)},U,Z" in text
    assert ("KEYOPT,1,3,2" in text) == (element == "SHELL181")


@pytest.mark.parametrize("element", sl.ELEMENTS)
def test_diaphragms_hold_both_ends_and_anchor_crown(tmp_path, element):
    text = sl.write_deck(tmp_path / "roof.dat", 2, element).read_text()
    nodes = {int(r[1]): tuple(float(v) for v in r[2:5]) for r in _rows(text, "N")}
    fixed = {(int(r[1]), r[2]) for r in _rows(text, "D")}
    ends = {k for k, p in nodes.items() if abs(p[0]) == 25.0}
    assert {k for k, dof in fixed if dof in ("UY", "UZ")} == ends
    assert {(k, dof) for k, dof in fixed if k in ends} == {(k, d) for k in ends for d in ("UY", "UZ")}
    anchor = [(k, dof) for k, dof in fixed if dof == "UX"]
    assert len(anchor) == 1 and nodes[anchor[0][0]] == pytest.approx((0.0, 0.0, 25.0))


def test_deck_hash_is_stable_and_tracks_content(tmp_path):
    a = sl.write_deck(tmp_path / "a.dat", 4)
    b = sl.write_deck(tmp_path / "b.dat", 4)
    c = sl.write_deck(tmp_path / "c.dat", 4, "SHELL181")
    assert re.fullmatch(r"[0-9a-f]{64}", sl.deck_sha256(a))
    assert sl.deck_sha256(a) == sl.deck_sha256(b) != sl.deck_sha256(c)


@pytest.mark.parametrize("bad", [True, np.bool_(True), 2.0, float("nan"), None, "4",
                                 1 + 0j, timedelta(1), np.ma.masked])
def test_refuses_non_integer_divisions(tmp_path, bad):
    with pytest.raises(TypeError):
        sl.write_deck(tmp_path / "roof.dat", bad)
    with pytest.raises(TypeError):
        sl.tip_node(bad)


@pytest.mark.parametrize("bad", [0, -1, 33, np.int32(0)])
def test_refuses_out_of_range_divisions(tmp_path, bad):
    with pytest.raises(ValueError):
        sl.write_deck(tmp_path / "roof.dat", bad)


@pytest.mark.parametrize("bad", ["shell281", "SHELL63", "", None, True, float("nan"), 281,
                                 timedelta(1)])
def test_refuses_unknown_element(tmp_path, bad):
    with pytest.raises(ValueError):
        sl.write_deck(tmp_path / "roof.dat", 1, bad)
    with pytest.raises(ValueError):
        sl.tip_node(1, bad)


def test_reads_tip_deflection_and_error(tmp_path):
    out = tmp_path / "scordelis_tip.txt"
    out.write_text(" -0.301920000000000E+00\n")
    assert sl.read_tip_deflection(out) == pytest.approx(0.30192)
    assert sl.relative_error(0.3024) == 0.0
    assert sl.relative_error(0.3024 * 1.02) == pytest.approx(0.02)
    for bad in ("", "nan\n", "abc\n"):
        out.write_text(bad)
        with pytest.raises(ValueError):
            sl.read_tip_deflection(out)
