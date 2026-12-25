"""NAFEMS LE1 deck: offline generation checks and optional native ccx run (#6790)."""

import math
import shutil
import subprocess
from datetime import timedelta

import numpy as np
import pytest

from digitalmodel.solvers.calculix import nafems_le1 as le1


def _nodes(text):
    block = text.split("*NODE\n", 1)[1].split("*ELEMENT", 1)[0]
    rows = [line.split(",") for line in block.strip().splitlines()]
    return {int(r[0]): tuple(float(v) for v in r[1:]) for r in rows}


def _set(text, card):
    body = text.split(card + "\n", 1)[1].split("*", 1)[0]
    return [int(m.rstrip(",")) for m in body.split()]


def _elements(text):
    body = text.split("ELSET=EALL\n", 1)[1].split("*NSET", 1)[0].strip().splitlines()
    return {int(r.split(",")[0]): [int(v) for v in r.split(",")[1:]] for r in body}


@pytest.mark.parametrize("nr", [1, 4, np.int32(2), np.int64(3)])
def test_deck_counts_and_point_d(tmp_path, nr):
    text = le1.write_deck(tmp_path / "le1.inp", nr).read_text()
    nr = int(nr)
    nt = 3 * nr
    nodes = _nodes(text)
    assert len(nodes) == (2 * nr + 1) * (2 * nt + 1) - nr * nt
    elements = _elements(text)
    assert len(elements) == nr * nt and all(len(v) == 8 for v in elements.values())
    assert nodes[le1.POINT_D_NODE] == (2000.0, 0.0)
    assert "100.0\n" in text and "210000.0, 0.3" in text and "OUTER, P2, -10.0" in text


def test_boundaries_and_loaded_face_on_their_curves(tmp_path):
    text = le1.write_deck(tmp_path / "le1.inp", 2).read_text()
    nodes, elements = _nodes(text), _elements(text)
    assert {nodes[n][1] for n in _set(text, "*NSET, NSET=YSYM")} == {0.0}
    assert {nodes[n][0] for n in _set(text, "*NSET, NSET=XSYM")} == {0.0}
    outer = _set(text, "*ELSET, ELSET=OUTER")
    assert len(outer) == 6
    for e in outer:  # face 2 of a CPS8 runs node 2 -> node 6 -> node 3
        for n in (elements[e][1], elements[e][5], elements[e][2]):
            x, y = nodes[n]
            assert (x / 3250.0) ** 2 + (y / 2750.0) ** 2 == pytest.approx(1.0)
    for e, conn in elements.items():  # counter-clockwise corners: positive area
        xy = [nodes[n] for n in conn[:4]]
        area = sum(xy[k][0] * xy[k - 3][1] - xy[k - 3][0] * xy[k][1] for k in range(4))
        assert area > 0, e


@pytest.mark.parametrize("bad", [True, np.bool_(True), 2.0, float("nan"), None, "4",
                                 1 + 0j, timedelta(1), np.ma.masked])
def test_refuses_non_integer_radial(tmp_path, bad):
    with pytest.raises(TypeError):
        le1.write_deck(tmp_path / "le1.inp", bad)


@pytest.mark.parametrize("bad", [0, -1, 33, np.int32(0)])
def test_refuses_out_of_range_radial(tmp_path, bad):
    with pytest.raises(ValueError):
        le1.write_deck(tmp_path / "le1.inp", bad)


def test_docstring_licences_match_the_cited_sources():
    """FEATool is under the Precise Simulation licence, not MIT (#6909 read)."""
    doc = " ".join(le1.__doc__.split())
    assert "both MIT" not in doc
    assert "axia-fem gen_nafems.py, MIT;" in doc
    assert "FEATool ex_planestress5.m, Precise Simulation licence;" in doc


def test_reads_point_d_stress_and_error(tmp_path):
    def rec(node, values):
        return " -1" + f"{node:10d}" + "".join(f"{v:12.5E}" for v in values)

    (tmp_path / "le1.frd").write_text("\n".join([
        " -4  STRESS      6    1",
        rec(1, [4.1, 93.6568, 0.0, -1.2, 0.0, 0.0]),
        rec(2, [9.0, 70.0, 0.0, 0.0, 0.0, 0.0]),
        " -3", ""]))
    assert le1.read_point_d_stress(tmp_path, "le1") == pytest.approx(93.6568)
    assert le1.relative_error(92.7) == 0.0
    assert le1.relative_error(92.7 * 1.02) == pytest.approx(0.02)
    (tmp_path / "le1.frd").write_text(" -4  STRESS      6    1\n"
                                      + rec(2, [0.0] * 6) + "\n -3\n")
    with pytest.raises(KeyError):
        le1.read_point_d_stress(tmp_path, "le1")


@pytest.mark.skipif(shutil.which("ccx") is None, reason="NOT RUN: open-source ccx absent")
def test_native_fine_mesh_within_two_percent(tmp_path):
    """Fine mesh of the ladder (8 x 24 CPS8) against 92.7 MPa, band 2 %."""
    deck = le1.write_deck(tmp_path / "le1.inp", le1.MESH_LADDER[-1])
    run = subprocess.run([shutil.which("ccx"), "-i", deck.stem], cwd=tmp_path,
                         capture_output=True, text=True, timeout=120,
                         env={"OMP_NUM_THREADS": "1"})
    assert run.returncode == 0 and "*ERROR" not in run.stdout, run.stdout[-2000:]
    error = le1.relative_error(le1.read_point_d_stress(tmp_path, "le1"))
    assert math.isfinite(error) and abs(error) <= le1.PASS_BAND, error
