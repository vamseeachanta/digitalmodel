"""Scordelis-Lo roof deck: offline generation checks and optional native ccx run (#6790)."""

import math
import os
import re
import shutil
import subprocess
from datetime import timedelta

import numpy as np
import pytest

from digitalmodel.solvers.calculix import scordelis_lo as sl


def _nodes(text):
    block = text.split("*NODE\n", 1)[1].split("*ELEMENT", 1)[0]
    rows = [line.split(",") for line in block.strip().splitlines()]
    return {int(r[0]): tuple(float(v) for v in r[1:]) for r in rows}


@pytest.mark.parametrize("q", [1, 4, np.int32(2), np.int64(3)])
def test_deck_counts_and_tip_location(tmp_path, q):
    text = sl.write_deck(tmp_path / "roof.inp", q).read_text()
    n = 2 * int(q)
    nodes = _nodes(text)
    assert len(nodes) == (2 * n + 1) ** 2 - n * n
    elements = text.split("ELSET=EALL\n", 1)[1].split("*NSET", 1)[0].strip().splitlines()
    assert len(elements) == n * n
    assert all(len(row.split(",")) == 9 for row in elements)
    x, y, z = nodes[sl.tip_node(q)]
    angle = math.radians(40.0)
    assert (x, y, z) == pytest.approx((0.0, 25 * math.sin(angle), 25 * math.cos(angle)), abs=1e-12)
    assert all(math.hypot(p[1], p[2]) == pytest.approx(25.0) for p in nodes.values())
    assert "0.25\n" in text and "432000000.0, 0.0" in text and "\n360.0\n" in text


def test_diaphragms_hold_both_ends_only(tmp_path):
    text = sl.write_deck(tmp_path / "roof.inp", 2).read_text()
    nodes = _nodes(text)
    members = re.search(r"NSET=DIAPHRAGM\n(.*?)\*", text, re.S).group(1).split()
    xs = {nodes[int(m.rstrip(","))][0] for m in members}
    assert xs == {-25.0, 25.0}
    assert len(members) == 2 * 9


@pytest.mark.parametrize("bad", [True, np.bool_(True), 2.0, float("nan"), None, "4",
                                 1 + 0j, timedelta(1), np.ma.masked])
def test_refuses_non_integer_divisions(tmp_path, bad):
    with pytest.raises(TypeError):
        sl.write_deck(tmp_path / "roof.inp", bad)
    with pytest.raises(TypeError):
        sl.tip_node(bad)


@pytest.mark.parametrize("bad", [0, -1, 33, np.int32(0)])
def test_refuses_out_of_range_divisions(tmp_path, bad):
    with pytest.raises(ValueError):
        sl.write_deck(tmp_path / "roof.inp", bad)


def test_reads_tip_deflection_and_error(tmp_path):
    dat = tmp_path / "roof.dat"
    dat.write_text(" displacements (vx,vy,vz) for set TIP and time  0.1000000E+01\n\n"
                   "      2145 -2.077238E-13 -1.591886E-01 -3.019209E-01\n")
    assert sl.read_tip_deflection(dat) == pytest.approx(0.3019209)
    assert sl.relative_error(0.3024) == 0.0
    assert sl.relative_error(0.3024 * 1.02) == pytest.approx(0.02)
    dat.write_text("no block\n")
    with pytest.raises(ValueError):
        sl.read_tip_deflection(dat)


@pytest.mark.skipif(shutil.which("ccx") is None, reason="NOT RUN: open-source ccx absent")
def test_native_fine_mesh_within_two_percent(tmp_path):
    """Fine mesh of the ladder (16 S8R per quarter edge) against 0.3024, band 2 %."""
    q = sl.MESH_LADDER[-1]
    deck = sl.write_deck(tmp_path / "roof.inp", q)
    run = subprocess.run([shutil.which("ccx"), "-i", deck.stem], cwd=tmp_path,
                         capture_output=True, text=True, timeout=120,
                         env={**os.environ, "OMP_NUM_THREADS": "1"})
    assert run.returncode == 0 and "*ERROR" not in run.stdout, run.stdout[-2000:]
    error = sl.relative_error(sl.read_tip_deflection(tmp_path / "roof.dat"))
    assert abs(error) <= sl.PASS_BAND, error
