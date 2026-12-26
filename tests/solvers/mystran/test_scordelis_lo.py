"""Scordelis-Lo roof MYSTRAN deck: offline generation checks and optional native run (#6790)."""

import math
import subprocess
from datetime import timedelta

import numpy as np
import pytest

from digitalmodel.solvers.mystran import scordelis_lo as sl
from digitalmodel.solvers.mystran.fem_chain import find_mystran


def _cards(text, name):
    return [line.split(",") for line in text.splitlines() if line.startswith(name + ",")]


@pytest.mark.parametrize("q", [1, 4, np.int32(2), np.int64(3)])
def test_deck_counts_tip_and_total_load(tmp_path, q):
    text = sl.write_deck(tmp_path / "roof.bdf", q).read_text()
    n = 2 * int(q)
    grids = {int(c[1]): tuple(float(v) for v in c[3:6]) for c in _cards(text, "GRID")}
    assert len(grids) == (n + 1) ** 2
    assert len(_cards(text, "CQUAD4")) == n * n
    angle = math.radians(40.0)
    assert grids[sl.tip_grid(q)] == pytest.approx(
        (0.0, 25 * math.sin(angle), 25 * math.cos(angle)), abs=1e-6)
    assert all(math.hypot(p[1], p[2]) == pytest.approx(25.0, rel=1e-7) for p in grids.values())
    forces = _cards(text, "FORCE")
    assert len(forces) == (n + 1) ** 2
    assert all(c[5:8] == ["0.0", "0.0", "-1.0"] for c in forces)
    # 90 per unit area over 50 x 25 x 80 deg of roof = 157 079.63
    assert sum(float(c[4]) for c in forces) == pytest.approx(90 * 50 * 25 * math.radians(80))
    assert "PARAM,QUAD4TYP,MITC4" in text
    assert "PSHELL,1,1,0.25,1,,1" in text and "MAT1,1,4.32E+08,,0.0,0.0" in text


def test_diaphragms_hold_both_ends_only(tmp_path):
    text = sl.write_deck(tmp_path / "roof.bdf", 2).read_text()
    grids = {int(c[1]): float(c[3]) for c in _cards(text, "GRID")}
    held = [int(g) for c in _cards(text, "SPC1") if c[2] == "23" for g in c[3:]]
    assert {grids[g] for g in held} == {-25.0, 25.0}
    assert len(held) == 2 * 5
    anchor = [c for c in _cards(text, "SPC1") if c[2] == "1"]
    assert anchor == [["SPC1", "1", "1", str(sl.tip_grid(2) - 2)]]  # crown, mid-span


@pytest.mark.parametrize("element", sl.QUAD4_TYPES)
def test_element_choice_is_written(tmp_path, element):
    text = sl.write_deck(tmp_path / "roof.bdf", 1, element).read_text()
    assert f"PARAM,QUAD4TYP,{element}\n" in text


@pytest.mark.parametrize("bad", [True, np.bool_(True), 2.0, float("nan"), None, "4",
                                 1 + 0j, timedelta(1), np.ma.masked])
def test_refuses_non_integer_divisions(tmp_path, bad):
    with pytest.raises(TypeError):
        sl.write_deck(tmp_path / "roof.bdf", bad)
    with pytest.raises(TypeError):
        sl.tip_grid(bad)


@pytest.mark.parametrize("bad", [0, -1, 33, np.int32(0)])
def test_refuses_out_of_range_divisions(tmp_path, bad):
    with pytest.raises(ValueError):
        sl.write_deck(tmp_path / "roof.bdf", bad)


@pytest.mark.parametrize("bad", ["mitc4", "CQUAD8", "", None, True, float("nan"), 4,
                                 np.str_("QUAD4"), timedelta(1)])
def test_refuses_unknown_element(tmp_path, bad):
    with pytest.raises(ValueError):
        sl.write_deck(tmp_path / "roof.bdf", 1, bad)


F06 = """
                                                       D I S P L A C E M E N T S
                                              (in global coordinate system at each grid)
           GRID     COORD      T1            T2            T3            R1            R2            R3
                     SYS
              5        0  0.0          -5.316311E-15  5.078957E-02  3.627983E-15 -1.077544E-14 -1.541078E-13
              6        0 -1.110223E-16 -1.676921E-01 -3.047079E-01  1.020000E-02  0.0           0.0
"""


def test_reads_tip_deflection_and_error(tmp_path):
    f06 = tmp_path / "roof.F06"
    f06.write_text(F06)
    assert sl.tip_grid(1) == 6
    assert sl.read_tip_deflection(f06, 1) == pytest.approx(0.3047079)
    assert sl.relative_error(0.3024) == 0.0
    assert sl.relative_error(0.3024 * 1.02) == pytest.approx(0.02)
    with pytest.raises(ValueError, match="no tip"):
        sl.read_tip_deflection(f06, 2)
    f06.write_text(F06 + " *ERROR  : something failed\n")
    with pytest.raises(ValueError, match="MYSTRAN errors"):
        sl.read_tip_deflection(f06, 1)


@pytest.mark.skipif(find_mystran() is None, reason="NOT RUN: MYSTRAN absent")
def test_native_fine_mesh_within_two_percent(tmp_path):
    """Fine mesh of the ladder (16 CQUAD4 MITC4 per quarter edge) against 0.3024, band 2 %."""
    q = sl.MESH_LADDER[-1]
    deck = sl.write_deck(tmp_path / "roof.bdf", q)
    run = subprocess.run([find_mystran(), deck.name], cwd=tmp_path,
                         capture_output=True, text=True, timeout=300)
    assert run.returncode == 0 and "FATAL" not in run.stdout.upper(), run.stdout[-2000:]
    f06 = next(tmp_path.glob("roof.[Ff]06"))
    error = sl.relative_error(sl.read_tip_deflection(f06, q))
    assert abs(error) <= sl.PASS_BAND, error
