"""Portal frame benchmark (#4180): PyNite against CalculiX 2.21 within TOLERANCE.

The recorded CalculiX values are checked against PyNite in the gate; with
``ccx`` on PATH the deck is solved again and must reproduce them.
"""

import math
import os
import shutil
import subprocess

import numpy as np
import pytest

from digitalmodel.solvers.pynite import portal_benchmark as pb


def test_pynite_agrees_with_recorded_calculix():
    pytest.importorskip("Pynite")
    gaps = pb.relative_gaps(pb.solve_pynite(), pb.CALCULIX_2_21)
    assert len(gaps) == 6
    assert all(abs(g) <= pb.TOLERANCE for g in gaps.values()), gaps  # NaN fails
    # Recorded measured gaps (PyNite - CalculiX) / |CalculiX|.
    assert gaps[("K1", "DX")] == pytest.approx(1.2992e-3, rel=1e-3)
    assert gaps[("M", "DY")] == pytest.approx(4.0393e-3, rel=1e-3)


def test_tolerance_refuses_a_coarse_mesh():
    """At 8 elements per member CalculiX 2.21 gave K1 DX 1.496544e-3 m: 2.1 % off."""
    pytest.importorskip("Pynite")
    coarse = {**pb.CALCULIX_2_21, "K1": (1.496544e-03, -3.490966e-06)}
    gaps = pb.relative_gaps(pb.solve_pynite(), coarse)
    assert gaps[("K1", "DX")] > pb.TOLERANCE


def test_knee_knots_allow_expansion():
    # CalculiX 2.21, K2 nodes 3612 and 3615 across the section in Z.
    strain = (3.84268e-8 - (-3.98156e-8)) / pb.SIDE
    assert strain == pytest.approx(3.91212e-7)
    assert "uniform expansion" in pb.__doc__
    assert "rigid knot" not in pb.__doc__


def test_shear_estimate_in_docstring():
    shear = abs(pb.MID_LOAD) * pb.SPAN / (4 * (5 / 6) * pb.YOUNG / 2.6 * pb.SIDE**2)
    assert shear == pytest.approx(1.11e-5, rel=5e-3)
    assert shear / 1.412400e-3 == pytest.approx(0.0079, rel=1e-2)


@pytest.mark.parametrize("count", [1, 2, np.int32(3), 4.0, pb.MAX_PER_MEMBER])
def test_deck_layout(tmp_path, count):
    text = pb.write_calculix(tmp_path, count).read_text(encoding="utf-8")
    n = int(count)
    nodes = text.split("*NODE\n")[1].split("*")[0].strip().splitlines()
    assert len(nodes) == 8 * n + 1
    coords = {int(r.split(",")[0]): [float(v) for v in r.split(",")[1:]] for r in nodes}
    for i, (x, y) in enumerate(pb.KEY_NODES.values()):  # first, joints and last node
        assert f"*NSET, NSET={list(pb.KEY_NODES)[i]}\n{2 * n * i + 1}\n" in text
        assert coords[2 * n * i + 1] == pytest.approx([x, y, 0.0], abs=1e-12)
    elements = text.split("*ELEMENT, TYPE=B32R, ELSET=EBEAM_B32R\n")[1].split("*")[0]
    assert len(elements.strip().splitlines()) == 4 * n
    assert "*CLOAD\nK1, 1, 10000.0\n*CLOAD\nM, 2, -20000.0\n" in text
    assert text.count("*NODE PRINT") == 3


@pytest.mark.parametrize("bad", [0, 0.999999, -2, 2.5, 1025, 1e300, True,
                                 np.bool_(True), float("nan"),
                                 None, "8", 1j, np.ma.masked, np.timedelta64(1, "s")])
def test_deck_refuses_bad_element_count(tmp_path, bad):
    with pytest.raises((TypeError, ValueError)):
        pb.write_calculix(tmp_path, bad)


DAT = "\n displacements (vx,vy,vz) for set {0} and time  0.1E+01\n\n  {1} {2} {3} 0.0\n\n"


def _dat(rows):
    return "".join(DAT.format(k, i, *v) for i, (k, v) in enumerate(rows.items()))


def test_read_calculix_round_trip():
    assert pb.read_calculix(_dat(pb.CALCULIX_2_21)) == pb.CALCULIX_2_21


@pytest.mark.parametrize("text", [
    _dat({"K1": (1.0, 2.0), "M": (1.0, 2.0)}),  # K2 missing
    _dat({"K1": (1.0, 2.0), "M": (1.0, 2.0), "K2": (1.0, 2.0)}) * 2,  # duplicated
    _dat({"K1": (1.0, "nan"), "M": (1.0, 2.0), "K2": (1.0, 2.0)}),
    _dat({"K1": (1.0, 2.0), "M": (1.0, 2.0), "K2": (1.0, 2.0)}).replace(" 0.0\n", "\n"),
    # vz is checked too: CalculiX writes NaN when a solve breaks down (#7441 read).
    _dat({"K1": (1.0, 2.0), "M": (1.0, 2.0), "K2": (1.0, 2.0)}).replace(" 0.0\n", " NaN\n", 1),
    _dat({"K1": (1.0, 2.0), "M": (1.0, 2.0), "K2": (1.0, 2.0)}).replace(" 0.0\n", " -Infinity\n"),
    _dat({"K1": (1.0, 2.0), "M": (1.0, 2.0), "K2": (1.0, 2.0)}).replace(" 0.0\n", " x\n", 1),
    # Python float() reads these, a Fortran E or D field never holds them.
    _dat({"K1": (1.0, "1.0E+999"), "M": (1.0, 2.0), "K2": (1.0, 2.0)}),  # overflows to inf
    _dat({"K1": (1.0, "1_0"), "M": (1.0, 2.0), "K2": (1.0, 2.0)}),
    _dat({"K1": (1.0, "\u0661.0"), "M": (1.0, 2.0), "K2": (1.0, 2.0)}),
    _dat({"K1": (1.0, "0x1p-3"), "M": (1.0, 2.0), "K2": (1.0, 2.0)}),
    _dat({"K1": (1.0, 2.0), "M": (1.0, 2.0), "K2": (1.0, 2.0)}).replace("  0 ", "  K1 "),
    "", None, b"", 1.0,
])
def test_read_calculix_refuses_malformed(text):
    with pytest.raises(ValueError):
        pb.read_calculix(text)


def test_read_calculix_reads_fortran_layout():
    """ccx 2.21 printout.f format 100 rows, (i10,1p,3(1x,e13.6)), D exponents and CRLF."""
    rows = "".join(f"\r\n displacements (vx,vy,vz) for set {k} and time  0.1000000E+01\r\n \r\n"
                   f"{n:10d} {dx: 13.6E} {dy: 13.6E} {0.0: 13.6E}\r\n"
                   for n, (k, (dx, dy)) in zip((129, 257, 385), pb.CALCULIX_2_21.items()))
    assert pb.read_calculix(rows) == pb.CALCULIX_2_21
    assert pb.read_calculix(rows.replace("E-", "D-")) == pb.CALCULIX_2_21


@pytest.mark.skipif(shutil.which("ccx") is None, reason="CalculiX ccx not on PATH")
def test_native_calculix_reproduces_record(tmp_path):
    banner = subprocess.run(["ccx", "-v"], capture_output=True, text=True, timeout=60)
    if "Version 2.21" not in banner.stdout + banner.stderr:
        pytest.skip("Record is for CalculiX 2.21")
    path = pb.write_calculix(tmp_path)
    run = subprocess.run(["ccx", "-i", path.stem], cwd=tmp_path, capture_output=True,
                         text=True, timeout=120, env={**os.environ, "OMP_NUM_THREADS": "1"})
    assert run.returncode == 0 and "*ERROR" not in run.stdout.upper()
    solved = pb.read_calculix(path.with_suffix(".dat").read_text(encoding="utf-8"))
    for name, values in pb.CALCULIX_2_21.items():
        for got, want in zip(solved[name], values):
            assert math.isclose(got, want, rel_tol=1e-5), (name, got, want)


# Frame3DD 20140514+ as the third reference (#4180).
SHEAR_GAP_M_DY = -5.6716e-3  # (Frame3DD shear - CalculiX) / |CalculiX|, midspan DY


def test_pynite_matches_recorded_frame3dd_bending():
    """Both are exact Euler-Bernoulli frame solutions: only print rounding differs."""
    pytest.importorskip("Pynite")
    pynite = pb.solve_pynite()
    for name, (dx, dy) in pb.FRAME3DD_20140514["bending"].items():
        assert pynite[name][0] == pytest.approx(dx, abs=5e-10)  # m, half the 1e-9 m print step
        assert pynite[name][1] == pytest.approx(dy, abs=5e-10)


def test_frame3dd_shear_agrees_with_calculix():
    """With shear deformation Frame3DD sits within TOLERANCE of CalculiX B32R."""
    gaps = pb.relative_gaps(pb.FRAME3DD_20140514["shear"], pb.CALCULIX_2_21)
    assert all(abs(g) <= pb.TOLERANCE for g in gaps.values()), gaps  # NaN fails
    assert gaps[("M", "DY")] == pytest.approx(SHEAR_GAP_M_DY, rel=1e-2)


@pytest.mark.parametrize("deformation", ["bending", "shear"])
def test_frame3dd_deck_layout(tmp_path, deformation):
    text = pb.write_frame3dd(tmp_path, deformation).read_text(encoding="utf-8")
    rows = [r.split("#")[0].split() for r in text.splitlines()[1:]]
    rows = [r for r in rows if r]
    assert rows[0] == ["5"]
    assert [float(v) for v in rows[1]] == [1, 0, 0, 0, 0]  # first node B1
    assert [float(v) for v in rows[5]] == [5, 6000, 0, 0, 0]  # last node B2, mm
    assert rows[6:9] == [["2"], ["1"] + ["1"] * 6, ["5"] + ["1"] * 6]
    assert rows[9] == ["4"] and rows[10][:3] == ["1", "1", "2"]
    assert rows[13][:3] == ["4", "4", "5"]  # last element
    assert float(rows[10][3]) == 40000.0 and float(rows[10][9]) == 210000.0
    assert rows[14] == [{"bending": "0", "shear": "1"}[deformation]]
    assert "  2 10000.0 0 0 0 0 0\n" in text and "  3 0 -20000.0 0 0 0 0\n" in text


@pytest.mark.parametrize("bad", ["Shear", "", None, True, np.bool_(False), 1, np.int32(0), 0.0,
                                 float("nan"), 1j, np.ma.masked, b"shear"])
def test_frame3dd_deck_refuses_bad_deformation(tmp_path, bad):
    with pytest.raises(ValueError):
        pb.write_frame3dd(tmp_path, bad)


OUT = ("N O D E   D I S P L A C E M E N T S  \t\t\t\t\t(global)\n"
       "  Node    X-dsp       Y-dsp       Z-dsp       X-rot       Y-rot       Z-rot\n"
       "{rows}F R A M E   E L E M E N T   E N D   F O R C E S\t\t\t\t(local)\n")
ROW = "     {0}    {1:11.6f} {2:11.6f}    0.0         0.0         0.0        -0.000411\n"


def _out(rows):
    return OUT.format(rows="".join(ROW.format(n, *v) for n, v in rows))


def test_read_frame3dd_round_trip():
    record = pb.FRAME3DD_20140514["shear"]
    text = _out([(i + 2, (dx * 1e3, dy * 1e3)) for i, (dx, dy) in enumerate(record.values())])
    for name, (dx, dy) in pb.read_frame3dd(text).items():
        assert math.isclose(dx, record[name][0], rel_tol=1e-9)
        assert math.isclose(dy, record[name][1], rel_tol=1e-9)


@pytest.mark.parametrize("text", [
    _out([(2, (1.0, 2.0)), (3, (1.0, 2.0))]),  # K2 missing
    _out([(2, (1.0, 2.0)), (3, (1.0, 2.0)), (4, (1.0, 2.0))]) * 2,  # two load cases
    _out([(2, (1.0, 2.0)), (3, (1.0, 2.0)), (4, (1.0, 2.0)), (4, (1.0, 2.0))]),
    _out([(2, (1.0, float("nan"))), (3, (1.0, 2.0)), (4, (1.0, 2.0))]),
    _out([(2, (1.0, 2.0)), (3, (1.0, 2.0)), (4, (1.0, 2.0))]).replace("-0.000411", ""),
    _out([(2, (1.0, 2.0)), (3, (1.0, 2.0)), (4, (1.0, 2.0))]).replace("1.000000", "x", 1),
    _out([(2, (1.0, float("inf"))), (3, (1.0, 2.0)), (4, (1.0, 2.0))]),
    # The four unread fields (Z-dsp and the rotations) are checked too (#7441 read).
    _out([(2, (1.0, 2.0)), (3, (1.0, 2.0)), (4, (1.0, 2.0))]).replace("-0.000411", "nan", 1),
    _out([(2, (1.0, 2.0)), (3, (1.0, 2.0)), (4, (1.0, 2.0))]).replace("0.0 ", "inf ", 1),
    _out([(2, (1.0, 2.0)), (3, (1.0, 2.0)), (4, (1.0, 2.0))]).replace("-0.000411", "-0.00_0411"),
    _out([(2, (1.0, 2.0)), (3, (1.0, 2.0)), (4, (1.0, 2.0))]).replace("1.000000", "1_000", 1),
    _out([(2, (1.0, 2.0)), (3, (1.0, 2.0)), (4, (1.0, 2.0))]).replace("-0.000411", "1e999", 1),
    "", None, b"", 1.0,
])
def test_read_frame3dd_refuses_malformed(text):
    with pytest.raises(ValueError):
        pb.read_frame3dd(text)


@pytest.mark.skipif(shutil.which("frame3dd") is None, reason="Frame3DD not on PATH")
@pytest.mark.parametrize("deformation", ["bending", "shear"])
def test_native_frame3dd_reproduces_record(tmp_path, deformation):
    path = pb.write_frame3dd(tmp_path, deformation)
    out = tmp_path / "portal.out"
    # Relative names: Frame3DD 20140514+ overflows a buffer on long temp paths.
    run = subprocess.run(["frame3dd", "-i", path.name, "-o", out.name, "-q"], cwd=tmp_path,
                         stdin=subprocess.DEVNULL, capture_output=True, text=True, timeout=60,
                         env={**os.environ, "FRAME3DD_OUTDIR": str(tmp_path)})
    assert run.returncode == 0, run.stderr
    solved = pb.read_frame3dd(out.read_text(encoding="utf-8"))
    for name, values in pb.FRAME3DD_20140514[deformation].items():
        for got, want in zip(solved[name], values):
            assert math.isclose(got, want, rel_tol=1e-9), (name, got, want)
