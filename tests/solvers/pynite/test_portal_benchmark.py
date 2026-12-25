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
    assert max(abs(g) for g in gaps.values()) <= pb.TOLERANCE, gaps
    # Recorded measured gaps (PyNite - CalculiX) / |CalculiX|.
    assert gaps[("K1", "DX")] == pytest.approx(1.2992e-3, rel=1e-3)
    assert gaps[("M", "DY")] == pytest.approx(4.0393e-3, rel=1e-3)


def test_tolerance_refuses_a_coarse_mesh():
    """At 8 elements per member CalculiX 2.21 gave K1 DX 1.496544e-3 m: 2.1 % off."""
    pytest.importorskip("Pynite")
    coarse = {**pb.CALCULIX_2_21, "K1": (1.496544e-03, -3.490966e-06)}
    gaps = pb.relative_gaps(pb.solve_pynite(), coarse)
    assert gaps[("K1", "DX")] > pb.TOLERANCE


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
])
def test_read_calculix_refuses_malformed(text):
    with pytest.raises(ValueError):
        pb.read_calculix(text)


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
