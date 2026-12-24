"""Displacement-controlled bar with *PLASTIC and NLGEOM against Considere (#3874).

Material: E = 200000 MPa, nu = 0.3, true flow stress 300 + 500 eps_p MPa.
Uniaxial stress with log strains gives a lateral strain of
-(nu sigma/E + eps_p/2), so F/A0 = sigma exp(-2 nu sigma/E - eps_p).
dF = 0 gives sigma = 500 / (1 + 2 nu 500/E) = 499.251 MPa,
eps_p = 0.398503, F/A0 = 334.66 MPa (engineering UTS) and the
engineering strain exp(sigma/E + eps_p) - 1 = 0.4933. A uniform bar
deforms homogeneously, so the force peaks at this point without necking.
Tolerance 1 % on the UTS: the elastic part (sigma/E < 0.3 %) is where the
CalculiX finite-strain law and the hand formula may differ. The strain at
the peak sits on a flat maximum, so it is checked to +/- 0.03.
"""

import math
import shutil
import subprocess

import numpy as np
import pytest

from digitalmodel.solvers.calculix.tensile_bar import (
    read_force_history, write_bar_deck)

ROWS = [(300.0, 0.0), (800.0, 1.0)]
GEOMETRY = dict(length=40.0, width=10.0, thickness=4.0)


def _deck(path, **changes):
    args = dict(GEOMETRY, youngs_modulus=200000.0, poissons_ratio=0.3,
                plastic_rows=ROWS, end_displacement=28.0)
    args.update(changes)
    return write_bar_deck(path, **args)


def test_deck_has_plasticity_nlgeom_and_reaction_output(tmp_path):
    text = _deck(tmp_path / "bar.inp").read_text()
    assert "*PLASTIC\n300.0, 0.0\n800.0, 1.0" in text
    assert "*STEP, NLGEOM" in text
    assert "*NODE PRINT, NSET=XZERO, TOTALS=ONLY" in text
    assert "XEND, 1, 1, 28.0" in text


def test_force_history_reads_time_and_force(tmp_path):
    dat = tmp_path / "bar.dat"
    dat.write_text(
        " total force (fx,fy,fz) for set XZERO and time  0.5000000E+00\n\n"
        "        -1.000000E+03  2.0E-10  0.0\n"
        " total force (fx,fy,fz) for set XZERO and time  0.1000000E+01\n\n"
        "        -1.500000E+03  2.0E-10  0.0\n")
    assert read_force_history(dat) == [(0.5, 1000.0), (1.0, 1500.0)]


def test_force_history_refuses_empty_file(tmp_path):
    dat = tmp_path / "bar.dat"
    dat.write_text("")
    with pytest.raises(ValueError, match="No reaction totals"):
        read_force_history(dat)


@pytest.mark.parametrize("name, bad", [
    ("length", 0.0), ("width", float("nan")), ("thickness", True),
    ("youngs_modulus", -1.0), ("poissons_ratio", 0.5), ("poissons_ratio", None),
    ("end_displacement", np.bool_(True)), ("end_displacement", 1 + 0j),
    ("plastic_rows", [(300.0, 0.0), (float("nan"), 1.0)]),
    ("plastic_rows", [(300.0, 0.0, 1.0)]), ("plastic_rows", "300,0"),
    ("elements_along", 2.0), ("elements_along", True), ("elements_along", 0),
])
def test_refuses_bad_input(tmp_path, name, bad):
    with pytest.raises((TypeError, ValueError)):
        _deck(tmp_path / "bar.inp", **{name: bad})


def test_accepts_numpy_scalars(tmp_path):
    text = _deck(tmp_path / "bar.inp", elements_along=np.int32(2),
                 length=np.float32(40.0)).read_text()
    assert "*STEP, NLGEOM" in text


@pytest.mark.skipif(shutil.which("ccx") is None, reason="ccx absent")
def test_engineering_uts_matches_considere(tmp_path):
    deck = _deck(tmp_path / "bar.inp")
    subprocess.run([shutil.which("ccx"), "-i", "bar"], cwd=tmp_path, check=True,
                   capture_output=True, timeout=300)
    history = read_force_history(tmp_path / "bar.dat")
    area = GEOMETRY["width"] * GEOMETRY["thickness"]
    time, force = max(history, key=lambda row: row[1])
    assert time < 1.0, "force must peak before the end of the step"
    assert force / area == pytest.approx(334.66, rel=0.01)
    assert time * 28.0 / GEOMETRY["length"] == pytest.approx(0.4933, abs=0.03)
    assert deck.exists()
