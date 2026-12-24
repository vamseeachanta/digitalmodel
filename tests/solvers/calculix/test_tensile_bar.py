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

from digitalmodel.solvers.calculix.result_parser import CalculiXResultParser
from digitalmodel.solvers.calculix.tensile_bar import (
    element_strains, read_force_history, write_bar_deck)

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


# --- Imperfection and neck location -----------------------------------------
# Width w (1 - a cos(pi x / 2L)): the section at x = 0 (coupon mid-length, a
# symmetry plane) is narrowest by the fraction a and the end x = L keeps w.

def _node_widths(text):
    block = text.split("*NODE\n", 1)[1].split("*", 1)[0]
    rows = [tuple(map(float, line.split(",")[1:])) for line in block.strip().splitlines()]
    return {round(x, 6): y for x, y, _ in rows if y > 0}


def test_imperfection_narrows_mid_length_only(tmp_path):
    text = _deck(tmp_path / "bar.inp", imperfection=0.02).read_text()
    widths = _node_widths(text)
    assert widths[0.0] == pytest.approx(9.8)
    assert widths[40.0] == pytest.approx(10.0)
    assert widths[20.0] == pytest.approx(10.0 * (1 - 0.02 * math.cos(math.pi / 4)))


def test_zero_imperfection_keeps_prismatic_bar(tmp_path):
    widths = _node_widths(_deck(tmp_path / "bar.inp").read_text())
    assert set(widths.values()) == {10.0}


@pytest.mark.parametrize("bad", [-0.01, 0.5, float("nan"), True, None, "0.02", 1j])
def test_refuses_bad_imperfection(tmp_path, bad):
    with pytest.raises((TypeError, ValueError), match="imperfection must"):
        _deck(tmp_path / "bar.inp", imperfection=bad)


def test_element_strains_from_edge_displacements():
    # Two elements over L = 40: edge nodes 1, 5, 9 move 0, 4, 6 along x.
    displacements = {1: {"dx": 0.0}, 5: {"dx": 4.0}, 9: {"dx": 6.0}}
    centres, strains = element_strains(displacements, length=40.0, elements_along=2)
    assert centres.tolist() == [10.0, 30.0]
    assert strains.tolist() == pytest.approx([0.2, 0.1])


def test_element_strains_accepts_numpy_count_and_refuses_bad_length():
    displacements = {1: {"dx": 0.0}, 5: {"dx": 4.0}, 9: {"dx": 6.0}}
    _, strains = element_strains(displacements, length=40.0, elements_along=np.int32(2))
    assert strains.tolist() == pytest.approx([0.2, 0.1])
    for length in (True, 0.0, float("nan")):
        with pytest.raises((TypeError, ValueError), match="length"):
            element_strains(displacements, length=length, elements_along=2)


@pytest.mark.parametrize("bad", [
    {1: {"dx": 0.0}, 5: {"dx": 4.0}},                       # node 9 missing
    {1: {"dx": 0.0}, 5: {"dx": float("nan")}, 9: {"dx": 6.0}},
    {1: {"dx": 0.0}, 5: {"dx": None}, 9: {"dx": 6.0}},
    {1: {"dx": 0.0}, 5: {"dx": True}, 9: {"dx": 6.0}},
    {1: {"dx": 0.0}, 5: {"dx": 1j}, 9: {"dx": 6.0}},
])
def test_element_strains_refuses_missing_or_bad_values(bad):
    with pytest.raises((KeyError, TypeError, ValueError), match="displacement"):
        element_strains(bad, length=40.0, elements_along=2)


def _run_strains(tmp_path, **changes):
    _deck(tmp_path / "bar.inp", elements_along=10, end_displacement=40.0, **changes)
    subprocess.run([shutil.which("ccx"), "-i", "bar"], cwd=tmp_path, check=True,
                   capture_output=True, timeout=300)
    disp = CalculiXResultParser("bar", tmp_path).parse_frd_file()["displacements"]
    history = read_force_history(tmp_path / "bar.dat")
    return history, *element_strains(disp, length=40.0, elements_along=10)


@pytest.mark.skipif(shutil.which("ccx") is None, reason="ccx absent")
def test_imperfect_bar_strain_peaks_at_mid_length(tmp_path):
    """Past the Considere peak the strain is largest in the reduced section.

    End displacement 40 mm is engineering strain 1.0, twice the strain at
    the peak. The peak force lies between the Considere force on the
    smallest section, 334.66 x 0.98 x 40 = 13119 N, and on the full
    section, 334.66 x 40 = 13386 N. The strain is largest in the element
    at x = 0 and falls monotonically toward the pulled end. One fully
    integrated brick across the section localizes weakly (about 1 % spread
    here), so no neck strain ratio is asserted.
    """
    history, centres, strains = _run_strains(tmp_path, imperfection=0.02)
    assert history[-1][0] == pytest.approx(1.0), "step must complete"
    force = max(f for _, f in history)
    assert 13119.0 <= force <= 13386.0
    assert history[-1][1] < force, "force must fall after the peak"
    assert int(np.argmax(strains)) == 0 and centres[0] == pytest.approx(2.0)
    assert np.all(np.diff(strains) < 0)
    assert strains[0] > 1.005 * strains[-1]


@pytest.mark.skipif(shutil.which("ccx") is None, reason="ccx absent")
def test_prismatic_bar_strains_uniformly(tmp_path):
    """Without the imperfection nothing selects a neck: strain stays uniform."""
    history, _, strains = _run_strains(tmp_path)
    assert history[-1][0] == pytest.approx(1.0)
    assert strains.max() == pytest.approx(strains.min(), rel=1e-3)
