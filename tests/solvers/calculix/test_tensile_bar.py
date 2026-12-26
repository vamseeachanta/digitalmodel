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
    element_strains, read_force_history, write_bar_deck, write_strip_deck)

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


# --- Plane-stress strip (CPS4) ----------------------------------------------
# The same quarter bar in 2D: half width 5 mm across the section, thickness
# 4 mm in the section, so the quarter area is 20 mm2.

def _strip(path, **changes):
    args = dict(GEOMETRY, youngs_modulus=200000.0, poissons_ratio=0.3,
                plastic_rows=ROWS, end_displacement=40.0, elements_along=40,
                elements_across=4)
    args.update(changes)
    return write_strip_deck(path, **args)


def test_strip_deck_is_plane_stress_with_thickness(tmp_path):
    text = _strip(tmp_path / "s.inp", elements_along=2, elements_across=2).read_text()
    assert "*ELEMENT, TYPE=CPS4, ELSET=EALL\n1, 1, 4, 5, 2\n" in text
    assert "*SOLID SECTION, ELSET=EALL, MATERIAL=BAR\n4.0\n" in text
    assert "*PLASTIC\n300.0, 0.0\n800.0, 1.0\n" in text
    assert "*STEP, NLGEOM" in text and "XEND, 1, 1, 40.0" in text
    assert "*NSET, NSET=XZERO\n1,\n2,\n3,\n" in text


def test_strip_imperfection_narrows_mid_length_half_width(tmp_path):
    text = _strip(tmp_path / "s.inp", elements_along=2, elements_across=2,
                  imperfection=0.02).read_text()
    block = text.split("*NODE\n", 1)[1].split("*", 1)[0]
    rows = [tuple(map(float, line.split(",")[1:])) for line in block.strip().splitlines()]
    top = {x: y for x, y in rows if y == max(yy for xx, yy in rows if xx == x)}
    assert top[0.0] == pytest.approx(4.9)
    assert top[20.0] == pytest.approx(5.0 * (1 - 0.02 * math.cos(math.pi / 4)))
    assert top[40.0] == pytest.approx(5.0)


@pytest.mark.parametrize("name, bad", [
    ("elements_across", 0), ("elements_across", 2.0), ("elements_across", True),
    ("elements_across", np.bool_(True)), ("elements_across", None),
    ("width", float("nan")), ("thickness", 1j), ("imperfection", 0.5),
    ("increment", 0.0), ("plastic_rows", "300,0"), ("end_displacement", None),
])
def test_strip_refuses_bad_input(tmp_path, name, bad):
    with pytest.raises((TypeError, ValueError)):
        _strip(tmp_path / "s.inp", **{name: bad})


def test_strip_accepts_numpy_integers(tmp_path):
    text = _strip(tmp_path / "s.inp", elements_along=np.int32(3),
                  elements_across=np.int64(2)).read_text()
    assert "*ELEMENT, TYPE=CPS4" in text


def test_element_strains_reads_strip_node_stride():
    # Strip with 2 elements across: edge nodes 1, 4, 7 (stride 3).
    displacements = {1: {"dx": 0.0}, 4: {"dx": 4.0}, 7: {"dx": 6.0}}
    _, strains = element_strains(displacements, length=40.0, elements_along=2,
                                 nodes_per_section=np.int32(3))
    assert strains.tolist() == pytest.approx([0.2, 0.1])
    with pytest.raises((TypeError, ValueError), match="nodes_per_section"):
        element_strains(displacements, length=40.0, elements_along=2,
                        nodes_per_section=True)


def _run_strip(tmp_path, **changes):
    tmp_path.mkdir(exist_ok=True)
    _strip(tmp_path / "s.inp", **changes)
    subprocess.run([shutil.which("ccx"), "-i", "s"], cwd=tmp_path, check=True,
                   capture_output=True, timeout=300)
    disp = CalculiXResultParser("s", tmp_path).parse_frd_file()["displacements"]
    across = changes.get("elements_across", 4)
    along = changes.get("elements_along", 40)
    _, strains = element_strains(disp, length=40.0, elements_along=along,
                                 nodes_per_section=across + 1)
    return read_force_history(tmp_path / "s.dat"), strains


@pytest.mark.skipif(shutil.which("ccx") is None, reason="ccx absent")
def test_imperfect_strip_necks_at_mid_length(tmp_path):
    """Several elements across the section let the neck narrow.

    40 x 4 CPS4 with a 2 % imperfection pulled to engineering strain 1.0.
    The peak force lies between the Considere force on the smallest and the
    full quarter section, 334.66 x 0.98 x 20 = 6559 N and 334.66 x 20 =
    6693 N. The strain at x = 0 is more than twice the strain at the pulled
    end (4.9 on this mesh); the one-brick bar above reaches only about 1.01.
    The neck strain depends on the mesh (ratio 1.11 at 20 x 4, 4.9 at
    40 x 4, 22.8 at 80 x 16) while the peak force does not (6623, 6619,
    6603 N), so only the peak is a mesh-converged quantity.
    """
    history, strains = _run_strip(tmp_path, imperfection=0.02)
    assert history[-1][0] == pytest.approx(1.0), "step must complete"
    force = max(f for _, f in history)
    assert 6559.0 <= force <= 6693.0
    assert history[-1][1] < 0.9 * force, "force must fall clearly after the peak"
    assert int(np.argmax(strains)) == 0
    assert np.all(np.diff(strains) < 0)
    assert strains[0] > 2.0 * strains[-1]


@pytest.mark.skipif(shutil.which("ccx") is None, reason="ccx absent")
def test_strip_peak_force_is_mesh_insensitive(tmp_path):
    coarse, _ = _run_strip(tmp_path / "a", imperfection=0.02, elements_along=20)
    fine, _ = _run_strip(tmp_path / "b", imperfection=0.02)
    peak = lambda h: max(f for _, f in h)  # noqa: E731
    assert peak(coarse) == pytest.approx(peak(fine), rel=0.005)


@pytest.mark.skipif(shutil.which("ccx") is None, reason="ccx absent")
def test_prismatic_strip_strains_uniformly(tmp_path):
    history, strains = _run_strip(tmp_path, elements_along=20)
    assert history[-1][0] == pytest.approx(1.0)
    assert strains.max() == pytest.approx(strains.min(), rel=1e-3)


# --- Refined 3D solid against the plane-stress strip ------------------------
# write_bar_deck with several bricks across the width and through the
# thickness. The 3D eighth model of a 10 x 4 mm bar is y in [0, 5], z in
# [0, 2] (area 10 mm2); the strip is the quarter model of the same bar.

def test_refined_bar_numbers_nodes_section_by_section(tmp_path):
    text = _deck(tmp_path / "bar.inp", elements_along=1, elements_across=2,
                 elements_through=3).read_text()
    block = text.split("*NODE\n", 1)[1].split("*", 1)[0].strip().splitlines()
    assert len(block) == 2 * 3 * 4
    # Node i (ny+1)(nz+1) + j (nz+1) + k + 1: node 13 is (x = L, y = 0, z = 0).
    assert [float(v) for v in block[12].split(",")[1:]] == [40.0, 0.0, 0.0]
    assert [float(v) for v in block[5].split(",")[1:]] == pytest.approx([0.0, 5.0, 4.0 / 3])
    elements = text.split("*ELEMENT", 1)[1].split("*", 1)[0].strip().splitlines()[1:]
    assert len(elements) == 6
    assert elements[0].replace(" ", "") == "1,1,13,17,5,2,14,18,6"


def test_one_brick_bar_keeps_its_numbering(tmp_path):
    one = _deck(tmp_path / "a.inp").read_text()
    explicit = _deck(tmp_path / "b.inp", elements_across=1,
                     elements_through=np.int32(1)).read_text()
    assert one == explicit


@pytest.mark.parametrize("name, bad", [
    ("elements_across", 0), ("elements_across", 2.0), ("elements_across", True),
    ("elements_through", np.bool_(True)), ("elements_through", None),
    ("elements_through", float("nan")), ("elements_through", "2"),
])
def test_refined_bar_refuses_bad_counts(tmp_path, name, bad):
    with pytest.raises((TypeError, ValueError), match=f"{name} must"):
        _deck(tmp_path / "bar.inp", **{name: bad})


@pytest.mark.skipif(shutil.which("ccx") is None, reason="ccx absent")
def test_refined_solid_and_strip_agree_on_peak_stress(tmp_path):
    """2D plane stress against 3D solid, same bar, same 2 % imperfection.

    Strip 20 x 4 CPS4 (quarter, area 20 mm2); solid 20 x 4 x 4 C3D8
    (eighth, area 10 mm2), both pulled to engineering strain 1.0. The
    engineering peak stress F/A0 lies between the Considere value on the
    smallest and the full section, 334.66 x 0.98 = 328.0 and 334.66 MPa,
    in both models, and the two agree within 1 % (about 331.1 MPa each on
    this run). Both strain most at x = 0, the neck site. On this bar the
    20 x 1 x 1 and 20 x 4 x 2 solids stop converging at first yield, so
    the section is meshed 4 x 4.
    """
    strip, strip_strains = _run_strip(tmp_path / "s", imperfection=0.02,
                                      elements_along=20)
    solid_dir = tmp_path / "b"
    solid_dir.mkdir()
    _deck(solid_dir / "bar.inp", width=5.0, thickness=2.0, elements_along=20,
          elements_across=4, elements_through=4, end_displacement=40.0,
          imperfection=0.02)
    subprocess.run([shutil.which("ccx"), "-i", "bar"], cwd=solid_dir, check=True,
                   capture_output=True, timeout=600)
    solid = read_force_history(solid_dir / "bar.dat")
    disp = CalculiXResultParser("bar", solid_dir).parse_frd_file()["displacements"]
    _, solid_strains = element_strains(disp, length=40.0, elements_along=20,
                                       nodes_per_section=5 * 5)
    assert solid[-1][0] == pytest.approx(1.0), "solid step must complete"
    strip_peak = max(f for _, f in strip) / 20.0
    solid_peak = max(f for _, f in solid) / 10.0
    for peak in (strip_peak, solid_peak):
        assert 328.0 <= peak <= 334.66
    assert solid_peak == pytest.approx(strip_peak, rel=0.01)
    assert int(np.argmax(solid_strains)) == 0 and int(np.argmax(strip_strains)) == 0


# The bar refuses each of these flow curves in INPWriter.add_plasticity; the
# strip must refuse them too (follow-up to #6916, after-merge read, point 1).
BAD_CURVES = [
    pytest.param(np.empty((0, 2)), id="empty-2-column"),
    pytest.param([(300.0, 0.1), (800.0, 1.0)], id="first-strain-not-zero"),
    pytest.param([(-300.0, 0.0), (800.0, 1.0)], id="negative-stress"),
    pytest.param([(0.0, 0.0), (800.0, 1.0)], id="zero-stress"),
    pytest.param([(300.0, 0.0), (800.0, 1.0), (900.0, 0.5)], id="strain-falls"),
    pytest.param([(300.0, 0.0), (800.0, 0.0)], id="strain-repeats"),
    pytest.param([(300.0, 0.0), (200.0, 1.0)], id="stress-falls"),
    pytest.param([(300.0, 0.0), (800.0, -1.0)], id="negative-strain"),
    pytest.param(np.array([[300, 0], [800, 0]], dtype=np.int64), id="int64-strain-repeats"),
    pytest.param([(300.0, 0.0), (float("nan"), 1.0)], id="nan-stress"),
    pytest.param(np.array([[300.0], [800.0]]), id="strain-column-missing"),
]


@pytest.mark.parametrize("bad", BAD_CURVES)
def test_strip_refuses_curves_the_bar_refuses(tmp_path, bad):
    with pytest.raises(ValueError):
        _deck(tmp_path / "b.inp", plastic_rows=bad)
    with pytest.raises(ValueError):
        _strip(tmp_path / "s.inp", plastic_rows=bad)
    assert not (tmp_path / "s.inp").exists()


@pytest.mark.parametrize("good", [
    pytest.param(np.array([[300, 0], [800, 1]], dtype=np.int64), id="int64"),
    pytest.param(np.array([[300.0, 0.0], [800.0, 1.0]], dtype=np.float32), id="float32"),
    pytest.param([(300.0, 0.0)], id="single-row"),
    pytest.param([(300.0, 0.0), (300.0, 0.5)], id="flat-stress"),
])
def test_strip_writes_curves_the_bar_accepts(tmp_path, good):
    _deck(tmp_path / "b.inp", plastic_rows=good)
    text = _strip(tmp_path / "s.inp", plastic_rows=good).read_text()
    block = text.split("*PLASTIC\n", 1)[1].split("*", 1)[0].strip().splitlines()
    assert [tuple(map(float, line.split(", "))) for line in block] == \
        [tuple(map(float, row)) for row in np.asarray(good).tolist()]
