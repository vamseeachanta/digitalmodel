"""Plane-stress deck for the Gmsh quarter tensile coupon (#3874).

Material as in test_tensile_bar.py: E = 200000 MPa, nu = 0.3, true flow
stress 300 + 500 eps_p MPa, engineering UTS (Considere) 334.66 MPa.
"""

import datetime
import math
import shutil
import subprocess

import numpy as np
import pytest

from digitalmodel.solvers.calculix.coupon_deck import write_coupon_deck
from digitalmodel.solvers.calculix.plasticity import plastic_table_from_engineering
from digitalmodel.solvers.calculix.result_parser import CalculiXResultParser
from digitalmodel.solvers.calculix.tensile_bar import read_force_history

ROWS = [(300.0, 0.0), (800.0, 1.0)]
# Two unit quads side by side along x: x in [0, 2], y in [0, 1].
NODES = np.array([(0, 0), (1, 0), (2, 0), (0, 1), (1, 1), (2, 1)], dtype=float)
QUADS = np.array([(0, 1, 4, 3), (1, 2, 5, 4)])


def _deck(path, nodes=NODES, quads=QUADS, **changes):
    args = dict(thickness=4.0, youngs_modulus=200000.0, poissons_ratio=0.3,
                plastic_rows=ROWS, end_displacement=1.0)
    args.update(changes)
    return write_coupon_deck(path, nodes, quads, **args)


def _sets(text):
    sets, name = {}, None
    for line in text.splitlines():
        if line.startswith("*NSET"):
            name = line.split("=")[1]
            sets[name] = []
        elif line.startswith("*"):
            name = None
        elif name:
            sets[name].append(int(line.rstrip(",")))
    return sets


def test_deck_has_sets_elements_and_material(tmp_path):
    text = _deck(tmp_path / "c.inp").read_text()
    assert _sets(text) == {"XZERO": [1, 4], "XEND": [3, 6], "YZERO": [1, 2, 3]}
    assert "*ELEMENT, TYPE=CPS4, ELSET=EALL\n1, 1, 2, 5, 4\n2, 2, 3, 6, 5\n" in text
    assert "*PLASTIC\n300.0, 0.0\n800.0, 1.0" in text
    assert "*SOLID SECTION, ELSET=EALL, MATERIAL=COUPON\n4.0" in text
    assert "*STEP, NLGEOM" in text
    assert "XEND, 1, 1, 1.0" in text
    assert "*NODE PRINT, NSET=XZERO, TOTALS=ONLY" in text


def test_converted_plastic_curve_fits_calculix_fields(tmp_path):
    rows = plastic_table_from_engineering(
        [0.002, 0.0021, 0.15], [400, 401, 570], 200000, 400
    ).rows
    text = _deck(tmp_path / "plastic.inp", plastic_rows=rows).read_text()
    lines = text.split("*PLASTIC\n")[1].split("*")[0].splitlines()
    fields = [[v.strip() for v in line.split(",")] for line in lines]
    # plastics.f reads only the first 20 characters of each stress and strain.
    read = np.array([[float(v[:20]) for v in pair] for pair in fields])
    assert 0 == read[0, 1] < read[1, 1] < read[2, 1]
    np.testing.assert_allclose(read, rows, rtol=5e-13, atol=0)
    assert all(len(v) <= 20 for pair in fields for v in pair)


def test_fractional_increment_fits_calculix_fields(tmp_path):
    text = _deck(tmp_path / "step.inp", increment=1 / 150).read_text()
    line = text.split("*STATIC\n")[1].splitlines()[0]
    fields = [v.strip() for v in line.split(",")]
    # statics.f reads initial, total, minimum and maximum time in F20.0.
    assert [float(v[:20]) for v in fields] == pytest.approx(
        [1 / 150, 1, 1 / 15000, 1 / 150], rel=5e-13, abs=0
    )
    assert all(len(v) <= 20 for v in fields)


def test_refuses_strains_that_round_to_the_same_field(tmp_path):
    strain = 1 / 15000
    rows = [(300, 0), (400, strain), (401, math.nextafter(strain, math.inf))]
    with pytest.raises(ValueError, match="strain"):
        _deck(tmp_path / "rounded.inp", plastic_rows=rows)


def test_increment_count_fits_calculix_integer(tmp_path):
    # INC = int(10 / increment) + 100. A signed 32-bit build rejects 2**31.
    limit = 2**31 - 1
    text = _deck(tmp_path / "limit.inp", increment=10 / (limit - 100)).read_text()
    assert f"INC={limit}\n" in text
    with pytest.raises(ValueError, match="increment"):
        _deck(tmp_path / "overflow.inp", increment=10 / (limit + 1 - 100))


def test_material_section_and_displacement_fit_calculix_fields(tmp_path):
    value = 1 / 15000
    text = _deck(tmp_path / "fields.inp", youngs_modulus=value, poissons_ratio=value,
                 plastic_rows=[(value, 0)], thickness=value, end_displacement=value).read_text()
    fields = text.split("*ELASTIC\n")[1].splitlines()[0].split(",")
    fields.append(text.split("*PLASTIC\n")[1].split(",")[0])
    fields.append(text.split("MATERIAL=COUPON\n")[1].splitlines()[0])
    fields.append(text.split("XEND, 1, 1, ")[1].splitlines()[0])
    for field in fields:
        assert len(field.strip()) <= 20, field
        assert float(field) == pytest.approx(value, rel=5e-13, abs=0)


def test_metric_quarter_gauge_coordinates_fit_calculix_fields(tmp_path):
    # A 20 by 5 mm rectangle in metres, with y varying fastest.
    nodes = [(x, y) for x in np.linspace(0, 0.020, 25) for y in np.linspace(0, 0.005, 7)]
    quads = [(i, i + 7, i + 8, i + 1) for i in range(24 * 7) if i % 7 < 6]
    text = _deck(tmp_path / "metric.inp", nodes=nodes, quads=np.int32(quads),
                 thickness=0.004, end_displacement=0.001).read_text()
    lines = text.split("*NODE\n")[1].split("*ELEMENT")[0].splitlines()
    assert len(lines) == len(nodes)
    for line, xy in zip(lines, nodes):
        _, x, y = line.split(",")
        assert max(len(x.strip()), len(y.strip())) <= 20, line
        assert (float(x), float(y)) == pytest.approx(xy, rel=5e-13, abs=0)


@pytest.mark.parametrize("first", [
    [0, True, 4, 3],
    [0, np.bool_(True), 4, 3],
    np.ma.array([0, 1, 4, 3], mask=[False, True, False, False]),
])
def test_refuses_hidden_quad_entries(tmp_path, first):
    with pytest.raises(ValueError, match="quads"):
        _deck(tmp_path / "mixed.inp", quads=[first, [1, 2, 5, 4]])


def test_plane_tolerance_edge(tmp_path):
    """A node 1e-9 of the extent (2.0) off a plane is on it; 3e-9 is not."""
    on = NODES.copy()
    on[3, 0] = 2e-9
    assert _sets(_deck(tmp_path / "a.inp", nodes=on).read_text())["XZERO"] == [1, 4]
    off = NODES.copy()
    off[3, 0] = 6e-9
    assert _sets(_deck(tmp_path / "b.inp", nodes=off).read_text())["XZERO"] == [1]


def test_accepts_numpy_types_and_lists(tmp_path):
    text = _deck(tmp_path / "c.inp", nodes=NODES.astype(np.float32).tolist(),
                 quads=QUADS.astype(np.int32), thickness=np.int32(4),
                 end_displacement=np.float64(1.0)).read_text()
    assert "2, 2, 3, 6, 5" in text


@pytest.mark.parametrize("nodes, quads", [
    (NODES, QUADS[:, ::-1]),                       # clockwise
    (NODES, QUADS.astype(float)),                  # float ids
    (NODES, QUADS.astype(bool)),                   # booleans
    (NODES, QUADS + 1),                            # 1-based, out of range
    (NODES, QUADS[:1]),                            # unused nodes
    (NODES, QUADS[:, :3]),                         # triangles
    (NODES, np.empty((0, 4), dtype=int)),
    (np.where(NODES == 2, np.nan, NODES), QUADS),  # NaN
    (np.where(NODES == 2, np.inf, NODES), QUADS),
    (NODES[:, :1], QUADS),                         # a missing column
    (NODES + 0j, QUADS),
    (np.ma.masked_equal(NODES, 2.0), QUADS),
    (NODES, np.ma.masked_equal(QUADS, 5)),
    (NODES.astype(bool), QUADS),
    (None, QUADS), (NODES, None), ("0,0", QUADS), (NODES, "0,1,4,3"),
    (NODES.astype(str), QUADS),
    (np.full(NODES.shape, datetime.datetime(2026, 1, 1)), QUADS),
    (np.full(NODES.shape, datetime.timedelta(1)), QUADS),
])
def test_refuses_bad_mesh(tmp_path, nodes, quads):
    with pytest.raises((TypeError, ValueError)):
        _deck(tmp_path / "c.inp", nodes=nodes, quads=quads)


def test_refuses_mesh_with_no_node_on_a_plane(tmp_path):
    with pytest.raises(ValueError, match="XZERO"):
        _deck(tmp_path / "c.inp", nodes=NODES + (1.0, 0.0))


@pytest.mark.parametrize("name, bad", [
    ("thickness", 0.0), ("thickness", True), ("thickness", np.bool_(True)),
    ("youngs_modulus", float("nan")), ("youngs_modulus", None),
    ("poissons_ratio", 0.5), ("poissons_ratio", -0.1), ("poissons_ratio", 1 + 0j),
    ("end_displacement", -1.0), ("end_displacement", math.inf),
    ("end_displacement", datetime.timedelta(1)), ("end_displacement", "1.0"),
    ("increment", 0.0), ("increment", 1.5),
    ("plastic_rows", [(300.0, 0.0), (float("nan"), 1.0)]),
    ("plastic_rows", [(300.0, 0.1)]), ("plastic_rows", "300,0"),
])
def test_refuses_bad_scalar(tmp_path, name, bad):
    with pytest.raises((TypeError, ValueError)):
        _deck(tmp_path / "c.inp", **{name: bad})


@pytest.mark.skipif(shutil.which("ccx") is None, reason="ccx absent")
def test_gmsh_coupon_necks_at_mid_length(tmp_path):
    """Quarter coupon L = 40, w = 10, R = 12, W = 16, g = 10, t = 4, size 0.5.

    The end is pulled 14 mm, past the peak. The peak force over the gauge
    quarter section w/2 t = 20 mm^2 is the engineering UTS; on this
    unstructured CPS4 mesh it falls with refinement (345.5 MPa at size 1.0,
    338.4 MPa at 0.5, 336.2 MPa at 0.25) toward the Considere 334.66 MPa,
    so it is checked to within 2 % above that value, the observed mesh
    error at size 0.5 rounded up. The uniform gauge needs no imperfection:
    the strain along y = 0 is largest at x = 0, the symmetry plane at
    mid-length, and more than twice the strain at the gauge end x = 20.
    """
    pytest.importorskip("gmsh")
    from digitalmodel.solvers.gmsh_meshing.tensile_coupon import (
        CouponGeometry, mesh_quarter_coupon)

    geometry = CouponGeometry(gauge_length=40.0, gauge_width=10.0, fillet_radius=12.0,
                              grip_width=16.0, grip_length=10.0)
    nodes, quads = mesh_quarter_coupon(geometry, 0.5)
    _deck(tmp_path / "c.inp", nodes=nodes, quads=quads, end_displacement=14.0)
    subprocess.run([shutil.which("ccx"), "-i", "c"], cwd=tmp_path, check=True,
                   capture_output=True, timeout=600)
    history = read_force_history(tmp_path / "c.dat")
    assert history[-1][0] == pytest.approx(1.0), "step must complete"
    peak = max(f for _, f in history) / 20.0
    assert 334.66 <= peak <= 334.66 * 1.02
    assert history[-1][1] < 0.99 * peak * 20.0, "force must fall after the peak"

    disp = CalculiXResultParser("c", tmp_path).parse_frd_file()["displacements"]
    edge = np.flatnonzero(np.abs(nodes[:, 1]) <= 1e-9)
    edge = edge[np.argsort(nodes[edge, 0])]
    x = nodes[edge, 0]
    strain = np.diff([disp[i + 1]["dx"] for i in edge]) / np.diff(x)
    centre = (x[1:] + x[:-1]) / 2
    assert int(np.argmax(strain)) == 0
    gauge_end = strain[np.argmin(np.abs(centre - 20.0))]
    assert strain[0] > 2.0 * gauge_end
