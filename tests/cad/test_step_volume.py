"""STEP solid to gmsh tetrahedra to a C3D4 input file (issue #3297).

Hand values:
- unit tetrahedron (0,0,0), (1,0,0), (0,1,0), (0,0,1) m: signed volume
  (1,0,0) x (0,1,0) . (0,0,1) / 6 = 1/6 m3; swapping nodes 2 and 3 gives -1/6.
- box 10 x 20 x 30 mm (STEP in millimetres): 8 distinct corners after merging
  the per-face nodes; tetrahedra volume 10 * 20 * 30 mm3 = 6.0e-6 m3.
- cylinder radius 10 mm, height 20 mm: the facets are inscribed, so the
  tetrahedra volume lies below pi * 0.010**2 * 0.020 = 6.283185e-6 m3 and,
  with a 0.05 mm chord, above it less 1 percent.
- sphere radius 10 mm: 4/3 * pi * 0.010**3 = 4.188790e-6 m3; cone radius
  10 mm, height 20 mm, apex: pi * 0.010**2 * 0.020 / 3 = 2.094395e-6 m3;
  hemisphere (domed head) radius 10 mm: 2/3 * pi * 0.010**3 = 2.094395e-6 m3.
  Inscribed facets put each sum below its closed form and within 1 percent.
"""

import math
import shutil
import subprocess
import sys

import numpy as np
import pytest

from digitalmodel.cad import CadReadError
from digitalmodel.cad.step_volume import mesh_step_tetra, tet_volumes, write_c3d4_inp

UNIT_NODES = np.array([[0.0, 0.0, 0.0], [1.0, 0.0, 0.0], [0.0, 1.0, 0.0], [0.0, 0.0, 1.0]])
UNIT_TET = np.array([[0, 1, 2, 3]], dtype=np.int32)


def test_unit_tet_file_by_hand(tmp_path):
    assert tet_volumes(UNIT_NODES, UNIT_TET) == pytest.approx([1 / 6])
    counts = write_c3d4_inp(UNIT_NODES, UNIT_TET, tmp_path / "t.inp")
    assert counts == {"nodes": 4, "elements": 1, "units": "m"}
    assert (tmp_path / "t.inp").read_text(encoding="ascii").splitlines() == [
        "*HEADING", "digitalmodel cad mesh; units m", "*NODE",
        "1, 0, 0, 0", "2, 1, 0, 0", "3, 0, 1, 0", "4, 0, 0, 1",
        "*ELEMENT, TYPE=C3D4, ELSET=EALL", "1, 1, 2, 3, 4",
    ]


@pytest.mark.parametrize("bad", [np.nan, np.inf, True, np.bool_(False), 1 + 2j, None, "0", np.timedelta64(1, "s")])
def test_bad_node_entry_refused(tmp_path, bad):
    nodes = UNIT_NODES.astype(object)
    nodes[3, 2] = bad
    with pytest.raises((TypeError, ValueError)):
        write_c3d4_inp(nodes, UNIT_TET, tmp_path / "t.inp")
    assert not (tmp_path / "t.inp").exists()


def test_masked_node_refused(tmp_path):
    nodes = np.ma.masked_array(UNIT_NODES, mask=np.eye(4, 3, dtype=bool))
    with pytest.raises(ValueError):
        write_c3d4_inp(nodes, UNIT_TET, tmp_path / "t.inp")


@pytest.mark.parametrize(
    "tets",
    [
        UNIT_TET.astype(float),
        UNIT_TET.astype(bool),
        np.ma.masked_array(UNIT_TET, mask=[[0, 0, 0, 1]]),
        np.array([[0, 2, 1, 3]]),  # inverted: -1/6 m3
        np.array([[0, 1, 2, 4]]),
        np.array([[-1, 1, 2, 3]]),
        np.array([[0, 1, 2]]),
        np.zeros((0, 4), dtype=int),
        np.array([[0, 1, 2, 2]]),  # zero volume
    ],
)
def test_bad_connectivity_refused(tmp_path, tets):
    with pytest.raises((TypeError, ValueError)):
        write_c3d4_inp(UNIT_NODES, tets, tmp_path / "t.inp")
    assert not (tmp_path / "t.inp").exists()


@pytest.mark.parametrize("nodes", [UNIT_NODES[:, :2], np.zeros((0, 3))])
def test_bad_node_shape_refused(tmp_path, nodes):
    with pytest.raises(ValueError, match="shape"):
        write_c3d4_inp(nodes, UNIT_TET, tmp_path / "t.inp")


@pytest.mark.parametrize("value", [None, True, np.nan, 0.0, -1e-3, 1 + 2j, "0.001"])
def test_bad_deflection_refused_before_kernels(tmp_path, value, monkeypatch):
    monkeypatch.setitem(sys.modules, "OCP", None)
    monkeypatch.setitem(sys.modules, "gmsh", None)
    (tmp_path / "p.step").write_text("x", encoding="ascii")
    with pytest.raises((TypeError, ValueError)):
        mesh_step_tetra(tmp_path / "p.step", value)


ocp = pytest.importorskip("OCP", reason="STEP kernel requires digitalmodel[cad]")


def _step(shape, path):
    from OCP.Interface import Interface_Static
    from OCP.STEPControl import STEPControl_AsIs, STEPControl_Controller, STEPControl_Writer

    STEPControl_Controller.Init_s()
    Interface_Static.SetCVal_s("write.step.unit", "MM")
    writer = STEPControl_Writer()
    writer.Transfer(shape, STEPControl_AsIs)
    writer.Write(str(path))
    return path


def _box(tmp_path):
    from OCP.BRepPrimAPI import BRepPrimAPI_MakeBox

    return _step(BRepPrimAPI_MakeBox(10.0, 20.0, 30.0).Shape(), tmp_path / "box.step")


def test_missing_gmsh_names_cfd_extra(tmp_path, monkeypatch):
    monkeypatch.setitem(sys.modules, "gmsh", None)
    with pytest.raises(ImportError, match=r"digitalmodel\[cfd\]"):
        mesh_step_tetra(_box(tmp_path), 1e-3)


gmsh = pytest.importorskip("gmsh", reason="tetrahedra require digitalmodel[cfd]")


def test_box_tetrahedra_fill_exact_volume(tmp_path):
    nodes, tets = mesh_step_tetra(_box(tmp_path), np.float32(1e-3), np.int32(1))
    assert nodes.shape == (8, 3) and tets.shape[1] == 4 and tets.dtype == np.int64
    assert (tet_volumes(nodes, tets) > 0).all()
    assert tet_volumes(nodes, tets).sum() == pytest.approx(6.0e-6, rel=1e-12)
    assert nodes.max(axis=0) == pytest.approx((0.010, 0.020, 0.030), abs=1e-15)
    assert not gmsh.isInitialized()


def test_cylinder_volume_and_inp_round_trip(tmp_path):
    from OCP.BRepPrimAPI import BRepPrimAPI_MakeCylinder

    path = _step(BRepPrimAPI_MakeCylinder(10.0, 20.0).Shape(), tmp_path / "cyl.step")
    nodes, tets = mesh_step_tetra(path, 5e-5, 0.04)
    exact = math.pi * 0.010**2 * 0.020
    assert 0.99 * exact < tet_volumes(nodes, tets).sum() < exact
    write_c3d4_inp(nodes, tets, tmp_path / "cyl.inp")
    lines = (tmp_path / "cyl.inp").read_text(encoding="ascii").splitlines()
    split = lines.index("*ELEMENT, TYPE=C3D4, ELSET=EALL")
    read_nodes = np.array([[float(v) for v in row.split(",")[1:]] for row in lines[3:split]])
    read_tets = np.array([[int(v) - 1 for v in row.split(",")[1:]] for row in lines[split + 1:]])
    assert np.array_equal(read_nodes, nodes) and np.array_equal(read_tets, tets)


def test_malformed_step_refused(tmp_path):
    (tmp_path / "bad.step").write_text("not a step file\n", encoding="ascii")
    with pytest.raises(CadReadError):
        mesh_step_tetra(tmp_path / "bad.step", 1e-3)


@pytest.mark.skipif(shutil.which("ccx") is None, reason="CalculiX ccx not on PATH")
def test_calculix_reads_and_solves_box_deck(tmp_path):
    nodes, tets = mesh_step_tetra(_box(tmp_path), 1e-3)
    write_c3d4_inp(nodes, tets, tmp_path / "mesh.inp")
    top = np.flatnonzero(nodes[:, 2] == nodes[:, 2].max()) + 1
    base = np.flatnonzero(nodes[:, 2] == 0.0) + 1
    cloads = "".join(f"{n}, 3, {-1000.0 / len(top)!r}\n" for n in top)
    (tmp_path / "job.inp").write_text(
        "*INCLUDE, INPUT=mesh.inp\n*NSET, NSET=BASE\n" + ", ".join(map(str, base)) + "\n"
        "*MATERIAL, NAME=STEEL\n*ELASTIC\n2.1e11, 0.3\n"
        "*SOLID SECTION, ELSET=EALL, MATERIAL=STEEL\n*BOUNDARY\nBASE, 1, 3\n"
        "*STEP\n*STATIC\n*CLOAD\n" + cloads + "*NODE PRINT, NSET=BASE\nRF\n*END STEP\n",
        encoding="ascii",
    )
    run = subprocess.run(["ccx", "-i", "job"], cwd=tmp_path, capture_output=True, text=True, timeout=60)
    assert run.returncode == 0 and "Job finished" in run.stdout, run.stdout[-2000:]
    # ccx RF is the internal force at a fixed node, so loads applied only to the
    # free top face give base reactions summing to the 1000 N applied.
    rows = [line.split() for line in (tmp_path / "job.dat").read_text().splitlines()]
    reactions = np.array([[float(v) for v in r[1:]] for r in rows if len(r) == 4 and r[0].isdigit()])
    assert len(reactions) == len(base)
    assert reactions.sum(axis=0) == pytest.approx((0.0, 0.0, 1000.0), abs=1e-6)


def test_two_disjoint_solids_fill_both(tmp_path):
    """Two 10 mm cubes, 10 mm apart: 16 corners, 2 * 1.0e-6 m3."""
    from OCP.BRep import BRep_Builder
    from OCP.BRepPrimAPI import BRepPrimAPI_MakeBox
    from OCP.gp import gp_Pnt
    from OCP.TopoDS import TopoDS_Compound

    pair, builder = TopoDS_Compound(), BRep_Builder()
    builder.MakeCompound(pair)
    builder.Add(pair, BRepPrimAPI_MakeBox(10.0, 10.0, 10.0).Shape())
    builder.Add(pair, BRepPrimAPI_MakeBox(gp_Pnt(20.0, 0.0, 0.0), 10.0, 10.0, 10.0).Shape())
    nodes, tets = mesh_step_tetra(_step(pair, tmp_path / "two.step"), 1e-3)
    assert len(nodes) == 16
    assert tet_volumes(nodes, tets).sum() == pytest.approx(2.0e-6, rel=1e-12)


@pytest.mark.parametrize(
    "shape, exact",
    [
        ("sphere", 4.0 / 3.0 * math.pi * 0.010**3),
        ("cone", math.pi * 0.010**2 * 0.020 / 3.0),
        ("hemisphere", 2.0 / 3.0 * math.pi * 0.010**3),
    ],
)
@pytest.mark.parametrize("angular", [np.float64(0.5), np.int64(1)])
def test_pole_and_apex_solids_fill(tmp_path, shape, exact, angular):
    """A pole or apex leaves zero-area facets; they are dropped, not refused."""
    from OCP.BRepPrimAPI import BRepPrimAPI_MakeCone, BRepPrimAPI_MakeSphere

    solid = {
        "sphere": lambda: BRepPrimAPI_MakeSphere(10.0).Shape(),
        "cone": lambda: BRepPrimAPI_MakeCone(10.0, 0.0, 20.0).Shape(),
        "hemisphere": lambda: BRepPrimAPI_MakeSphere(10.0, 0.0, math.pi / 2).Shape(),
    }[shape]()
    nodes, tets = mesh_step_tetra(_step(solid, tmp_path / f"{shape}.step"), 5e-5, angular)
    volumes = tet_volumes(nodes, tets)
    assert (volumes > 0).all()
    assert 0.99 * exact < volumes.sum() < exact
    assert not gmsh.isInitialized()


def test_coplanar_roundoff_cannot_make_an_element(tmp_path):
    nodes = [[0, 0, 0], [.1, 0, .3], [0, .1, .3], [.1, .1, .6]]
    with pytest.raises(ValueError, match="positive volume"):
        write_c3d4_inp(nodes, UNIT_TET, tmp_path / "flat.inp")


def test_unsigned_nodes_keep_signed_orientation():
    assert tet_volumes(UNIT_NODES.astype(np.uint16), np.array([[0, 2, 1, 3]])) == pytest.approx([-1 / 6])


def test_closed_surface_at_survey_coordinates():
    from digitalmodel.cad.step_volume import _surface_volume

    points = UNIT_NODES * .1 + [500000, 4000000, 100]
    faces = np.array([[0, 2, 1], [0, 1, 3], [0, 3, 2], [1, 2, 3]])
    assert _surface_volume(points, faces) == pytest.approx(.1**3 / 6)


@pytest.mark.parametrize("tets", [
    np.array([[0, 1, 2, -1]]), np.ma.array(UNIT_TET, mask=[[0, 0, 0, 1]]),
])
def test_bad_indices_cannot_give_volume(tets):
    with pytest.raises((TypeError, ValueError)):
        tet_volumes(UNIT_NODES, tets)


def test_boolean_index_cannot_enter_deck(tmp_path):
    path = tmp_path / "bad.inp"
    with pytest.raises(TypeError):
        write_c3d4_inp(UNIT_NODES, [[0, True, 2, 3]], path)
    assert not path.exists()
