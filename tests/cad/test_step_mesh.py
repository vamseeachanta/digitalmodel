"""STEP to triangle surface, then STL and glTF (issue #3297).

Hand values, STEP written in millimetres:
- box 10 x 20 x 30 mm: 6 planar faces of 2 triangles with 4 own nodes each,
  so 12 triangles and 24 points; the divergence-theorem volume of the outward
  triangles is 10 * 20 * 30 mm3 = 6.0e-6 m3.
- cylinder radius 10 mm, height 20 mm: every node lies on the solid, so
  radius <= 0.010 m and 0 <= z <= 0.020 m; the inscribed facets give a volume
  below pi * 0.010**2 * 0.020 = 6.283185e-6 m3, and above it less 1 percent
  with a 0.05 mm chord deflection (a 2.3 degree chord step is enough).
- the same box with a radius 2 mm hole through z at (5, 10) mm: the hole wall
  is a reversed face; volume 6000 - pi * 2**2 * 30 = 5623.009 mm3, and the
  inscribed hole polygon leaves the faceted solid slightly above that.
- the box moved to the corner (5, -10, 2) mm beside a free 50 x 50 mm face at
  z = 100 mm: only the box is a solid, so 12 triangles, extent (0.005, -0.010,
  0.002) to (0.015, 0.010, 0.032) m and volume 6.0e-6 m3. Off the origin every
  face has x.n != 0, so a wrong-way face changes the volume. Before the fix the
  free face added 2 triangles and stretched the extent to (0.050, 0.050, 0.100).
- BRepMesh refuses deflections below Precision::Confusion = 1e-7 m and angles
  below Precision::Angular = 1e-12 rad (Standard_NumericError); the box meshes
  at both limits exactly, 12 triangles.
"""

import json
import math
import sys
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.cad import CadReadError
from digitalmodel.cad.export import write_gltf, write_stl
from digitalmodel.cad.step_mesh import tessellate_step

BAD_NUMBERS = [
    None, True, np.bool_(True), float("nan"), float("inf"), 0.0, -1e-3,
    1 + 2j, "0.001", np.timedelta64(1, "s"), np.datetime64("2026-01-01"),
    np.ma.masked,
]


@pytest.mark.parametrize("value", [None, True, np.bool_(True), 3, float("nan"), b"a.step"])
def test_non_path_input_refused(value, monkeypatch):
    monkeypatch.setitem(sys.modules, "OCP", None)
    with pytest.raises(TypeError, match="path"):
        tessellate_step(value, 1e-3)


@pytest.mark.parametrize("value", BAD_NUMBERS)
def test_bad_linear_deflection_refused(tmp_path, value, monkeypatch):
    monkeypatch.setitem(sys.modules, "OCP", None)
    (tmp_path / "p.step").write_text("x", encoding="ascii")
    with pytest.raises((TypeError, ValueError)):
        tessellate_step(tmp_path / "p.step", value)


@pytest.mark.parametrize("value", [*BAD_NUMBERS, 4.0])
def test_bad_angular_deflection_refused(tmp_path, value, monkeypatch):
    monkeypatch.setitem(sys.modules, "OCP", None)
    (tmp_path / "p.step").write_text("x", encoding="ascii")
    with pytest.raises((TypeError, ValueError)):
        tessellate_step(tmp_path / "p.step", 1e-3, value)


def test_missing_kernel_names_cad_extra(tmp_path, monkeypatch):
    (tmp_path / "p.step").write_text("x", encoding="ascii")
    monkeypatch.setitem(sys.modules, "OCP", None)
    with pytest.raises(ImportError, match=r"digitalmodel\[cad\]"):
        tessellate_step(tmp_path / "p.step", np.float32(1e-3), np.int32(1))


@pytest.mark.parametrize("linear", [9.99e-8, np.float32(9.99e-8), 1e-8, 1e-12, 5e-324])
def test_linear_deflection_below_kernel_limit_refused(tmp_path, linear, monkeypatch):
    monkeypatch.setitem(sys.modules, "OCP", None)
    path = tmp_path / "p.step"
    path.write_text("x", encoding="ascii")
    with pytest.raises(ValueError, match="linear_deflection_m"):
        tessellate_step(path, linear)


@pytest.mark.parametrize("angular", [9.99e-13, 1e-13, 5e-324])
def test_angular_deflection_below_kernel_limit_refused(tmp_path, angular, monkeypatch):
    monkeypatch.setitem(sys.modules, "OCP", None)
    path = tmp_path / "p.step"
    path.write_text("x", encoding="ascii")
    with pytest.raises(ValueError, match="angular_deflection_rad"):
        tessellate_step(path, 1e-3, angular)


# Per-test skip, not a module-level importorskip: the kernel-free tests above
# still run where OCP is absent or cannot load (the PR fast gate's test extra
# installs a wheel whose VTK library is missing, so find_spec is not enough).
try:
    import OCP  # noqa: F401

    _HAVE_OCP = True
except ImportError:
    _HAVE_OCP = False

needs_ocp = pytest.mark.skipif(not _HAVE_OCP, reason="STEP kernel requires digitalmodel[cad]")


def _write_step(shape, path: Path) -> Path:
    from OCP.IFSelect import IFSelect_RetDone
    from OCP.Interface import Interface_Static
    from OCP.STEPControl import STEPControl_AsIs, STEPControl_Controller, STEPControl_Writer

    STEPControl_Controller.Init_s()
    Interface_Static.SetCVal_s("write.step.unit", "MM")
    writer = STEPControl_Writer()
    writer.Transfer(shape, STEPControl_AsIs)
    assert writer.Write(str(path)) == IFSelect_RetDone
    return path


def _volume(geometry) -> float:
    total = 0.0
    for entity in geometry.entities:
        a, b, c = (np.array(geometry.points[i]) for i in entity.indices)
        total += float(np.dot(a, np.cross(b, c))) / 6.0
    return total


@needs_ocp
def test_box_triangles_volume_and_exports(tmp_path):
    from OCP.BRepPrimAPI import BRepPrimAPI_MakeBox

    path = _write_step(BRepPrimAPI_MakeBox(10.0, 20.0, 30.0).Shape(), tmp_path / "box.step")
    geometry = tessellate_step(path, 1e-3)
    assert geometry.units == "m" and geometry.format == "step"
    assert len(geometry.entities) == 12 and len(geometry.points) == 24
    assert all(e.kind == "triangle" for e in geometry.entities)
    assert _volume(geometry) == pytest.approx(6.0e-6, rel=1e-9)
    assert np.max(geometry.points, axis=0) == pytest.approx((0.010, 0.020, 0.030), abs=1e-12)

    assert write_stl(geometry, tmp_path / "box.stl")["facets"] == 12
    assert (tmp_path / "box.stl").stat().st_size == 84 + 50 * 12
    write_gltf(geometry, tmp_path / "box.gltf")
    assert json.loads((tmp_path / "box.gltf").read_text())["asset"]["version"] == "2.0"


@needs_ocp
def test_cylinder_nodes_on_surface_and_volume_converges(tmp_path):
    from OCP.BRepPrimAPI import BRepPrimAPI_MakeCylinder

    path = _write_step(BRepPrimAPI_MakeCylinder(10.0, 20.0).Shape(), tmp_path / "cyl.stp")
    geometry = tessellate_step(str(path), 5e-5, 0.04)
    points = np.array(geometry.points)
    assert np.hypot(points[:, 0], points[:, 1]).max() <= 0.010 + 1e-12
    assert points[:, 2].min() == pytest.approx(0.0, abs=1e-12)
    assert points[:, 2].max() == pytest.approx(0.020, abs=1e-12)
    exact = math.pi * 0.010**2 * 0.020
    assert 0.99 * exact < _volume(geometry) < exact
    write_stl(geometry, tmp_path / "cyl.stl")


@needs_ocp
def test_reversed_hole_face_flipped_outward(tmp_path):
    from OCP.BRepAlgoAPI import BRepAlgoAPI_Cut
    from OCP.BRepPrimAPI import BRepPrimAPI_MakeBox, BRepPrimAPI_MakeCylinder
    from OCP.gp import gp_Ax2, gp_Dir, gp_Pnt

    box = BRepPrimAPI_MakeBox(10.0, 20.0, 30.0).Shape()
    hole = BRepPrimAPI_MakeCylinder(gp_Ax2(gp_Pnt(5.0, 10.0, -1.0), gp_Dir(0, 0, 1)), 2.0, 32.0)
    path = _write_step(BRepAlgoAPI_Cut(box, hole.Shape()).Shape(), tmp_path / "holed.step")
    exact = (6000.0 - math.pi * 4.0 * 30.0) * 1e-9
    volume = _volume(tessellate_step(path, 1e-5, 0.04))
    assert exact < volume < exact * (1 + 1e-3)


@needs_ocp
@pytest.mark.parametrize("text", ["not a step file\n", ""])
def test_malformed_text_refused(tmp_path, text):
    (tmp_path / "bad.step").write_text(text, encoding="ascii")
    with pytest.raises(CadReadError):
        tessellate_step(tmp_path / "bad.step", 1e-3)


@needs_ocp
def test_shape_without_solid_refused(tmp_path):
    from OCP.BRepBuilderAPI import BRepBuilderAPI_MakeFace
    from OCP.gp import gp_Pln

    face = BRepBuilderAPI_MakeFace(gp_Pln(), 0.0, 1.0, 0.0, 1.0).Face()
    with pytest.raises(CadReadError, match="no solid"):
        tessellate_step(_write_step(face, tmp_path / "face.step"), 1e-3)


@needs_ocp
def test_free_face_beside_solid_not_meshed(tmp_path):
    from OCP.BRep import BRep_Builder
    from OCP.BRepBuilderAPI import BRepBuilderAPI_MakeFace
    from OCP.BRepPrimAPI import BRepPrimAPI_MakeBox
    from OCP.gp import gp_Ax3, gp_Dir, gp_Pln, gp_Pnt
    from OCP.TopoDS import TopoDS_Compound

    compound = TopoDS_Compound()
    builder = BRep_Builder()
    builder.MakeCompound(compound)
    builder.Add(compound, BRepPrimAPI_MakeBox(gp_Pnt(5.0, -10.0, 2.0), 10.0, 20.0, 30.0).Shape())
    plane = gp_Pln(gp_Ax3(gp_Pnt(0.0, 0.0, 100.0), gp_Dir(0, 0, 1)))
    builder.Add(compound, BRepBuilderAPI_MakeFace(plane, 0.0, 50.0, 0.0, 50.0).Face())
    geometry = tessellate_step(_write_step(compound, tmp_path / "box_face.step"), 1e-3)
    assert len(geometry.entities) == 12 and len(geometry.points) == 24
    points = np.array(geometry.points)
    assert points.min(axis=0) == pytest.approx((0.005, -0.010, 0.002), abs=1e-12)
    assert points.max(axis=0) == pytest.approx((0.015, 0.010, 0.032), abs=1e-12)
    assert _volume(geometry) == pytest.approx(6.0e-6, rel=1e-9)
    assert write_stl(geometry, tmp_path / "box_face.stl")["facets"] == 12


@needs_ocp
@pytest.mark.parametrize("linear", [1e-7, np.float32(1e-7), np.int64(1), 1e300])
def test_linear_deflection_at_kernel_limit_meshes(tmp_path, linear):
    from OCP.BRepPrimAPI import BRepPrimAPI_MakeBox

    path = _write_step(BRepPrimAPI_MakeBox(10.0, 20.0, 30.0).Shape(), tmp_path / "box.step")
    geometry = tessellate_step(path, linear)
    assert len(geometry.entities) == 12
    assert _volume(geometry) == pytest.approx(6.0e-6, rel=1e-9)


@needs_ocp
@pytest.mark.parametrize("angular", [1e-12, np.int64(1), np.float64(math.pi)])
def test_angular_deflection_at_kernel_limit_meshes(tmp_path, angular):
    from OCP.BRepPrimAPI import BRepPrimAPI_MakeBox

    path = _write_step(BRepPrimAPI_MakeBox(10.0, 20.0, 30.0).Shape(), tmp_path / "box.step")
    geometry = tessellate_step(path, 1e-3, angular)
    assert len(geometry.entities) == 12
    assert _volume(geometry) == pytest.approx(6.0e-6, rel=1e-9)


@needs_ocp
def test_kernel_itself_refuses_below_the_limits():
    """The limits are the kernel's: BRepMesh raises just below each one."""
    from OCP.BRepMesh import BRepMesh_IncrementalMesh
    from OCP.BRepPrimAPI import BRepPrimAPI_MakeBox

    box = BRepPrimAPI_MakeBox(10.0, 20.0, 30.0).Shape()
    BRepMesh_IncrementalMesh(box, 1e-7, False, 1e-12, True)
    for linear, angular in ((9.99e-8, 0.5), (1e-3, 9.99e-13)):
        with pytest.raises(Exception, match="invalid parameter"):
            BRepMesh_IncrementalMesh(box, linear, False, angular, True)


def test_angular_deflection_describes_edge_discretisation():
    # OpenCASCADE meshing guide, BRepMesh edge discretisation.
    doc = tessellate_step.__doc__
    assert "successive polyline segments" in doc
    assert "adjacent facet normals" not in doc
