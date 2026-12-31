"""STEP validity, bounding box and volume checks (issue #3297).

Hand values for the synthetic solids, all written to STEP in millimetres:
- box 10 x 20 x 30 mm with its corner at (5, -10, 0) mm: volume
  10 * 20 * 30 = 6000 mm3 = 6.0e-6 m3; bounding box (0.005, -0.010, 0.000) m
  to (0.015, 0.010, 0.030) m.
- cylinder radius 10 mm, height 20 mm on the z axis: volume
  pi * 10**2 * 20 = 6283.185 mm3 = 6.283185e-6 m3; bounding box
  (-0.010, -0.010, 0.000) m to (0.010, 0.010, 0.020) m.
- two separate boxes of 1 x 1 x 1 mm: solid count 2, volume 2.0e-9 m3.
"""

import math
import sys
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.cad import CadReadError
from digitalmodel.cad.step_check import StepCheck, check_step


@pytest.mark.parametrize(
    "value",
    [None, True, np.bool_(True), 3, np.int32(3), 1.5, float("nan"), 1 + 2j, b"a.step"],
)
def test_non_path_input_refused_before_kernel_import(value, monkeypatch):
    monkeypatch.setitem(sys.modules, "OCP", None)
    with pytest.raises(TypeError, match="path"):
        check_step(value)


def test_missing_kernel_names_cad_extra(tmp_path, monkeypatch):
    source = tmp_path / "part.step"
    source.write_text("ISO-10303-21;\n", encoding="ascii")
    monkeypatch.setitem(sys.modules, "OCP", None)
    with pytest.raises(ImportError, match=r"digitalmodel\[cad\]"):
        check_step(source)


@pytest.mark.parametrize("name", ["", "absent.step"])
def test_missing_file_refused(tmp_path, name, monkeypatch):
    monkeypatch.setitem(sys.modules, "OCP", None)
    with pytest.raises(CadReadError, match="not found"):
        check_step(tmp_path / name if name else "")


ocp = pytest.importorskip("OCP", reason="STEP kernel requires digitalmodel[cad]")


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


def _box(dx, dy, dz, corner=(0.0, 0.0, 0.0)):
    from OCP.BRepPrimAPI import BRepPrimAPI_MakeBox
    from OCP.gp import gp_Pnt

    return BRepPrimAPI_MakeBox(gp_Pnt(*corner), dx, dy, dz).Shape()


def test_box_volume_and_bounding_box_in_metres(tmp_path):
    path = _write_step(_box(10.0, 20.0, 30.0, (5.0, -10.0, 0.0)), tmp_path / "box.step")
    result = check_step(path)
    assert isinstance(result, StepCheck)
    assert result.valid is True
    assert result.solid_count == 1
    assert result.volume_m3 == pytest.approx(6.0e-6, rel=1e-9)
    assert result.bbox_min_m == pytest.approx((0.005, -0.010, 0.000), abs=1e-12)
    assert result.bbox_max_m == pytest.approx((0.015, 0.010, 0.030), abs=1e-12)


def test_cylinder_volume_matches_closed_form(tmp_path):
    from OCP.BRepPrimAPI import BRepPrimAPI_MakeCylinder

    path = _write_step(BRepPrimAPI_MakeCylinder(10.0, 20.0).Shape(), tmp_path / "cyl.stp")
    result = check_step(str(path))
    assert result.valid is True
    assert result.volume_m3 == pytest.approx(math.pi * 100.0 * 20.0 * 1e-9, rel=1e-9)
    assert result.bbox_min_m == pytest.approx((-0.010, -0.010, 0.000), abs=1e-9)
    assert result.bbox_max_m == pytest.approx((0.010, 0.010, 0.020), abs=1e-9)


def test_two_solids_counted_and_summed(tmp_path):
    from OCP.BRep import BRep_Builder
    from OCP.TopoDS import TopoDS_Compound

    compound = TopoDS_Compound()
    builder = BRep_Builder()
    builder.MakeCompound(compound)
    builder.Add(compound, _box(1.0, 1.0, 1.0))
    builder.Add(compound, _box(1.0, 1.0, 1.0, (5.0, 0.0, 0.0)))
    result = check_step(_write_step(compound, tmp_path / "pair.step"))
    assert result.solid_count == 2
    assert result.volume_m3 == pytest.approx(2.0e-9, rel=1e-9)
    assert result.bbox_max_m == pytest.approx((0.006, 0.001, 0.001), abs=1e-12)


def test_shape_without_solid_refused(tmp_path):
    from OCP.BRepBuilderAPI import BRepBuilderAPI_MakeFace
    from OCP.gp import gp_Pln

    face = BRepBuilderAPI_MakeFace(gp_Pln(), 0.0, 1.0, 0.0, 1.0).Face()
    with pytest.raises(CadReadError, match="no solid"):
        check_step(_write_step(face, tmp_path / "face.step"))


@pytest.mark.parametrize("text", ["not a step file\n", "ISO-10303-21;\nHEADER;\n", ""])
def test_malformed_text_refused(tmp_path, text):
    path = tmp_path / "bad.step"
    path.write_text(text, encoding="ascii")
    with pytest.raises(CadReadError):
        check_step(path)


def test_directory_refused(tmp_path):
    with pytest.raises(CadReadError, match="not found"):
        check_step(tmp_path)


def _compound(*shapes):
    from OCP.BRep import BRep_Builder
    from OCP.TopoDS import TopoDS_Compound

    compound = TopoDS_Compound()
    builder = BRep_Builder()
    builder.MakeCompound(compound)
    for shape in shapes:
        builder.Add(compound, shape)
    return compound


def test_free_face_beside_solid_does_not_enter_volume(tmp_path):
    # #6795 follow-up: box 10 x 20 x 30 mm = 6000 mm3 = 6.0e-6 m3; a free
    # 50 x 50 mm face at z = 100 mm belongs to no solid and adds no volume.
    from OCP.BRepBuilderAPI import BRepBuilderAPI_MakeFace
    from OCP.gp import gp_Dir, gp_Pln, gp_Pnt

    face = BRepBuilderAPI_MakeFace(gp_Pln(gp_Pnt(0, 0, 100), gp_Dir(0, 0, 1)), 0, 50, 0, 50).Face()
    path = _write_step(_compound(_box(10.0, 20.0, 30.0), face), tmp_path / "box_face.step")
    result = check_step(path)
    assert result.valid is True
    assert result.solid_count == 1
    assert result.volume_m3 == pytest.approx(6.0e-6, rel=1e-9)
    assert result.free_face_count == 1


def test_free_closed_shell_beside_solid_does_not_enter_volume(tmp_path):
    # A closed 1 mm cube shell that is not a solid: 6 free faces, +0 mm3.
    from OCP.TopExp import TopExp_Explorer
    from OCP.TopAbs import TopAbs_SHELL

    shell = TopExp_Explorer(_box(1.0, 1.0, 1.0, (50.0, 0.0, 0.0)), TopAbs_SHELL).Current()
    path = _write_step(_compound(_box(10.0, 20.0, 30.0), shell), tmp_path / "box_shell.step")
    result = check_step(path)
    assert result.solid_count == 1
    assert result.volume_m3 == pytest.approx(6.0e-6, rel=1e-9)
    assert result.free_face_count == 6


def test_single_box_has_no_free_face(tmp_path):
    result = check_step(_write_step(_box(10.0, 20.0, 30.0), tmp_path / "box.step"))
    assert result.free_face_count == 0
    assert result.volume_m3 == pytest.approx(6.0e-6, rel=1e-9)
