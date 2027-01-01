"""Independent dimensions for synthetic OCCT exports. No external CAD files."""

import pytest

from digitalmodel.cad import CadReadError, UnitsError, read_cad

pytest.importorskip("OCP")
from OCP.BRepBuilderAPI import BRepBuilderAPI_MakeFace
from OCP.BRepPrimAPI import BRepPrimAPI_MakeBox
from OCP.gp import gp_Pln, gp_Pnt, gp_Dir
from OCP.IGESControl import IGESControl_Writer
from OCP.STEPControl import STEPControl_AsIs, STEPControl_Writer


def box(path):
    writer = STEPControl_Writer()
    writer.Transfer(BRepPrimAPI_MakeBox(1000, 2000, 3000).Shape(), STEPControl_AsIs)
    writer.Write(str(path))
    return path


def surface(path, unit="MM"):
    # A translated plane, 2 by 1 international inches in millimetres.
    plane = gp_Pln(gp_Pnt(0, 0, 25.4), gp_Dir(0, 0, 1))
    writer = IGESControl_Writer(unit, 0)
    writer.AddShape(BRepBuilderAPI_MakeFace(plane, 0, 50.8, 0, 25.4).Face())
    writer.Write(str(path))
    return path


@pytest.mark.parametrize("suffix", ["step", "STP"])
def test_step_solid_dimensions_and_winding(tmp_path, suffix):
    path = box(tmp_path / f"box.{suffix}")
    shape = read_cad(path)
    assert shape.format == "step"
    assert shape.unit_decision.source_units == "mm"
    assert set(shape.points) == {
        (x, y, z) for x in (0, 1) for y in (0, 2) for z in (0, 3)
    }
    # Divergence theorem for this closed box only. Signed volume = 1*2*3 m³.
    volume = 0
    for face in shape.entities:
        assert face.kind == "triangle"
        a, b, c = (shape.points[i] for i in face.indices)
        volume += (
            sum(a[i] * (b[i - 2] * c[i - 1] - b[i - 1] * c[i - 2]) for i in range(3))
            / 6
        )
    assert volume == pytest.approx(6)
    with pytest.raises(UnitsError, match="conflict"):
        read_cad(path, units="m")


@pytest.mark.parametrize(
    "suffix,unit,symbol", [("iges", "MM", "mm"), ("igs", "IN", "in")]
)
def test_iges_open_face(tmp_path, suffix, unit, symbol):
    path = surface(tmp_path / f"plane.{suffix}", unit)
    shape = read_cad(path, units=symbol)
    assert shape.format == "iges"
    assert shape.unit_decision.basis == "file_and_caller"
    # 1 in = 0.0254 m exactly. No solid-volume assumption for an open face.
    assert tuple(map(max, zip(*shape.points))) == pytest.approx(
        (0.0508, 0.0254, 0.0254)
    )
    assert min(z for x, y, z in shape.points) == pytest.approx(0.0254)
    with pytest.raises(UnitsError, match="conflict"):
        read_cad(path, units="ft")


def test_missing_iges_units_do_not_inherit_kernel_default(tmp_path):
    path = surface(tmp_path / "plane.igs")
    path.write_text(path.read_text().replace(",1.,2,2HMM,", ",1., ,    ,"))
    with pytest.raises(UnitsError, match="explicitly"):
        read_cad(path)
    shape = read_cad(path, units="cm")
    assert shape.unit_decision.basis == "caller"
    assert max(x for x, y, z in shape.points) == pytest.approx(0.508)


@pytest.mark.parametrize("suffix", ["step", "igs"])
def test_corrupt_exchange(tmp_path, suffix):
    path = tmp_path / f"empty.{suffix}"
    path.write_text("invalid")
    with pytest.raises(CadReadError):
        read_cad(path)


def test_step_without_length_context_needs_caller(tmp_path):
    import re

    path = box(tmp_path / "no_length.step")
    # Remove only the length reference, retaining both angular units.
    text, edits = re.subn(
        r"(GLOBAL_UNIT_ASSIGNED_CONTEXT\s*\(\()#\d+,", r"\1", path.read_text()
    )
    assert edits == 1
    path.write_text(text)
    with pytest.raises(UnitsError, match="explicitly"):
        read_cad(path)
    shape = read_cad(path, units="cm")
    assert shape.unit_decision.basis == "caller"
    assert max(shape.points) == pytest.approx((10, 20, 30))


@pytest.fixture
def forbid_transfer(monkeypatch):
    from OCP.STEPControl import STEPControl_Reader

    # An infinite line point crashes the native transfer, so never reach it.
    monkeypatch.setattr(
        STEPControl_Reader,
        "TransferRoots",
        lambda self: pytest.fail("Reached transfer"),
    )


def _replace_point(path, owner, coordinates):
    """Rewrite the location point of the first entity matching ``owner``."""
    import re

    text = path.read_text()
    point = re.search(owner, text)[1]
    old = re.search(rf"^{point} = CARTESIAN_POINT\('',\([^)]*\)\);", text, re.M)[0]
    path.write_text(
        text.replace(old, f"{point} = CARTESIAN_POINT('',({coordinates}));")
    )


# First PLANE placement location; first LINE (3D edge) point;
# first VERTEX_POINT geometry; first pcurve LINE in a DEFINITIONAL_REPRESENTATION.
PLANE = r"= PLANE\('',#\d+\);\s*#\d+ = AXIS2_PLACEMENT_3D\('',(#\d+),"
LINE3D = r"SURFACE_CURVE\('',#\d+,.*\n#\d+ = LINE\('',(#\d+),"
VERTEX = r"VERTEX_POINT\('',(#\d+)\)"
PCURVE = r"DEFINITIONAL_REPRESENTATION\('',\(#\d+\),#\d+\);\s*#\d+ = LINE\('',(#\d+),"


@pytest.mark.parametrize("units", [None, "mm"])
@pytest.mark.parametrize(
    "owner,coordinates",
    [
        (PLANE, "0.,0."),  # repro 1: one face was dropped silently
        (PLANE, "1.E+999,0."),
        (PLANE, "$,0.,0."),  # unset coordinate
        (LINE3D, "1.E+999,0.,0."),  # repro 2: native access violation
        (LINE3D, "-1.E+999,0.,0."),
        (LINE3D, "0.,0."),  # 3D direction, 2D point
        (VERTEX, "0.,0."),
        (PCURVE, "0.,1.E+999"),  # parameter-space points must be finite too
        (PCURVE, "0.,0.,0."),  # 2D direction, 3D point
    ],
    ids=[
        "plane-xy",
        "plane-inf",
        "plane-unset",
        "line-inf",
        "line-neg-inf",
        "line-xy",
        "vertex-xy",
        "pcurve-inf",
        "pcurve-xyz",
    ],
)
def test_step_rejects_invalid_cartesian_points(
    tmp_path, forbid_transfer, owner, coordinates, units
):
    path = box(tmp_path / "point.step")
    _replace_point(path, owner, coordinates)
    with pytest.raises(CadReadError, match="coordinate"):
        read_cad(path, units=units)


@pytest.mark.parametrize(
    "owner", [PLANE, LINE3D, VERTEX, PCURVE], ids=["plane", "line", "vertex", "pcurve"]
)
def test_step_finite_points_still_read(tmp_path, owner):
    # Control: the same rewrite with a valid point reads the full box.
    path = box(tmp_path / "finite.step")
    value = "0.,0." if owner == PCURVE else "0.,0.,0."
    _replace_point(path, owner, value)
    shape = read_cad(path)
    assert len(shape.entities) == 12  # 6 faces x 2 triangles
    assert tuple(map(max, zip(*shape.points))) == pytest.approx((1, 2, 3))


def test_iges_name_must_agree_with_flag(tmp_path):
    path = surface(tmp_path / "conflict.igs")
    path.write_text(path.read_text().replace(",1.,2,2HMM,", ",1.,1,2HMM,"))
    with pytest.raises(UnitsError, match="conflict"):
        read_cad(path)


def test_iges_transfer_in_metres_does_not_scale_twice(tmp_path):
    from OCP.Interface import Interface_Static

    path = surface(tmp_path / "plane.igs")
    previous = Interface_Static.CVal_s("xstep.cascade.unit")
    try:
        assert Interface_Static.SetCVal_s("xstep.cascade.unit", "M")
        # The long edge is two international inches in any kernel unit.
        assert max(x for x, _, _ in read_cad(path).points) == pytest.approx(0.0508)
    finally:
        Interface_Static.SetCVal_s("xstep.cascade.unit", previous)


@pytest.mark.parametrize("scale", ["0.", "2."])
def test_iges_refuses_unsupported_model_scale(tmp_path, scale):
    path = surface(tmp_path / "scaled.igs")
    path.write_text(path.read_text().replace(",1.,2,2HMM,", f",{scale},2,2HMM,"))
    with pytest.raises(UnitsError, match="scale"):
        read_cad(path)


@pytest.mark.parametrize("scale", [True, False, 0.0, -1.0])
def test_triangulation_cannot_collapse_or_reflect_the_shape(scale):
    from digitalmodel.cad.exchange import _triangulate
    from digitalmodel.cad.units import resolve_units

    shape = BRepPrimAPI_MakeBox(1, 2, 3).Shape()
    with pytest.raises(UnitsError, match="scale"):
        _triangulate(shape, scale, resolve_units("mm", None), "step")
