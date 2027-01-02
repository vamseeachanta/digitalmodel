"""Independent dimensions for synthetic OCCT exports. No external CAD files."""

import re

import pytest

from digitalmodel.cad import CadReadError, UnitsError, read_cad

pytest.importorskip("OCP")
from OCP.BRepBuilderAPI import BRepBuilderAPI_MakeFace
from OCP.BRepPrimAPI import BRepPrimAPI_MakeBox
from OCP.gp import gp_Pln, gp_Pnt, gp_Dir
from OCP.IGESControl import IGESControl_Writer
from OCP.STEPControl import STEPControl_AsIs, STEPControl_Reader, STEPControl_Writer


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
    # Keep malformed vertices away from the native transfer even on regression.
    monkeypatch.setattr(
        STEPControl_Reader,
        "TransferRoots",
        lambda self: pytest.fail("Reached transfer"),
    )


@pytest.mark.parametrize("units", [None, "mm"])
@pytest.mark.parametrize(
    "coordinates", ["$,0.,0.", "0.,0.", "0.,0.,0.,3000.", "1.E+999,0.,0."]
)
def test_step_invalid_vertex_coordinates(tmp_path, forbid_transfer, coordinates, units):
    path = box(tmp_path / "vertex.step")
    text = path.read_text()
    vertex = re.search(r"VERTEX_POINT\('',(#\d+)\)", text)[1]
    point = f"{vertex} = CARTESIAN_POINT('',"
    assert point + "(0.,0.,0.)" in text
    path.write_text(text.replace(point + "(0.,0.,0.)", f"{point}({coordinates})"))
    with pytest.raises(CadReadError, match="coordinate"):
        read_cad(path, units=units)


def test_step_bad_prefix_is_not_metres(tmp_path):
    path = box(tmp_path / "bad-prefix.step")
    path.write_text(path.read_text().replace(".MILLI.", ".BAD."))
    with pytest.raises(UnitsError):
        read_cad(path)


@pytest.mark.parametrize("extra", ["#900", "#999"])
def test_step_conflicting_or_unresolved_context_unit(tmp_path, extra):
    path = box(tmp_path / "mixed.step")
    # 1000 mm = 1 m, while 1000 m = 1000 m. #999 has no definition.
    text, edits = re.subn(
        r"(GLOBAL_UNIT_ASSIGNED_CONTEXT\s*\(\(#\d+,)", rf"\1{extra},", path.read_text()
    )
    assert edits == 1
    text = text.replace(
        "ENDSEC;\nEND-ISO",
        "#900 = ( LENGTH_UNIT() NAMED_UNIT(*) SI_UNIT($,.METRE.) );\nENDSEC;\nEND-ISO",
    )
    path.write_text(text)
    with pytest.raises(UnitsError):
        read_cad(path)


METRE_MM = "( LENGTH_UNIT() NAMED_UNIT(*) SI_UNIT(.MILLI.,.METRE.) )"
LENGTH_DIM = "1.,0.,0.,0.,0.,0.,0."
INCH = f"""( CONVERSION_BASED_UNIT('INCH',#900) LENGTH_UNIT() NAMED_UNIT(#901) );
#900 = LENGTH_MEASURE_WITH_UNIT(LENGTH_MEASURE(25.4),#902);
#901 = DIMENSIONAL_EXPONENTS({LENGTH_DIM});
#902 = {METRE_MM}"""


@pytest.mark.parametrize(
    "declaration,units",
    [(METRE_MM, None), (METRE_MM, "mm"), (INCH, None), (INCH, "in")],
    ids=["direct", "direct-mm", "target", "target-in"],
)
def test_step_si_length_requires_derived_dimensions(
    tmp_path, forbid_transfer, declaration, units
):
    path = box(tmp_path / "explicit-dimensions.step")
    # Only the SI metre carries time dimensions. The inch still has length
    # dimensions and its original factor of 25.4 millimetres.
    invalid = declaration.replace("NAMED_UNIT(*)", "NAMED_UNIT(#903)")
    invalid += ";\n#903 = DIMENSIONAL_EXPONENTS(0.,0.,1.,0.,0.,0.,0.)"
    path.write_text(path.read_text().replace(METRE_MM, invalid))
    with pytest.raises(UnitsError, match="dimensions"):
        read_cad(path, units=units)


@pytest.mark.parametrize("units", [None, "in"])
def test_step_angle_cannot_declare_length(tmp_path, units):
    path = box(tmp_path / "angle.step")
    text = path.read_text().replace(METRE_MM, INCH)
    path.write_text(text)
    assert max(x for x, _, _ in read_cad(path, units=units).points) == pytest.approx(
        25.4
    )
    path.write_text(
        text.replace(
            "LENGTH_UNIT() NAMED_UNIT(#901)", "NAMED_UNIT(#901) PLANE_ANGLE_UNIT()"
        )
    )
    with pytest.raises(UnitsError, match="length measure"):
        read_cad(path, units=units)


def test_step_dimension_load_error_overrides_numeric_values(tmp_path):
    from OCP.StepBasic import StepBasic_DimensionalExponents

    from digitalmodel.cad.exchange import _check_step_model

    path = box(tmp_path / "missing-exponent.step")
    missing = INCH.replace(LENGTH_DIM, "1.,$,0.,0.,0.,0.,0.")
    path.write_text(path.read_text().replace(METRE_MM, missing))
    reader = STEPControl_Reader()
    reader.ReadFile(str(path))
    model = reader.StepModel()
    # A failed read leaves the value unspecified. Reproduce the case where
    # the stored number happens to equal the required zero mass exponent.
    (index,) = (
        i
        for i in range(1, model.NbEntities() + 1)
        if isinstance(model.Value(i), StepBasic_DimensionalExponents)
    )
    assert model.IsErrorEntity(index)
    model.Value(index).SetMassExponent(0.0)
    with pytest.raises(UnitsError, match="dimensions"):
        _check_step_model(model)


@pytest.mark.parametrize("factor", ["1.", "-1."])
def test_step_inch_factor_must_agree_with_name(tmp_path, factor):
    path = box(tmp_path / "inch.step")
    text = path.read_text().replace(METRE_MM, INCH)
    path.write_text(text)
    # NIST SP 811 (2008), Appendix B.8. 1000 in × 0.0254 m/in = 25.4 m.
    assert max(x for x, _, _ in read_cad(path).points) == pytest.approx(25.4)
    path.write_text(text.replace("LENGTH_MEASURE(25.4)", f"LENGTH_MEASURE({factor})"))
    with pytest.raises(UnitsError):
        read_cad(path)


@pytest.mark.parametrize("units", [None, "mm"])
def test_step_direct_si_length_requires_metre(tmp_path, units):
    path = box(tmp_path / "seconds.step")
    assert max(x for x, _, _ in read_cad(path, units=units).points) == pytest.approx(1)
    seconds = "( LENGTH_UNIT() NAMED_UNIT(*) SI_UNIT($,.SECOND.) )"
    path.write_text(path.read_text().replace(METRE_MM, seconds))
    with pytest.raises(UnitsError, match="metre"):
        read_cad(path, units=units)


@pytest.mark.parametrize("units", [None, "in"])
@pytest.mark.parametrize(
    "entity,member",
    [
        ("LENGTH_MEASURE_WITH_UNIT", "PLANE_ANGLE_MEASURE"),
        ("PLANE_ANGLE_MEASURE_WITH_UNIT", "LENGTH_MEASURE"),
        ("PLANE_ANGLE_MEASURE_WITH_UNIT", "PLANE_ANGLE_MEASURE"),
    ],
)
def test_step_inch_requires_length_measure_and_value(tmp_path, units, entity, member):
    path = box(tmp_path / "inch-measure.step")
    text = path.read_text().replace(
        METRE_MM,
        f"""( CONVERSION_BASED_UNIT('INCH',#900) LENGTH_UNIT() NAMED_UNIT(#901) );
#900 = {entity}({member}(25.4),#902);
#901 = DIMENSIONAL_EXPONENTS({LENGTH_DIM});
#902 = {METRE_MM}""",
    )
    path.write_text(text)
    with pytest.raises(UnitsError, match="length measure"):
        read_cad(path, units=units)
    # A positive length is also a valid length member. 1000 in × 0.0254 m/in.
    path.write_text(
        text.replace(
            f"{entity}({member}(",
            "LENGTH_MEASURE_WITH_UNIT(POSITIVE_LENGTH_MEASURE(",
        )
    )
    assert max(x for x, _, _ in read_cad(path, units=units).points) == pytest.approx(
        25.4
    )


@pytest.mark.parametrize(
    "target,dims",
    [
        # 25.4 mrad has OCCT factor 25.4 but is an angle, not a length.
        ("( NAMED_UNIT(*) PLANE_ANGLE_UNIT() SI_UNIT(.MILLI.,.RADIAN.) )", LENGTH_DIM),
        # A length unit whose SI name is not the metre.
        ("( LENGTH_UNIT() NAMED_UNIT(*) SI_UNIT(.MILLI.,.SECOND.) )", LENGTH_DIM),
        # Metre target, but the inch is declared with time dimensions.
        (METRE_MM, "0.,0.,1.,0.,0.,0.,0."),
        # Metre target, but length squared.
        (METRE_MM, "2.,0.,0.,0.,0.,0.,0."),
    ],
)
def test_step_inch_reference_must_be_metre_length(tmp_path, target, dims):
    path = box(tmp_path / "inch-angle.step")
    text = path.read_text().replace(
        "( LENGTH_UNIT() NAMED_UNIT(*) SI_UNIT(.MILLI.,.METRE.) );",
        f"""( CONVERSION_BASED_UNIT('INCH',#900) LENGTH_UNIT() NAMED_UNIT(#901) );
#900 = LENGTH_MEASURE_WITH_UNIT(LENGTH_MEASURE(25.4),#902);
#901 = DIMENSIONAL_EXPONENTS({dims});
#902 = {target};""",
    )
    path.write_text(text)
    with pytest.raises(UnitsError):
        read_cad(path)
    # Control: the same file with an SI metre length target is accepted.
    good = text.replace(target, METRE_MM).replace(f"({dims})", f"({LENGTH_DIM})")
    path.write_text(good)
    assert max(x for x, _, _ in read_cad(path).points) == pytest.approx(25.4)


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
