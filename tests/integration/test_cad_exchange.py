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


@pytest.mark.parametrize(
    "owner", [PLANE, VERTEX, LINE3D, PCURVE], ids=["plane", "vertex", "line", "pcurve"]
)
def test_step_missing_required_point(tmp_path, forbid_transfer, owner):
    import re

    path = box(tmp_path / "missing.step")
    text = path.read_text()
    start, end = re.search(owner, text).span(1)
    path.write_text(text[:start] + "$" + text[end:])
    with pytest.raises(CadReadError, match="coordinate"):
        read_cad(path)


def _trimmed_box(path, owner, start=None, end=None):
    """Wrap the first edge or pcurve line without reusing its point as a trim."""
    import re

    text = box(path).read_text()
    line = text.rindex("LINE(", 0, re.search(owner, text).start(1))
    if start is None:
        trim = (
            "TRIMMED_CURVE('',#900,(PARAMETER_VALUE(0.)),"
            "(PARAMETER_VALUE(3000.)),.T.,.PARAMETER.);"
        )
    else:
        trim = (
            "TRIMMED_CURVE('',#900,(#901),(#902),.T.,.CARTESIAN.);\n"
            f"#901 = CARTESIAN_POINT('',({start}));\n"
            f"#902 = CARTESIAN_POINT('',({end}));"
        )
    path.write_text(text[:line] + trim + "\n#900 = " + text[line:])
    return path


@pytest.mark.parametrize(
    "owner,start,end",
    [
        (LINE3D, "0.,0.", "0.,0.,3000."),
        (LINE3D, "0.,0.,0.", "0.,0."),
        (PCURVE, "0.,0.", "3000.,0.,0."),
    ],
    ids=["xy-start", "xy-end", "xyz-pcurve"],
)
def test_step_wrong_trim_dimension(tmp_path, forbid_transfer, owner, start, end):
    path = _trimmed_box(tmp_path / "trim.step", owner, start, end)
    with pytest.raises(CadReadError, match="coordinate"):
        read_cad(path)


def test_step_2d_trim_cannot_supply_3d_curve(tmp_path, forbid_transfer):
    import re

    path = _trimmed_box(tmp_path / "shared.step", PCURVE, "0.,0.", "3000.,0.")
    text = path.read_text()
    trim = re.search(r"(#\d+) = TRIMMED_CURVE", text)[1]
    # Share the valid XY trim with the 3D curve of the same edge.
    path.write_text(re.sub(r"(?<=SURFACE_CURVE\('',)#\d+", trim, text, count=1))
    with pytest.raises(CadReadError, match="coordinate"):
        read_cad(path)


def test_step_pcurve_cannot_supply_surface_curve_3d(tmp_path, forbid_transfer):
    import re

    path = box(tmp_path / "surface-curve.step")
    text = path.read_text()
    pcurve = re.search(r"(#\d+) = PCURVE\(", text)[1]
    path.write_text(re.sub(r"(?<=SURFACE_CURVE\('',)#\d+", pcurve, text, count=1))
    with pytest.raises(CadReadError, match="3D curve cannot be a pcurve"):
        read_cad(path)


@pytest.mark.parametrize("start", ["$", "PARAMETER_VALUE(1.E+999)"])
def test_step_invalid_trim_select(tmp_path, forbid_transfer, start):
    path = _trimmed_box(tmp_path / "select.step", LINE3D)
    path.write_text(path.read_text().replace("PARAMETER_VALUE(0.)", start))
    with pytest.raises(CadReadError, match="coordinate"):
        read_cad(path)


def _spline_box(path, last):
    """Replace the first plane with a bilinear patch spanning the YZ face."""
    import re

    text = box(path).read_text()
    plane = re.search(r"PLANE\('',#\d+\);", text)[0]
    patch = f"""B_SPLINE_SURFACE_WITH_KNOTS('',1,1,((#901,#902),(#903,#904)),
.UNSPECIFIED.,.F.,.F.,.F.,(2,2),(2,2),(0.,2000.),(0.,3000.),.UNSPECIFIED.);
#901 = CARTESIAN_POINT('',(0.,0.,0.));
#902 = CARTESIAN_POINT('',(0.,0.,3000.));
#903 = CARTESIAN_POINT('',(0.,2000.,0.));
#904 = CARTESIAN_POINT('',({last}));"""
    path.write_text(text.replace(plane, patch, 1))
    return path


def test_step_xy_surface_control_point(tmp_path, forbid_transfer):
    path = _spline_box(tmp_path / "spline.step", "0.,2000.")
    with pytest.raises(CadReadError, match="coordinate"):
        read_cad(path)


def test_step_missing_surface_column(tmp_path, forbid_transfer):
    path = _spline_box(tmp_path / "column.step", "0.,2000.,3000.")
    path.write_text(path.read_text().replace(",#902)", ",$)").replace(",#904)", ",$)"))
    with pytest.raises(CadReadError, match="coordinate"):
        read_cad(path)


@pytest.mark.parametrize(
    "grid", ["((#901),(#903))", "((#901,#902))"], ids=["column", "row"]
)
def test_step_undersized_surface_grid(tmp_path, forbid_transfer, grid):
    path = _spline_box(tmp_path / "grid.step", "0.,2000.,3000.")
    path.write_text(path.read_text().replace("((#901,#902),(#903,#904))", grid))
    with pytest.raises(CadReadError, match="surface control point grid"):
        read_cad(path)


@pytest.mark.parametrize(
    "degrees,multiplicities",
    [("1,2", "(2,2),(3,3)"), ("2,1", "(3,3),(2,2)")],
    ids=["missing-column", "missing-row"],
)
def test_step_quadratic_surface_missing_poles(
    tmp_path, forbid_transfer, degrees, multiplicities
):
    # OCCT BSplCLib::NbPoles requires 3 + 3 - 2 - 1 = 3 quadratic poles.
    path = _spline_box(tmp_path / "quadratic.step", "0.,2000.,3000.")
    text = path.read_text().replace("KNOTS('',1,1,", f"KNOTS('',{degrees},")
    path.write_text(text.replace("(2,2),(2,2)", multiplicities))
    with pytest.raises(CadReadError, match="surface control point grid"):
        read_cad(path)


def _quadratic_box(path):
    """Add the middle V column at the midpoint of the 3000 mm span."""
    text = _spline_box(path, "0.,2000.,3000.").read_text()
    text = text.replace("KNOTS('',1,1,", "KNOTS('',1,2,")
    text = text.replace("(2,2),(2,2)", "(2,2),(3,3)")
    text = text.replace("#901,#902", "#901,#905,#902")
    text = text.replace("#903,#904", "#903,#906,#904")
    middle = """#905 = CARTESIAN_POINT('',(0.,0.,1500.));
#906 = CARTESIAN_POINT('',(0.,2000.,1500.));"""
    path.write_text(text.replace("#901 =", middle + "\n#901 ="))
    return path


def test_step_periodic_surface_pole_count(tmp_path):
    from OCP.IFSelect import IFSelect_RetDone
    from OCP.STEPControl import STEPControl_Reader

    from digitalmodel.cad.exchange import _check_step_points

    # Check the parsed grid only. A periodic V axis with four simple knots
    # needs 4 - 1 = 3 poles, whereas the open quadratic count is 4 - 2 - 1 = 1.
    path = _quadratic_box(tmp_path / "periodic.step")
    text = path.read_text().replace(
        "(3,3),(0.,2000.),(0.,3000.)", "(1,1,1,1),(0.,2000.),(0.,1.,2.,3.)"
    )
    assert "(1,1,1,1)" in text
    path.write_text(text)
    reader = STEPControl_Reader()
    assert reader.ReadFile(str(path)) == IFSelect_RetDone
    _check_step_points(reader.StepModel())


def test_step_surface_degree_domain(tmp_path, monkeypatch):
    import numpy as np
    from OCP.IFSelect import IFSelect_RetDone
    from OCP.StepGeom import StepGeom_BSplineSurfaceWithKnots
    from OCP.STEPControl import STEPControl_Reader

    from digitalmodel.cad.exchange import _check_step_points

    path = _quadratic_box(tmp_path / "degree.step")
    reader = STEPControl_Reader()
    assert reader.ReadFile(str(path)) == IFSelect_RetDone
    model = reader.StepModel()
    # Supply scalar types that the native integer getter cannot emit.
    degree = np.int32(2)
    monkeypatch.setattr(
        StepGeom_BSplineSurfaceWithKnots, "VDegree", lambda self: degree
    )
    _check_step_points(model)
    for degree in (
        True,
        np.bool_(True),
        np.ma.masked,
        np.nan,
        np.inf,
        None,
        np.timedelta64(2, "s"),
        np.datetime64("2027-01-01"),
        2 + 0j,
        "2",
        "bad",
        1.5,
        0,
    ):
        with pytest.raises(CadReadError, match="surface degree"):
            _check_step_points(model)


@pytest.mark.parametrize("case", ["edge", "pcurve", "parameters", "surface"])
def test_step_valid_trim_or_spline(tmp_path, case):
    path = tmp_path / "valid.step"
    if case == "surface":
        _spline_box(path, "0.,2000.,3000.")
    elif case == "parameters":
        _trimmed_box(path, LINE3D)
    elif case == "edge":
        _trimmed_box(path, LINE3D, "0.,0.,0.", "0.,0.,3000.")
    else:
        _trimmed_box(path, PCURVE, "0.,0.", "3000.,0.")
    shape = read_cad(path)
    assert len(shape.entities) == 12  # Two triangles per rectangular face.
    assert set(shape.points) == {
        (x, y, z) for x in (0, 1) for y in (0, 2) for z in (0, 3)
    }


@pytest.mark.parametrize(
    "profile",
    [
        "LINE('',#901,#902);\n#902 = VECTOR('',#903,1.);\n#903 = DIRECTION('',(0.,1.));",
        "B_SPLINE_CURVE_WITH_KNOTS('',1,(#904,#901),.UNSPECIFIED.,.F.,.F.,"
        "(2,2),(0.,2000.),.UNSPECIFIED.);",
        "POLYLINE('',(#901,#904));",
        "POLYLINE('',(#904,$));",
        "COMPOSITE_CURVE('',(#902),.F.);\n"
        "#902 = COMPOSITE_CURVE_SEGMENT(.CONTINUOUS.,.T.,#903);\n"
        "#903 = POLYLINE('',(#904,#901));",
        "TRIMMED_CURVE('',#902,(PARAMETER_VALUE(0.)),(PARAMETER_VALUE(2000.)),"
        ".T.,.PARAMETER.);\n#902 = POLYLINE('',(#904,#901));",
        "CIRCLE('',#902,1.);\n#902 = AXIS2_PLACEMENT_2D('',#901,$);",
    ],
    ids=["line", "spline", "polyline", "missing", "composite", "trimmed", "circle"],
)
@pytest.mark.parametrize("sweep", ["linear", "revolution"])
def test_step_swept_profile_requires_xyz(tmp_path, forbid_transfer, profile, sweep):
    import re

    path = box(tmp_path / "swept.step")
    text = path.read_text()
    plane = re.search(r"PLANE\('',#\d+\);", text)[0]
    if sweep == "linear":
        vector = re.search(r"LINE\('',#\d+,(#\d+)\);", text)[1]
        surface = f"SURFACE_OF_LINEAR_EXTRUSION('',#900,{vector});"
    else:
        surface = (
            "SURFACE_OF_REVOLUTION('',#900,#905);\n"
            "#905 = AXIS1_PLACEMENT('',#904,#906);\n"
            "#906 = DIRECTION('',(0.,0.,1.));"
        )
    path.write_text(
        text.replace(
            plane,
            f"""{surface}
#900 = {profile}
#901 = CARTESIAN_POINT('',(0.,0.));
#904 = CARTESIAN_POINT('',(0.,2000.,0.));""",
            1,
        )
    )
    with pytest.raises(CadReadError, match="coordinate"):
        read_cad(path)


def test_step_valid_swept_profile_and_named_pcurve(tmp_path):
    import re

    path = box(tmp_path / "extrusion.step")
    text = path.read_text()
    plane = re.search(r"PLANE\('',#\d+\);", text)[0]
    # Preserve the first plane's U (+Z) and V (-Y) axes.
    extrusion = """SURFACE_OF_LINEAR_EXTRUSION('',#900,#905);
#900 = LINE('',#901,#902);
#901 = CARTESIAN_POINT('',(0.,0.,0.));
#902 = VECTOR('',#903,1.);
#903 = DIRECTION('',(0.,0.,1.));
#905 = VECTOR('',#906,1.);
#906 = DIRECTION('',(0.,-1.,0.));"""
    text = text.replace(plane, extrusion, 1)
    point = re.search(PCURVE, text)[1]
    # Neither quoted labels nor comments define points or delimit coordinates.
    original = f"{point} = CARTESIAN_POINT('',(0.,0.));"
    assert original in text
    path.write_text(
        text.replace(
            original,
            f"""{point} = CARTESIAN_POINT(
'it''s CARTESIAN_POINT(x,(0.))', (0., /* CARTESIAN_POINT('',(0.)) */ 0.));""",
        )
    )
    shape = read_cad(path)
    assert len(shape.entities) == 12
    assert set(shape.points) == {
        (x, y, z) for x in (0, 1) for y in (0, 2) for z in (0, 3)
    }


def _polygon_box(path, polygon):
    """Use a polygon around the first YZ face, independent of its edge vertices."""
    import re

    text = box(path).read_text()
    loop = re.search(r"EDGE_LOOP\('',\([^)]+\)\);", text)[0]
    replacement = f"""POLY_LOOP('',{polygon});
#901 = CARTESIAN_POINT('',(0.,0.,0.));
#902 = CARTESIAN_POINT('',(0.,2000.,0.));
#903 = CARTESIAN_POINT('',(0.,2000.,3000.));
#904 = CARTESIAN_POINT('',(0.,0.,3000.));
#905 = CARTESIAN_POINT('',(0.,0.));"""
    path.write_text(text.replace(loop, replacement, 1))
    return path


@pytest.mark.parametrize(
    "polygon",
    [
        "(#905,#902,#903,#904)",
        "(#901,#905,#903,#904)",
        "(#901,#902,#905,#904)",
        "(#901,#902,#903,#905)",
        "(#901,$,#903,#904)",
        "()",
        "$",
    ],
)
def test_step_polygon_requires_xyz(tmp_path, forbid_transfer, polygon):
    path = _polygon_box(tmp_path / "polygon.step", polygon)
    with pytest.raises(CadReadError, match="coordinate"):
        read_cad(path)


def _replica_box(path, kind, origin):
    """Replace a plane or parameter-space line with an identity replica."""
    import re

    text = box(path).read_text()
    if kind == "pcurve":
        start = text.rindex("LINE(", 0, re.search(PCURVE, text).start(1))
        original = text[start : text.index(";", start) + 1]
        replica = f"CURVE_REPLICA('',#901,#902);\n#901 = {original}"
        operator = f"CARTESIAN_TRANSFORMATION_OPERATOR_2D('','','',$,$,{origin},1.);"
    else:
        original = re.search(r"PLANE\('',#\d+\);", text)[0]
        operator = f"CARTESIAN_TRANSFORMATION_OPERATOR_3D('','','',$,$,{origin},1.,$);"
        if kind == "surface":
            replica = f"SURFACE_REPLICA('',#901,#902);\n#901 = {original}"
        else:
            # The first edge runs along +Z. Extrude its replica along -Y.
            line = re.search(r"(#\d+) = LINE\(", text)[1]
            replica = f"""SURFACE_OF_LINEAR_EXTRUSION('',#901,#903);
#901 = CURVE_REPLICA('',{line},#902);
#903 = VECTOR('',#904,1.);
#904 = DIRECTION('',(0.,-1.,0.));"""
    replacement = f"""{replica}
#902 = {operator}
#905 = CARTESIAN_POINT('',(0.,0.));
#906 = CARTESIAN_POINT('',(0.,0.,0.));"""
    path.write_text(text.replace(original, replacement, 1))
    return path


@pytest.mark.parametrize("kind", ["surface", "extrusion", "pcurve"])
@pytest.mark.parametrize("missing", [False, True])
def test_step_replica_requires_matching_origin(
    tmp_path, forbid_transfer, kind, missing
):
    wrong = "#906" if kind == "pcurve" else "#905"
    path = _replica_box(tmp_path / "replica.step", kind, "$" if missing else wrong)
    with pytest.raises(CadReadError, match="coordinate"):
        read_cad(path)


@pytest.mark.parametrize("kind", ["extrusion", "pcurve", "surface"])
@pytest.mark.parametrize(
    "transformation", ["#907", "$"], ids=["wrong-dimension", "missing"]
)
def test_step_replica_requires_matching_transform(
    tmp_path, forbid_transfer, kind, transformation
):
    # Both operators have valid origins. Only the replica's use is invalid.
    if kind == "pcurve":
        other = "CARTESIAN_TRANSFORMATION_OPERATOR_3D('','','',$,$,#906,1.,$);"
    else:
        other = "CARTESIAN_TRANSFORMATION_OPERATOR_2D('','','',$,$,#905,1.);"
    origin = "#905" if kind == "pcurve" else "#906"
    path = _replica_box(tmp_path / "replica.step", kind, origin)
    text = path.read_text()
    assert text.count(",#902);") == 1
    path.write_text(text.replace(",#902);", f",{transformation});\n#907 = {other}"))
    replica = "surface" if kind == "surface" else "curve"
    with pytest.raises(CadReadError, match=f"{replica} replica transformation"):
        read_cad(path)


@pytest.mark.parametrize("case", ["missing", "self", "cycle"])
def test_step_surface_replica_parent(tmp_path, forbid_transfer, case):
    import re

    path = _replica_box(tmp_path / "parent.step", "surface", "#906")
    text = path.read_text()
    replica = re.search(r"(#\d+) = SURFACE_REPLICA\(", text)[1]
    parent = {"missing": "$", "self": replica, "cycle": "#907"}[case]
    replacement = f"SURFACE_REPLICA('',{parent},#902);"
    if case == "cycle":
        replacement += f"\n#907 = SURFACE_REPLICA('',{replica},#902);"
    path.write_text(text.replace("SURFACE_REPLICA('',#901,#902);", replacement))
    with pytest.raises(CadReadError, match="surface replica parent"):
        read_cad(path)


@pytest.mark.parametrize(
    "profile",
    [
        "POLYLINE('',(#23));",
        "B_SPLINE_CURVE_WITH_KNOTS('',1,(#23),.UNSPECIFIED.,.F.,.F.,"
        "(2,2),(0.,3000.),.UNSPECIFIED.);",
    ],
    ids=["polyline", "spline"],
)
def test_step_one_point_profile(tmp_path, forbid_transfer, profile):
    import re

    path = _replica_box(tmp_path / "profile.step", "extrusion", "#906")
    path.write_text(re.sub(r"CURVE_REPLICA\([^;]+;", profile, path.read_text()))
    with pytest.raises(CadReadError, match="curve point"):
        read_cad(path)


@pytest.mark.parametrize(
    "kind,wrapper",
    [
        ("extrusion", "CURVE_REPLICA('',{root},#902);"),
        (
            "extrusion",
            "CURVE_REPLICA('',#907,#902);\n#907 = CURVE_REPLICA('',{root},#902);",
        ),
        ("surface", "OFFSET_SURFACE('',{root},1.,.F.);"),
        ("surface", "RECTANGULAR_TRIMMED_SURFACE('',{root},0.,1.,0.,1.,.T.,.T.);"),
        (
            "pcurve",
            "TRIMMED_CURVE('',{root},(PARAMETER_VALUE(0.)),"
            "(PARAMETER_VALUE(1.)),.T.,.PARAMETER.);",
        ),
    ],
    ids=["self", "two-replicas", "offset", "rectangular-trim", "curve-trim"],
)
def test_step_replica_cycle_through_wrapper(tmp_path, forbid_transfer, kind, wrapper):
    import re

    origin = "#905" if kind == "pcurve" else "#906"
    path = _replica_box(tmp_path / "wrapper.step", kind, origin)
    text = path.read_text()
    root = re.search(r"(#\d+) = (?:SURFACE|CURVE)_REPLICA\(", text)[1]
    path.write_text(re.sub(r"(?<=#901 = )[^;]+;", wrapper.format(root=root), text))
    with pytest.raises(CadReadError, match="Cyclic STEP"):
        read_cad(path)


def _direct_pcurve_box(path):
    """Use the first associated pcurve directly as the first edge geometry."""
    import re

    text = box(path).read_text()
    edge = re.search(r"EDGE_CURVE\('',#\d+,#\d+,(#\d+),", text)
    pcurve = re.search(rf"{edge[1]} = SURFACE_CURVE\('',#\d+,\((#\d+),", text)[1]
    start, end = edge.span(1)
    path.write_text(text[:start] + pcurve + text[end:])
    return path


@pytest.mark.parametrize("items", ["$", "()", "(#23)"])
def test_step_direct_pcurve_needs_curve(tmp_path, forbid_transfer, items):
    import re

    path = _direct_pcurve_box(tmp_path / "empty-pcurve.step")
    text = path.read_text()
    path.write_text(
        re.sub(r"(?<=DEFINITIONAL_REPRESENTATION\('',)\(#\d+\)", items, text, count=1)
    )
    with pytest.raises(CadReadError, match="pcurve"):
        read_cad(path)


@pytest.mark.parametrize(
    "case",
    [
        "polygon",
        "surface",
        "extrusion",
        "pcurve",
        "pcurve-edge",
        "short",
        "quadratic",
        "polyline",
        "spline",
    ],
)
def test_step_valid_point_references(tmp_path, case):
    """Each supported reference must preserve the entire 1 × 2 × 3 m box."""
    import numpy as np

    from digitalmodel.common.validate import finite_values

    path = tmp_path / "valid.step"
    if case == "polygon":
        _polygon_box(path, "(#901,#902,#903,#904)")
    elif case == "short":
        text = box(path).read_text()
        path.write_text(text.replace("CARTESIAN_POINT(", "CRTPNT("))
    elif case == "pcurve-edge":
        _direct_pcurve_box(path)
    elif case == "quadratic":
        _quadratic_box(path)
    elif case in ("polyline", "spline"):
        import re

        text = _replica_box(path, "extrusion", "#906").read_text()
        profile = (
            "POLYLINE('',(#23,#25));"
            if case == "polyline"
            else "B_SPLINE_CURVE_WITH_KNOTS('',1,(#23,#25),.UNSPECIFIED.,.F.,.F.,"
            "(2,2),(0.,3000.),.UNSPECIFIED.);"
        )
        path.write_text(re.sub(r"CURVE_REPLICA\([^;]+;", profile, text))
    else:
        _replica_box(path, case, "#905" if case == "pcurve" else "#906")
    shape = read_cad(path)
    # Dropping the first YZ face still leaves all eight corners.
    points = finite_values("box coordinates", shape.points)
    area = 0.0
    for triangle in shape.entities:
        a, b, c = (points[i] for i in triangle.indices)
        area += np.linalg.norm(np.cross(b - a, c - a)) / 2
    assert area == pytest.approx(2 * (1 * 2 + 1 * 3 + 2 * 3))
    assert len(shape.entities) == 12
    assert set(shape.points) == {
        (x, y, z) for x in (0, 1) for y in (0, 2) for z in (0, 3)
    }


@pytest.mark.parametrize("name", ["CARTESIAN_POINT", "CRTPNT"])
@pytest.mark.parametrize(
    "coordinates", ["0.", "0. /* , -2.E+03 */", "0.,1.E+", "0.,NaN"]
)
def test_step_invalid_source_pcurve(tmp_path, forbid_transfer, coordinates, name):
    path = box(tmp_path / "short.step")
    text = path.read_text()
    original = "CARTESIAN_POINT('',(0.,-2.E+03));"
    assert original in text
    path.write_text(text.replace(original, f"{name}('',(\n{coordinates}));", 1))
    with pytest.raises(CadReadError, match="coordinate list"):
        read_cad(path)


def test_step_truncated_xyz_point(tmp_path, forbid_transfer):
    from OCP.STEPControl import STEPControl_Reader

    from digitalmodel.cad.exchange import _check_step_points

    path = box(tmp_path / "truncated.step")
    _replace_point(path, PLANE, "0.,0.,0.,1.")
    # Also check the native warning independently of source-list validation.
    reader = STEPControl_Reader()
    reader.ReadFile(str(path))
    with pytest.raises(CadReadError, match="coordinate"):
        _check_step_points(reader.StepModel())
    with pytest.raises(CadReadError, match="coordinate"):
        read_cad(path)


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
