"""Triangulate STEP and IGES faces through the existing optional OCCT binding."""

from io import BytesIO
from pathlib import Path
import re

from .models import (
    CadFormat,
    CadGeometry,
    CadReadError,
    GeometryEntity,
    LengthUnit,
    Point3D,
    UnitDecision,
    UnitsError,
    normalized_geometry,
)
from .units import METRES_PER_UNIT, resolve_units

_NAMES: dict[str, LengthUnit] = {
    "mm": "mm",
    "millimetre": "mm",
    "millimeter": "mm",
    "cm": "cm",
    "centimetre": "cm",
    "centimeter": "cm",
    "m": "m",
    "metre": "m",
    "meter": "m",
    "in": "in",
    "inch": "in",
    "inches": "in",
    "ft": "ft",
    "foot": "ft",
    "feet": "ft",
}


def _unit(name: str) -> LengthUnit | None:
    key = name.strip().casefold()
    if not key:
        return None
    if key not in _NAMES:
        raise UnitsError("Unsupported exchange length units")
    return _NAMES[key]


# OCCT pads a single ordinate with zero without recording a warning. Check
# the STEP list syntax on the same bytes passed to the kernel. A complex
# instance can supply the inherited point name in another component.
_STEP_NUMBER = rb"[+-]?(?:\d+(?:\.\d*)?|\.\d+)(?:[Ee][+-]?\d+)?"
_STEP_POINT_ARGS = re.compile(
    rb"\s*\(\s*(?:(?:''|\$|\*)\s*,\s*)?\(\s*"
    rb"%s(?:\s*,\s*%s){1,2}\s*\)\s*\)" % (_STEP_NUMBER, _STEP_NUMBER)
)


def _check_step_point_lists(data: bytes) -> None:
    """Require nonempty STEP bytes with two or three numeric fields per point."""
    if not isinstance(data, bytes) or not data:
        raise CadReadError("Expected nonempty STEP file bytes")
    # Mask strings and comments together so neither can start the other.
    # STEP escapes a quote within a string by doubling it.
    records = re.sub(
        rb"'[^']*(?:''[^']*)*'|/\*.*?\*/",
        lambda token: b"''" if token[0].startswith(b"'") else b" ",
        data,
        flags=re.S,
    )
    for point in re.finditer(rb"\b(?:CARTESIAN_POINT|CRTPNT)\b", records, re.I):
        if not _STEP_POINT_ARGS.match(records, point.end()):
            raise CadReadError("Invalid STEP Cartesian point coordinate list")


def _check_step_points(model) -> None:
    """Validate a parsed STEP model before transfer.

    Each Cartesian point must have two or three finite real coordinates.
    Required point references must resolve. Placement locations and transform
    origins must match their declared dimension. Vertices, polygon loops,
    B-spline surface poles and swept profiles require XYZ. An edge may use
    a 3D curve or a pcurve whose parameter-space geometry requires XY.
    Each B-spline grid axis needs at least two poles and an integer degree
    from one to OCCT's maximum. Finite knots need positive multiplicities giving
    the open or periodic pole count. Polylines and B-spline profiles need
    at least two points. Pcurve representations start with a curve.
    Wrapper references must be acyclic. Curve replica transforms must match
    their use and surface transforms must be 3D. Trim parameters are finite.
    """
    from graphlib import CycleError, TopologicalSorter

    from OCP.BSplCLib import BSplCLib
    from OCP.Geom import Geom_BSplineSurface
    from OCP.StepGeom import (
        StepGeom_Axis1Placement,
        StepGeom_Axis2Placement2d,
        StepGeom_Axis2Placement3d,
        StepGeom_BSplineCurve,
        StepGeom_BSplineSurface,
        StepGeom_CartesianPoint,
        StepGeom_CartesianTransformationOperator2d,
        StepGeom_CartesianTransformationOperator3d,
        StepGeom_CompositeCurve,
        StepGeom_Conic,
        StepGeom_Curve,
        StepGeom_CurveBoundedSurface,
        StepGeom_CurveReplica,
        StepGeom_Line,
        StepGeom_OffsetCurve3d,
        StepGeom_OffsetSurface,
        StepGeom_Pcurve,
        StepGeom_Polyline,
        StepGeom_RectangularTrimmedSurface,
        StepGeom_Surface,
        StepGeom_SurfaceCurve,
        StepGeom_SurfaceReplica,
        StepGeom_SweptSurface,
        StepGeom_TrimmedCurve,
    )
    from OCP.StepShape import (
        StepShape_EdgeCurve,
        StepShape_PolyLoop,
        StepShape_VertexPoint,
    )

    from digitalmodel.common.validate import (
        finite,
        finite_values,
        in_range,
        non_negative,
        positive,
    )

    def count(point, dimension: int) -> None:
        """Require a Cartesian point with the specified curve or surface dimension."""
        if not isinstance(point, StepGeom_CartesianPoint):
            raise ValueError("Missing required STEP Cartesian point")
        in_range(
            "STEP point coordinate count", point.NbCoordinates(), dimension, dimension
        )

    try:
        trims = []
        pending = []
        parents = {}
        total = model.NbEntities()
        non_negative("STEP entity count", total)
        for i in range(1, total + 1):
            entity = model.Value(i)
            if isinstance(entity, StepGeom_CartesianPoint):
                if model.IsErrorEntity(i):
                    raise ValueError("STEP point coordinates could not be read")
                check = model.Check(i, True)
                if any(
                    "More than 3 coordinates" in check.CWarning(j)
                    for j in range(1, check.NbWarnings() + 1)
                ):
                    raise ValueError("STEP point coordinates were truncated")
                size = entity.NbCoordinates()
                in_range("STEP point coordinate count", size, 2, 3)
                finite_values(
                    "STEP point coordinates",
                    [entity.CoordinatesValue(j) for j in range(1, size + 1)],
                )
            elif isinstance(
                entity, (StepGeom_Axis2Placement3d, StepGeom_Axis1Placement)
            ):
                count(entity.Location(), 3)
            elif isinstance(entity, StepGeom_Axis2Placement2d):
                count(entity.Location(), 2)
            elif isinstance(entity, StepGeom_CartesianTransformationOperator3d):
                count(entity.LocalOrigin(), 3)
            elif isinstance(entity, StepGeom_CartesianTransformationOperator2d):
                count(entity.LocalOrigin(), 2)
            elif isinstance(entity, StepGeom_SurfaceReplica):
                if not isinstance(
                    entity.Transformation(), StepGeom_CartesianTransformationOperator3d
                ):
                    raise ValueError(
                        "Expected a 3D STEP surface replica transformation"
                    )
                parent = entity.ParentSurface()
                if not isinstance(parent, StepGeom_Surface):
                    raise ValueError("Missing STEP surface replica parent")
                parents[entity] = (parent,)
            elif isinstance(
                entity,
                (
                    StepGeom_OffsetSurface,
                    StepGeom_RectangularTrimmedSurface,
                    StepGeom_CurveBoundedSurface,
                ),
            ):
                basis = entity.BasisSurface()
                if not isinstance(basis, StepGeom_Surface):
                    raise ValueError("Missing STEP basis surface")
                parents[entity] = (basis,)
            elif isinstance(entity, StepShape_VertexPoint):
                count(entity.VertexGeometry(), 3)
            elif isinstance(entity, StepShape_PolyLoop):
                polygon = entity.Polygon()
                if polygon is None or model.IsErrorEntity(i):
                    raise ValueError("Unreadable STEP polygon points")
                positive("STEP polygon point count", polygon.Length())
                for point in polygon:
                    count(point, 3)
            elif isinstance(entity, StepGeom_Line):
                vector = entity.Dir()
                direction = vector.Orientation() if vector else None
                if direction is None:
                    raise ValueError("STEP line has no direction")
                size = direction.NbDirectionRatios()
                in_range("STEP line dimension", size, 2, 3)
                count(entity.Pnt(), size)
            elif isinstance(entity, StepGeom_BSplineSurface):
                poles = entity.ControlPointsList()
                if poles is None or model.IsErrorEntity(i):
                    raise ValueError("Unreadable STEP surface control points")
                rows = positive("STEP surface pole rows", poles.NbRows())
                cols = positive("STEP surface pole columns", poles.NbColumns())
                if min(rows, cols) < 2:
                    raise ValueError(
                        "STEP surface control point grid must be at least 2x2"
                    )
                for axis, size in (("U", rows), ("V", cols)):
                    degree = in_range(
                        "STEP surface degree",
                        getattr(entity, axis + "Degree")(),
                        1,
                        Geom_BSplineSurface.MaxDegree_s(),
                    )
                    if not degree.is_integer():
                        raise ValueError("Expected an integer STEP surface degree")
                    # Simple and rational knotted surfaces expose the same
                    # arrays. Other surfaces derive knots from their poles.
                    if not hasattr(entity, axis + "Multiplicities"):
                        if size <= degree:
                            raise ValueError(
                                "Undersized STEP surface control point grid"
                            )
                        continue
                    mults = getattr(entity, axis + "Multiplicities")()
                    knots = getattr(entity, axis + "Knots")()
                    values = finite_values("STEP surface knots", list(knots))
                    counts = finite_values("STEP surface multiplicities", list(mults))
                    if len(values) < 2 or len(counts) != len(values):
                        raise ValueError("Invalid STEP surface knot list")
                    # StepToGeom::MakeBSplineSurface infers periodicity on
                    # each axis. NbPoles returns zero for invalid multiplicities.
                    if size not in (
                        BSplCLib.NbPoles_s(int(degree), False, mults),
                        BSplCLib.NbPoles_s(int(degree), True, mults),
                    ):
                        raise ValueError(
                            f"Wrong STEP surface control point grid along {axis}"
                        )
                for row in range(poles.LowerRow(), poles.UpperRow() + 1):
                    for col in range(poles.LowerCol(), poles.UpperCol() + 1):
                        count(poles.Value(row, col), 3)
            elif isinstance(entity, StepGeom_Pcurve):
                representation = entity.ReferenceToCurve()
                items = representation.Items() if representation is not None else None
                items = tuple(items) if items is not None else ()
                if not items or not isinstance(items[0], StepGeom_Curve):
                    raise ValueError("Missing STEP pcurve representation curve")
                parents[entity] = tuple(
                    item for item in items if isinstance(item, StepGeom_Curve)
                )
                pending.append((entity, 2))
            elif isinstance(entity, StepGeom_SweptSurface):
                pending.append((entity.SweptCurve(), 3))
            elif isinstance(entity, StepGeom_SurfaceCurve):
                parents[entity] = (entity.Curve3d(),)
                pending.append((entity, 3))
            elif isinstance(entity, StepShape_EdgeCurve):
                geometry = entity.EdgeGeometry()
                # A direct pcurve supplies the edge on its surface. Its
                # parameter-space representation is checked above.
                if not isinstance(geometry, StepGeom_Pcurve):
                    pending.append((geometry, 3))
            elif isinstance(entity, (StepGeom_TrimmedCurve, StepGeom_OffsetCurve3d)):
                if isinstance(entity, StepGeom_TrimmedCurve):
                    if model.IsErrorEntity(i) or entity.BasisCurve() is None:
                        raise ValueError("Unreadable STEP trimmed curve")
                    trims.append(entity)
                parents[entity] = (entity.BasisCurve(),)
            elif isinstance(entity, StepGeom_CurveReplica):
                parents[entity] = (entity.ParentCurve(),)
            elif isinstance(entity, StepGeom_CompositeCurve):
                parents[entity] = tuple(s.ParentCurve() for s in entity.Segments())

        # Check ancestry independently of dimension. A shared parent can
        # have several users, but it cannot lead back to an active wrapper.
        try:
            TopologicalSorter(parents).prepare()
        except CycleError as exc:
            kind = (
                "surface" if isinstance(exc.args[1][0], StepGeom_Surface) else "curve"
            )
            raise ValueError(f"Cyclic STEP {kind} replica parent") from exc

        # Propagate the dimension from each use through curve wrappers. A
        # consistent XY line is still invalid as the profile of a 3D sweep.
        dimensions = {}
        while pending:
            curve, dimension = pending.pop()
            if not isinstance(curve, StepGeom_Curve):
                raise ValueError("Missing required STEP curve")
            if isinstance(curve, StepGeom_Pcurve) and dimension == 3:
                raise ValueError("STEP 3D curve cannot be a pcurve")
            if curve in dimensions:
                if dimensions[curve] != dimension:
                    raise ValueError("STEP curve shared between 2D and 3D")
                continue
            dimensions[curve] = dimension
            pending.extend((parent, dimension) for parent in parents.get(curve, ()))
            if isinstance(curve, StepGeom_Line):
                count(curve.Pnt(), dimension)
            elif isinstance(curve, StepGeom_Conic):
                position = curve.Position()
                placement = (
                    position.Axis2Placement2d()
                    if dimension == 2
                    else position.Axis2Placement3d()
                )
                if placement is None:
                    raise ValueError("Wrong STEP conic dimension")
            elif isinstance(curve, (StepGeom_BSplineCurve, StepGeom_Polyline)):
                points = (
                    curve.Points()
                    if isinstance(curve, StepGeom_Polyline)
                    else curve.ControlPointsList()
                )
                if (
                    points is None
                    or positive("STEP curve point count", points.Length()) < 2
                ):
                    raise ValueError("Expected at least two STEP curve points")
                for point in points:
                    count(point, dimension)
            elif isinstance(curve, StepGeom_CurveReplica):
                expected_operator = (
                    StepGeom_CartesianTransformationOperator2d
                    if dimension == 2
                    else StepGeom_CartesianTransformationOperator3d
                )
                if not isinstance(curve.Transformation(), expected_operator):
                    raise ValueError(
                        f"Expected a {dimension}D STEP curve replica transformation"
                    )

        for curve in trims:
            basis = curve.BasisCurve()
            dimension = dimensions.get(curve)
            if dimension is None:
                # A trim may be unreferenced. Retain its basis dimension.
                dimension = 3
                if isinstance(basis, StepGeom_Line):
                    dimension = basis.Pnt().NbCoordinates()
                elif (
                    isinstance(basis, StepGeom_Conic)
                    and basis.Position().Axis2Placement2d()
                ):
                    dimension = 2
            for endpoint in (curve.Trim1(), curve.Trim2()):
                if endpoint is None or not endpoint.Length():
                    raise ValueError("Missing STEP trim endpoint")
                for selection in endpoint:
                    if selection.CaseMember():
                        finite("STEP trim parameter", selection.ParameterValue())
                    else:
                        count(selection.CartesianPoint(), dimension)
    except (AttributeError, TypeError, ValueError) as exc:
        raise CadReadError(f"Invalid STEP point coordinate: {exc}") from exc


def _step_units(reader, supplied: LengthUnit | None) -> tuple[UnitDecision, float]:
    from OCP.TColStd import TColStd_SequenceOfAsciiString as Strings

    lengths = Strings()
    reader.FileUnits(lengths, Strings(), Strings())
    declarations = {
        _unit(lengths.Value(i).ToCString()) for i in range(1, lengths.Length() + 1)
    }
    if len(declarations) > 1:
        raise UnitsError("Mixed STEP length units")
    declared = next(iter(declarations), None)
    decision = resolve_units(declared, supplied)
    # OCCT STEPControl_Reader translates to the requested system unit (mm).
    # With no length context, coordinates pass through as raw numbers.
    reader.SetSystemLengthUnit(1.0)
    scale = METRES_PER_UNIT["mm"] / decision.metres_per_unit if declared else 1.0
    return decision, scale


def _iges_flag(path: Path) -> str:
    """Read Global parameter 14 before OCCT can default a missing flag to inch."""
    with path.open("rb") as stream:
        records = []
        for line in stream:
            if line[72:73] == b"G":
                records.append(line[:72])
            elif records:
                break
    data = b"".join(records)
    # IGES Global parameters are separated by commas unless parameter 1
    # supplies another delimiter. Hollerith strings can contain delimiters.
    delimiter = data[2:3] if data.startswith(b"1H") else b","
    start = 0
    for _ in range(13):
        literal = re.match(rb" *(\d+)H", data[start:])
        if literal:
            start += literal.end() + int(literal[1])
        start = data.index(delimiter, start) + 1
    return data[start : data.index(delimiter, start)].strip().decode("ascii")


def _iges_units(
    reader, path: Path, supplied: LengthUnit | None
) -> tuple[UnitDecision, float]:
    section = reader.IGESModel().GlobalSection()
    # Transfer does not apply the IGES model-space scale (Global 13).
    if section.Scale() != 1.0:
        raise UnitsError("Only an IGES model scale of 1 is supported")
    name = section.UnitName()
    declared = _unit(name.ToCString()) if name else None
    flag = _iges_flag(path)
    # IGES 5.3, Global Section, parameters 14 and 15 (unit flag and name).
    flags: dict[str, LengthUnit] = {
        "1": "in",
        "2": "mm",
        "4": "ft",
        "6": "m",
        "10": "cm",
    }
    if flag:
        if flag not in flags:
            raise UnitsError("Unsupported IGES length flag")
        if declared and declared != flags[flag]:
            raise UnitsError("IGES length unit name and flag conflict")
        declared = flags[flag]
    # Undo OCCT's file-to-system conversion, including its implicit inch
    # default, before applying the verified declaration or caller unit once.
    # OCCT IGESData_GlobalSection::UnitValue already divides the file
    # unit by CascadeUnit, including when the transfer unit is metres.
    return resolve_units(declared, supplied), 1.0 / section.UnitValue()


def _triangulate(
    shape, scale: float, decision: UnitDecision, fmt: CadFormat
) -> CadGeometry:
    from OCP.BRep import BRep_Tool
    from OCP.BRepMesh import BRepMesh_IncrementalMesh
    from OCP.IMeshTools import IMeshTools_Parameters
    from OCP.TopAbs import TopAbs_FACE, TopAbs_REVERSED
    from OCP.TopExp import TopExp_Explorer
    from OCP.TopLoc import TopLoc_Location
    from OCP.TopoDS import TopoDS

    from digitalmodel.common.validate import positive

    try:
        scale = positive("exchange scale", scale)
    except (ValueError, TypeError) as exc:
        raise UnitsError(str(exc)) from exc
    if (
        shape.IsNull()
        or not BRepMesh_IncrementalMesh(shape, IMeshTools_Parameters()).IsDone()
    ):
        raise CadReadError("Exchange surface meshing failed")
    points: list[Point3D] = []
    entities: list[GeometryEntity] = []
    faces = TopExp_Explorer(shape, TopAbs_FACE)
    while faces.More():
        face = TopoDS.Face_s(faces.Current())
        location = TopLoc_Location()
        mesh = BRep_Tool.Triangulation_s(face, location)
        if mesh is None or not mesh.NbTriangles():
            raise CadReadError("Exchange face has no triangulation")
        transform = location.Transformation()
        offset = len(points) - 1  # OCCT node indices start at one.
        for i in range(1, mesh.NbNodes() + 1):
            p = mesh.Node(i).Transformed(transform)
            points.append((p.X() * scale, p.Y() * scale, p.Z() * scale))
        for i in range(1, mesh.NbTriangles() + 1):
            a, b, c = mesh.Triangle(i).Get()
            if face.Orientation() == TopAbs_REVERSED:
                a, c = c, a
            entities.append(
                GeometryEntity("triangle", (offset + a, offset + b, offset + c))
            )
        faces.Next()
    return normalized_geometry(points, entities, decision, fmt)


def read_exchange(path: Path, units: LengthUnit | None) -> CadGeometry:
    """Read a nonempty STEP or IGES path with optional m, mm, cm, in or ft units.

    Transfer every root and preserve world placement and face orientation.
    """
    if not isinstance(path, Path):
        raise TypeError("Exchange path must be a Path")
    if not path.stat().st_size:
        raise CadReadError("Exchange input is empty")
    try:
        from OCP.IFSelect import IFSelect_RetDone
        from OCP.IGESControl import IGESControl_Reader
        from OCP.STEPControl import STEPControl_Reader
    except ImportError as exc:
        raise ImportError("STEP and IGES require digitalmodel[cad]") from exc

    fmt: CadFormat = "step" if path.suffix.lower() in {".step", ".stp"} else "iges"
    try:
        reader = STEPControl_Reader() if fmt == "step" else IGESControl_Reader()
        if fmt == "step":
            data = path.read_bytes()
            _check_step_point_lists(data)
            status = reader.ReadStream(str(path), BytesIO(data))
        else:
            status = reader.ReadFile(str(path))
        if status != IFSelect_RetDone:
            raise CadReadError("Invalid exchange file")
        if fmt == "step":
            _check_step_points(reader.StepModel())
        decision, scale = (
            _step_units(reader, units)
            if fmt == "step"
            else _iges_units(reader, path, units)
        )
        count = reader.NbRootsForTransfer()
        if count == 0 or reader.TransferRoots() != count:
            raise CadReadError("Incomplete exchange root transfer")
        return _triangulate(reader.OneShape(), scale, decision, fmt)
    except CadReadError:
        raise
    except Exception as exc:
        raise CadReadError("Could not read exchange geometry") from exc
