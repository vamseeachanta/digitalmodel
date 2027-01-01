"""Triangulate STEP and IGES faces through the existing optional OCCT binding."""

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


def _check_step_points(model) -> None:
    """Validate a parsed STEP model before transfer.

    Cartesian coordinates must be finite reals. Required point references
    must resolve. Placements and vertices in 3D and all B-spline surface
    poles require XYZ. Lines and Cartesian trims follow their curve dimension
    (XY in parameter space). Numeric trim parameters must be finite.
    """
    from OCP.StepGeom import (
        StepGeom_Axis1Placement,
        StepGeom_Axis2Placement2d,
        StepGeom_Axis2Placement3d,
        StepGeom_BSplineSurface,
        StepGeom_CartesianPoint,
        StepGeom_Conic,
        StepGeom_Line,
        StepGeom_Pcurve,
        StepGeom_SurfaceCurve,
        StepGeom_TrimmedCurve,
    )
    from OCP.StepShape import StepShape_EdgeCurve, StepShape_VertexPoint

    from digitalmodel.common.validate import (
        finite,
        finite_values,
        in_range,
        non_negative,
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
        pcurves = set()
        trims_3d = set()
        total = model.NbEntities()
        non_negative("STEP entity count", total)
        for i in range(1, total + 1):
            entity = model.Value(i)
            if isinstance(entity, StepGeom_CartesianPoint):
                if model.IsErrorEntity(i):
                    raise ValueError("STEP point coordinates could not be read")
                size = entity.NbCoordinates()
                in_range("STEP point coordinate count", size, 1, 3)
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
            elif isinstance(entity, StepShape_VertexPoint):
                count(entity.VertexGeometry(), 3)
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
                for row in range(poles.LowerRow(), poles.UpperRow() + 1):
                    for col in range(poles.LowerCol(), poles.UpperCol() + 1):
                        count(poles.Value(row, col), 3)
            elif isinstance(entity, StepGeom_Pcurve):
                representation = entity.ReferenceToCurve()
                if representation is not None and representation.Items() is not None:
                    pcurves.update(
                        item
                        for item in representation.Items()
                        if isinstance(item, StepGeom_TrimmedCurve)
                    )
            elif isinstance(entity, (StepGeom_SurfaceCurve, StepShape_EdgeCurve)):
                curve = (
                    entity.Curve3d()
                    if isinstance(entity, StepGeom_SurfaceCurve)
                    else entity.EdgeGeometry()
                )
                if isinstance(curve, StepGeom_TrimmedCurve):
                    trims_3d.add(curve)
            elif isinstance(entity, StepGeom_TrimmedCurve):
                if model.IsErrorEntity(i) or entity.BasisCurve() is None:
                    raise ValueError("Unreadable STEP trimmed curve")
                trims.append(entity)

        # A PCURVE may follow its trimmed curve in the file. Resolve the
        # dimension only after checking every line and collecting pcurves.
        for curve in trims:
            basis = curve.BasisCurve()
            dimension = 2 if curve in pcurves else 3
            if isinstance(basis, StepGeom_Line):
                dimension = basis.Pnt().NbCoordinates()
            elif isinstance(basis, StepGeom_Conic):
                dimension = 2 if basis.Position().Axis2Placement2d() else 3
            if curve in pcurves and dimension != 2:
                raise ValueError("STEP pcurve has a 3D basis")
            if curve in trims_3d and dimension != 3:
                raise ValueError("STEP 3D edge has a 2D trim")
            for endpoint in (curve.Trim1(), curve.Trim2()):
                if endpoint is None or not endpoint.Length():
                    raise ValueError("Missing STEP trim endpoint")
                for selection in endpoint:
                    if selection.CaseMember():
                        finite("STEP trim parameter", selection.ParameterValue())
                    else:
                        count(selection.CartesianPoint(), dimension)
    except (TypeError, ValueError) as exc:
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
    """Transfer every root and preserve world placement and face orientation."""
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
        if reader.ReadFile(str(path)) != IFSelect_RetDone:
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
