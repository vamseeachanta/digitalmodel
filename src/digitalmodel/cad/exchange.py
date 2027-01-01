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
    """Refuse STEP Cartesian points that OCCT would transfer wrongly or crash on.

    Every CARTESIAN_POINT shall load without error and have finite
    coordinates (an infinite line point crashes the native transfer).
    AXIS2_PLACEMENT_3D and AXIS1_PLACEMENT locations and VERTEX_POINT
    geometry shall have three coordinates (a two-coordinate plane location
    silently drops the face). A LINE point shall have as many coordinates as
    its direction, so parameter-space pcurve lines keep two.
    """
    from OCP.StepGeom import (
        StepGeom_Axis1Placement,
        StepGeom_Axis2Placement3d,
        StepGeom_CartesianPoint,
        StepGeom_Line,
    )
    from OCP.StepShape import StepShape_VertexPoint

    from digitalmodel.common.validate import finite_values, in_range

    def count(point, low: int, high: int) -> None:
        if isinstance(point, StepGeom_CartesianPoint):
            in_range("STEP point coordinate count", point.NbCoordinates(), low, high)

    try:
        for i in range(1, model.NbEntities() + 1):
            entity = model.Value(i)
            if isinstance(entity, StepGeom_CartesianPoint):
                if model.IsErrorEntity(i):
                    raise ValueError("STEP point coordinates could not be read")
                finite_values(
                    "STEP point coordinates",
                    [
                        entity.CoordinatesValue(j)
                        for j in range(1, entity.NbCoordinates() + 1)
                    ],
                )
            elif isinstance(
                entity, (StepGeom_Axis2Placement3d, StepGeom_Axis1Placement)
            ):
                count(entity.Location(), 3, 3)
            elif isinstance(entity, StepShape_VertexPoint):
                count(entity.VertexGeometry(), 3, 3)
            elif isinstance(entity, StepGeom_Line):
                vector = entity.Dir()
                direction = vector.Orientation() if vector else None
                if direction is None:
                    raise ValueError("STEP line has no direction")
                size = direction.NbDirectionRatios()
                count(entity.Pnt(), size, size)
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
