"""Triangulate STEP and IGES faces through the existing optional OCCT binding."""

from math import isclose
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


def _check_step_model(model) -> None:
    """Check a loaded OCCT STEP model before transfer.

    Cartesian points and dimensional exponents must load without errors.
    A Cartesian vertex requires three finite real coordinates. Parameter
    space points may be two-dimensional. Truncated coordinates are invalid.
    Each context permits at most one length unit. SI lengths must name
    the metre and derive their dimensions, including conversion targets.
    Only length conversions may use a length measure.
    They require a metre reference (prefixes allowed), finite length
    dimensions and a positive finite scale matching the named unit.
    """
    from OCP import StepData
    from OCP.StepBasic import (
        StepBasic_ConversionBasedUnit,
        StepBasic_ConversionBasedUnitAndLengthUnit,
        StepBasic_DimensionalExponents,
        StepBasic_LengthMeasureWithUnit,
        StepBasic_SiUnitAndLengthUnit,
        StepBasic_SiUnitName,
    )
    from OCP.STEPConstruct import STEPConstruct_UnitContext
    from OCP.StepGeom import StepGeom_CartesianPoint
    from OCP.StepRepr import StepRepr_RepresentationContext
    from OCP.StepShape import StepShape_VertexPoint

    from digitalmodel.common.validate import finite_values, in_range, positive

    length_types = (
        StepBasic_SiUnitAndLengthUnit,
        StepBasic_ConversionBasedUnitAndLengthUnit,
    )
    for i in range(1, model.NbEntities() + 1):
        entity = model.Value(i)
        if isinstance(entity, StepShape_VertexPoint):
            point = entity.VertexGeometry()
            if not isinstance(point, StepGeom_CartesianPoint):
                continue
            # Transfer requires XYZ even when OCCT loaded XY without a report.
            try:
                in_range("STEP vertex coordinate count", point.NbCoordinates(), 3, 3)
                finite_values(
                    "STEP vertex coordinates",
                    tuple(point.CoordinatesValue(j) for j in (1, 2, 3)),
                )
            except (TypeError, ValueError) as exc:
                raise CadReadError(str(exc)) from exc
            continue
        if model.IsErrorEntity(i):
            if isinstance(entity, StepBasic_DimensionalExponents):
                raise UnitsError("Invalid STEP dimensions")
            if isinstance(entity, length_types):
                raise UnitsError("Invalid STEP unit declaration")
        # OCCT only warns when it drops extra coordinates or ignores explicit
        # SI dimensions. Inspect the SI entity once, however it is referenced.
        if isinstance(entity, (StepGeom_CartesianPoint, StepBasic_SiUnitAndLengthUnit)):
            report = model.ReportEntity(i)
            if report is None:
                continue
            check = report.Check()
            warnings = (check.CWarning(j) for j in range(1, check.NbWarnings() + 1))
            if isinstance(entity, StepGeom_CartesianPoint):
                if check.NbFails() or any(
                    "More than 3 coordinates" in w for w in warnings
                ):
                    raise CadReadError("Invalid STEP point coordinate")
            elif any("(dimensions) not Derived" in w for w in warnings):
                raise UnitsError("STEP SI length dimensions must be derived")
            continue
        if not isinstance(entity, StepRepr_RepresentationContext) or not hasattr(
            entity, "NbUnits"
        ):
            continue
        unit = None
        for j in range(1, entity.NbUnits() + 1):
            candidate = entity.UnitsValue(j)
            if candidate is None:
                raise UnitsError("Unresolved STEP unit reference")
            # FileUnits uses the measure, but ComputeFactors uses the outer type.
            is_length = isinstance(candidate, length_types)
            if isinstance(candidate, StepBasic_ConversionBasedUnit):
                length_measure = isinstance(
                    candidate.ConversionFactor(), StepBasic_LengthMeasureWithUnit
                )
                if is_length != length_measure:
                    raise UnitsError("STEP conversion type and length measure disagree")
            if not is_length:
                continue
            if unit is not None:
                raise UnitsError("Mixed STEP length units")
            unit = candidate
        if unit is None:
            continue
        metre = StepBasic_SiUnitName.StepBasic_sunMetre
        if isinstance(unit, StepBasic_SiUnitAndLengthUnit):
            # FileUnits can report an empty name for an invalid SI length.
            if unit.Name() != metre:
                raise UnitsError("STEP SI length unit must name the metre")
            continue

        name = _unit(unit.Name().ToCString())
        factor = unit.ConversionFactor()
        member = factor.ValueComponentMember()
        if not member or member.Name() not in (
            "LENGTH_MEASURE",
            "POSITIVE_LENGTH_MEASURE",
        ):
            raise UnitsError("STEP conversion requires a length measure value")
        target = factor.UnitComponent().NamedUnit()
        if (
            not isinstance(target, StepBasic_SiUnitAndLengthUnit)
            or target.Name() != metre
        ):
            raise UnitsError("STEP conversion unit is not based on the metre")

        dims = unit.Dimensions()
        if not dims:
            raise UnitsError("Missing STEP length dimensions")
        try:
            exponents = finite_values(
                "STEP dimensional exponents",
                (
                    dims.LengthExponent(),
                    dims.MassExponent(),
                    dims.TimeExponent(),
                    dims.ElectricCurrentExponent(),
                    dims.ThermodynamicTemperatureExponent(),
                    dims.AmountOfSubstanceExponent(),
                    dims.LuminousIntensityExponent(),
                ),
            )
        except (TypeError, ValueError) as exc:
            raise UnitsError(str(exc)) from exc
        if tuple(exponents) != (1, 0, 0, 0, 0, 0, 0):
            raise UnitsError("Invalid STEP length dimensions")

        context = STEPConstruct_UnitContext()
        # OCCT 7.8 added explicit local factors. LengthFactor is in mm.
        if hasattr(StepData, "StepData_Factors"):
            context.ComputeFactors(unit, StepData.StepData_Factors())
        else:
            context.ComputeFactors(unit)
        try:
            factor_mm = positive("STEP length factor", context.LengthFactor())
        except (TypeError, ValueError) as exc:
            raise UnitsError(str(exc)) from exc
        metres = factor_mm * METRES_PER_UNIT["mm"]
        if not (
            name and context.LengthDone() and isclose(metres, METRES_PER_UNIT[name])
        ):
            raise UnitsError("STEP length unit name and conversion factor conflict")


def _step_units(reader, supplied: LengthUnit | None) -> tuple[UnitDecision, float]:
    from OCP.TColStd import TColStd_SequenceOfAsciiString as Strings

    _check_step_model(reader.StepModel())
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
    from OCP.TopAbs import TopAbs_FACE, TopAbs_REVERSED
    from OCP.TopExp import TopExp_Explorer
    from OCP.TopLoc import TopLoc_Location
    from OCP.TopoDS import TopoDS

    from digitalmodel.common.validate import positive

    try:
        scale = positive("exchange scale", scale)
    except (ValueError, TypeError) as exc:
        raise UnitsError(str(exc)) from exc
    if shape.IsNull():
        raise CadReadError("Exchange surface meshing failed")
    # Keep OCCT's default parameters even on OCP 7.7, which omits IMeshTools.
    mesher = BRepMesh_IncrementalMesh()
    mesher.SetShape(shape)
    mesher.Perform()
    if not mesher.IsDone():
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
