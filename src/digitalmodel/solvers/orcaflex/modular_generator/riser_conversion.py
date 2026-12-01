# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Lossless bridge between single-line generic input and the riser schema.

Scalar LineType and vessel fields move to typed fields. Compound connection
and section tables remain in generic fallback as layout templates: their
unmapped columns, row widths and native key spelling are retained. Rendering
replaces mapped cells from the typed riser, without adding typed defaults to
the original native mapping. No solver interface is used.
"""

from __future__ import annotations

from copy import deepcopy
from typing import Any

from .builders.riser_lines_builder import RiserLinesBuilder
from .schema.generic import GenericModel, TYPED_FIELD_MAP
from .schema.riser import EndConnection, Riser

# Native property names from the existing riser and generic schema/builders.
_LINE_TYPE_FIELDS = {
    "outer_diameter": "OD",
    "inner_diameter": "ID",
    "mass_per_length": "MassPerUnitLength",
    "bending_stiffness": "EI",
    "axial_stiffness": "EA",
    "torsional_stiffness": "GJ",
    "poisson_ratio": "PoissonRatio",
    "drag_coefficient": "Cd",
    "added_mass_coefficient": "Ca",
    "axial_drag_coefficient": "Cd",
    "contact_diameter": "OuterContactDiameter",
    "allowable_tension": "AllowableTension",
    "stress_od": "StressOD",
    "stress_id": "StressID",
    "seabed_lateral_friction": "SeabedLateralFrictionCoefficient",
    "seabed_axial_friction": "SeabedAxialFrictionCoefficient",
}
# Native list-valued line-type data: field -> (data name, cell index, width).
# Native saves carry EI as [x, y] and Cd/Ca as [normal x, normal y, axial]; ~ in
# the y cell means "same as x". The list is kept as a layout template. The
# typed riser carries one isotropic value per data name, so an explicit y cell
# must equal x and is edited together with it.
_CELL_FIELDS = {
    "bending_stiffness": ("EI", 0, 2),
    "drag_coefficient": ("Cd", 0, 3),
    "axial_drag_coefficient": ("Cd", 2, 3),
    "added_mass_coefficient": ("Ca", 0, 3),
}


def _check_isotropic(native: str, cells: list) -> None:
    """Reject an explicit y cell (cell 1) that differs from the x cell."""
    if len(cells) > 1 and cells[1] is not None and cells[1] != cells[0]:
        raise ValueError(
            f"Anisotropic {native} {cells} (y cell differs from x) "
            f"is not supported by the riser schema"
        )
_VESSEL_FIELDS = {
    "type_name": "VesselType",
    "position": "InitialPosition",
    "length": "Length",
    "primary_motion": "PrimaryMotion",
    "superimposed_motion": "SuperimposedMotion",
    "included_in_statics": "IncludedInStatics",
}
_SECTION_FIELDS = {
    "line_type": "LineType",
    "length": "Length",
    "segment_length": "TargetSegmentLength",
}
_END_FIELDS = {
    "azimuth": "ConnectionAzimuth",
    "declination": "ConnectionDeclination",
    "gamma": "ConnectionGamma",
}
_POSITION_COLUMNS = ("ConnectionX", "ConnectionY", "ConnectionZ")
_END_COLUMNS = {
    "Connection", *_POSITION_COLUMNS, *_END_FIELDS.values(), "ConnectionReleaseStage",
    "ConnectionzRelativeTo", "ConnectionEndOffset", "ConnectionxBendingStiffness",
    "ConnectionyBendingStiffness", "ConnectionTwistingStiffness", "ConnectionDamping",
}
_EXTRA_SECTION_COLUMNS = {
    "ExpansionFactor", "ClashCheck", "NumberOfSegments", "Weighting", "DisturbanceVessel",
    "PreBendBendAngle", "PreBendBendAxisDirection", "PreBendCurvaturex", "PreBendCurvaturey",
}


def _table(properties: dict, required: set[str]) -> tuple[str, list[str], list]:
    """Find one unambiguous compound table, accepting reordered columns."""
    matches = []
    for key, rows in properties.items():
        if not isinstance(key, str):
            continue
        columns = [column.strip() for column in key.split(",")]
        if required.issubset(columns):
            matches.append((key, columns, rows))
    if len(matches) != 1:
        raise ValueError(f"Expected one table containing {sorted(required)}")
    key, columns, rows = matches[0]
    if len(set(columns)) != len(columns) or not isinstance(rows, list) or not rows:
        raise ValueError(f"Invalid table: {key}")
    for row in rows:
        if not isinstance(row, list) or len(row) > len(columns):
            raise ValueError(f"Invalid row in table: {key}")
        if not required.issubset(columns[:len(row)]):
            raise ValueError(f"Missing required cell in table: {key}")
    return key, columns, rows


def _extract_scalars(obj: dict, fields: dict[str, str]) -> dict[str, Any]:
    """Move effective scalar properties, respecting generic typed precedence.

    List-valued native data in ``_CELL_FIELDS`` stay in ``properties`` as a
    layout template; only the mapped cell is extracted. ``EI``, ``Cd`` and
    ``Ca`` lists must be isotropic (y cell ``~`` or equal to the x cell).
    """
    properties = obj.setdefault("properties", {})
    effective = dict(properties)
    for field, native in TYPED_FIELD_MAP.items():
        if field in obj:
            effective[native] = obj[field]
    extracted = {"name": obj["name"]}
    for field, native in fields.items():
        if native not in effective:
            continue
        value = effective[native]
        if field in _CELL_FIELDS and isinstance(value, list):
            _, index, width = _CELL_FIELDS[field]
            if len(value) > width:
                raise ValueError(f"Invalid {native} list: {value}")
            _check_isotropic(native, value)
            properties[native] = value  # layout template
            if index < len(value) and value[index] is not None:
                extracted[field] = value[index]
        elif field in _CELL_FIELDS and _CELL_FIELDS[field][1] != 0:
            continue  # no axial cell in a scalar native value
        else:
            extracted[field] = value
            properties.pop(native, None)
        for generic_field, generic_native in TYPED_FIELD_MAP.items():
            if generic_native == native:
                obj.pop(generic_field, None)
    return extracted


def _connection_table(properties: dict) -> tuple[str, list[str], list]:
    """Reject standalone angles whose precedence is not mapped by this bridge."""
    if any(native in properties for native in _END_FIELDS.values()):
        raise ValueError("Standalone riser connection angles are not supported")
    return _table(properties, {"Connection", *_POSITION_COLUMNS})


def extract_riser(generic: dict) -> Riser:
    """Extract the supported single-line subset, modifying only a deep copy.

    The caller owns the copied fallback dictionary. Required dimensions must
    be scalar values supported by RiserLineType; no engineering values are
    inferred. Multiple lines or vessels are deliberately rejected.
    """
    lines = generic.get("lines") or []
    vessels = generic.get("vessels") or []
    if len(lines) != 1 or len(vessels) != 1:
        raise ValueError("Riser conversion requires one line and one vessel")
    line = lines[0]
    props = line.get("properties") or {}
    _, section_columns, section_rows = _table(props, set(_SECTION_FIELDS.values()))
    sections = [
        {field: row[section_columns.index(native)]
         for field, native in _SECTION_FIELDS.items()}
        for row in section_rows
    ]
    _, columns, rows = _connection_table(props)
    if len(rows) != 2:
        raise ValueError("Riser conversion requires exactly two end connections")
    vessel_name = vessels[0]["name"]
    buoy_names = {obj["name"] for obj in generic.get("buoys_6d", []) or []}
    buoy_names.update(obj["name"] for obj in generic.get("buoys_3d", []) or [])
    ends = []
    for row in rows:
        cells = dict(zip(columns, row))
        name = cells["Connection"]
        end = {"position": [cells[column] for column in _POSITION_COLUMNS]}
        if name == vessel_name:
            end.update(type="vessel", name=name)
        elif name in buoy_names:
            end.update(type="buoy", name=name)
        elif name in {"Anchored", "Fixed", "Free"}:
            end["type"] = "anchor" if name == "Anchored" else name.lower()
        else:
            raise ValueError("Unsupported riser end connection")
        end.update({field: cells[native] for field, native in _END_FIELDS.items()
                    if native in cells})
        ends.append(end)
    referenced_types = {section["line_type"] for section in sections}
    source_types = generic.get("line_types", []) or []
    if len({obj["name"] for obj in source_types}) != len(source_types):
        raise ValueError("Duplicate generic line type names")
    line_types = [_extract_scalars(obj, _LINE_TYPE_FIELDS)
                  for obj in source_types if obj["name"] in referenced_types]
    vessel = _extract_scalars(vessels[0], _VESSEL_FIELDS)
    return Riser.model_validate({
        "vessel": vessel,
        "line_types": line_types,
        "lines": [{"name": line["name"], "sections": sections,
                   "end_a": ends[0], "end_b": ends[1]}],
    })


def _restore_scalars(obj: dict, typed: Any, fields: dict[str, str]) -> None:
    """Overlay authored typed fields only; schema defaults add no native keys.

    Fields in ``_CELL_FIELDS`` replace their cell of a native list template.
    Isotropic edits of ``EI``, normal ``Cd`` and ``Ca`` update both explicit
    x and y cells, retaining ``~`` when the y cell inherits x; a template with
    unequal explicit x and y cells is rejected, whichever cell is edited.
    An axial value without a list template becomes ``[normal, ~, axial]``.
    A list whose first (normal) cell would be undefined is rejected rather
    than emitted as ``[~, ~, axial]``.
    """
    properties = obj.setdefault("properties", {})
    obj["name"] = typed.name
    for field, native in fields.items():
        if field not in typed.model_fields_set:
            continue
        value = getattr(typed, field)
        current = properties.get(native)
        if field in _CELL_FIELDS and (isinstance(current, list) or _CELL_FIELDS[field][1]):
            _, index, width = _CELL_FIELDS[field]
            cells = list(current) if isinstance(current, list) else [current]
            cells += [None] * (width - len(cells))
            # The typed value is isotropic: an explicit y cell must equal x in
            # the template, and takes the edited x value too.
            _check_isotropic(native, cells)
            cells[index] = value
            if index == 0 and cells[1] is not None:
                cells[1] = value
            if cells[0] is None:
                raise ValueError(
                    f"{native} cell {index} is authored but the normal (first) "
                    f"cell is undefined; author the normal value as well"
                )
            properties[native] = cells
        else:
            properties[native] = value
        for generic_field, generic_native in TYPED_FIELD_MAP.items():
            if generic_native == native:
                obj.pop(generic_field, None)


def render_riser(riser: Riser, fallback: GenericModel) -> GenericModel:
    """Rebuild one generic rendering view with authoritative typed values.

    Native tables supply layout and unmapped values only. Section counts and
    line-type identities must remain compatible with the retained templates.
    Buoyancy splits copy each template row, retaining unmapped cells and column
    order. The supplied validated objects are not mutated.
    """
    generic = deepcopy(fallback.model_dump(exclude_unset=True))
    lines = generic.get("lines") or []
    vessels = generic.get("vessels") or []
    if len(lines) != 1 or len(vessels) != 1 or len(riser.lines) != 1:
        raise ValueError("Riser fallback requires one line and one vessel")
    if riser.links or riser.clump_types:
        raise ValueError("Typed links and clumps are not supported by riser fallback")
    if riser.tensioners:
        # The fallback emits no tensioner links; rendering the line without
        # them would drop the top support silently (#3976).
        raise ValueError("Typed tensioners are not supported by riser fallback")
    if riser.buoys:
        # No generic template carries a typed buoy here; emitting the line
        # without it would drop the buoy silently (#3974).
        raise ValueError("Typed buoys are not supported by riser fallback")
    type_templates = {obj["name"]: obj for obj in generic.get("line_types", [])}
    if len(type_templates) != len(generic.get("line_types", [])) or not {
        obj.name for obj in riser.line_types
    }.issubset(type_templates):
        raise ValueError("Riser line types must match the generic fallback")
    for line_type in riser.line_types:
        _restore_scalars(type_templates[line_type.name], line_type, _LINE_TYPE_FIELDS)
    _restore_scalars(vessels[0], riser.vessel, _VESSEL_FIELDS)
    line = lines[0]
    typed_line = riser.lines[0]
    line["name"] = typed_line.name
    props = line["properties"]
    section_key, columns, rows = _table(props, set(_SECTION_FIELDS.values()))
    if len(rows) != len(typed_line.sections):
        raise ValueError("Riser section count must match the generic fallback")
    for row, section in zip(rows, typed_line.sections, strict=True):
        for field, native in _SECTION_FIELDS.items():
            row[columns.index(native)] = getattr(section, field)
    if typed_line.buoyancy_zone is not None:
        units = fallback.general_properties
        system = units.get("UnitsSystem", "SI")
        length_unit = units.get("LengthUnits", "m" if system == "SI" else None)
        if system not in ("SI", "User") or length_unit != "m":
            raise ValueError("An explicit buoyancy_zone requires fallback lengths in metres")
    split_rows = RiserLinesBuilder._apply_buoyancy_zone(
        rows, typed_line.buoyancy_zone,
        line_type_column=columns.index("LineType"),
        length_column=columns.index("Length"),
        target_column=columns.index("TargetSegmentLength"),
        count_column=columns.index("NumberOfSegments") if "NumberOfSegments" in columns else None,
    )
    if len(split_rows) != len(rows):
        section_columns = set(columns) | _EXTRA_SECTION_COLUMNS
        other_columns = _END_COLUMNS.copy()
        for table in props:
            if table == section_key or "[" in table:
                continue
            fields = {column.strip() for column in table.split(",")}
            if fields & section_columns:
                raise ValueError(f"Cannot remap section data {table} after a section split")
            if "," in table:
                other_columns.update(fields)
        for key in props:
            name, bracket, index = key.partition("[")
            if bracket and index.endswith("]") and (name in section_columns or name not in other_columns):
                raise ValueError(f"Cannot remap indexed line property {key} after a section split")
        if "NumberOfSections" in props:
            props["NumberOfSections"] = len(split_rows)
    props[section_key] = split_rows
    _, columns, rows = _connection_table(props)
    if len(rows) != 2:
        raise ValueError("Riser fallback requires exactly two end connections")
    for row, end in zip(rows, (typed_line.end_a, typed_line.end_b), strict=True):
        name = {"anchor": "Anchored", "fixed": "Fixed", "free": "Free"}.get(
            end.type.value, end.name
        )
        row[columns.index("Connection")] = name
        for column, value in zip(_POSITION_COLUMNS, end.position, strict=True):
            row[columns.index(column)] = value
        for field, native in _END_FIELDS.items():
            if native in columns[:len(row)]:
                row[columns.index(native)] = getattr(end, field)
            elif getattr(end, field) != EndConnection.model_fields[field].default:
                raise ValueError(f"Cannot render riser connection angle without a table cell: {native}")
    return GenericModel.model_validate(generic)
