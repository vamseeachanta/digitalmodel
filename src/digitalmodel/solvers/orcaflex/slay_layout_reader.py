"""Licence-free reader of the declared S-lay layout in a generated modular model (#2431).

The reader returns declared input geometry only: sea surface, seabed, vessel,
global support (roller centre) points and the two line ends. It does not
compute the suspended configuration. Anything outside the convention used by
the generator (``lines_builder.py`` and ``vessel_builder.py``) is refused with
``ValueError`` instead of being drawn with a guessed transform; a value that
is not a real number is refused with ``TypeError``.

Only a ``Free`` or ``Fixed`` vessel is read: OrcaFlex gives those an
``InitialPosition`` in global axes, while an ``Anchored`` vessel's z is a height
above the seabed and a vessel connected to a parent object is placed in the
parent's local axes (Orcina webhelp, Objectconnections.htm).
"""

from __future__ import annotations

import math
from dataclasses import dataclass
from pathlib import Path
from typing import Any

from digitalmodel.common.validate import finite, positive
from digitalmodel.solvers.orcaflex.format_converter.modular_to_single import (
    ModularToSingleConverter,
)

Point = tuple[float, float, float]
_END_KEY = "Connection, ConnectionX, ConnectionY, ConnectionZ"
_GLOBAL_VESSEL_CONNECTIONS = ("Free", "Fixed")


@dataclass(frozen=True)
class SlayLayout:
    """Declared layout in global axes, metres and degrees."""

    sea_surface_z: float
    seabed_z: float
    vessel_name: str
    vessel_length: float
    vessel_position: Point
    vessel_heading_deg: float
    supports: tuple[Point, ...]
    end_a: Point
    end_b: Point


def _point(name: str, value: Any) -> Point:
    if not isinstance(value, (list, tuple)) or len(value) != 3:
        raise ValueError(f"{name} must be a list of three coordinates, got {value!r}")
    x, y, z = (finite(f"{name}[{i}]", v) for i, v in enumerate(value))
    return (x, y, z)


def _one(model: dict, key: str) -> dict:
    items = model.get(key)
    if not isinstance(items, list) or not items:
        raise ValueError(f"model has no {key}")
    if len(items) != 1:
        raise ValueError(f"model must have one item in {key}, got {len(items)}")
    if not isinstance(items[0], dict):
        raise ValueError(f"{key}[0] must be a mapping")
    return items[0]


def _zero(name: str, value: Any) -> None:
    if finite(name, value) != 0.0:
        raise ValueError(f"{name} must be zero for this reader, got {value!r}")


def _ends(line: dict) -> tuple[list, list]:
    keys = [k for k in line if isinstance(k, str) and k.startswith(_END_KEY)]
    if len(keys) != 1:
        raise ValueError("line end connection table not found")
    rows = line[keys[0]]
    columns = [c.strip() for c in keys[0].split(",")]
    if not isinstance(rows, list) or len(rows) != 2:
        raise ValueError("line must have exactly two end rows")
    ends = []
    for label, row in zip(("End A", "End B"), rows):
        # Trailing columns may be omitted (the generator leaves out zRelativeTo).
        if not isinstance(row, list) or not 4 <= len(row) <= len(columns):
            raise ValueError(f"{label} connection row is malformed: {row!r}")
        ends.append(dict(zip(columns, row)))
    return ends[0], ends[1]


def layout_from_model(model: dict) -> SlayLayout:
    """Return the declared layout of a merged (single-document) model mapping."""
    if not isinstance(model, dict):
        raise ValueError("model must be a mapping")
    general = model.get("General", {})
    if general.get("UnitsSystem", "SI") != "SI" or general.get("LengthUnits", "m") != "m":
        raise ValueError("UnitsSystem must use SI lengths in metres")
    env = model.get("Environment")
    if not isinstance(env, dict):
        raise ValueError("model has no Environment")
    if env.get("SeabedType") != "Flat":
        raise ValueError(f"SeabedType must be Flat, got {env.get('SeabedType')!r}")
    _zero("SeabedSlope", env.get("SeabedSlope", 0.0))
    surface_z = finite("WaterSurfaceZ", env.get("WaterSurfaceZ"))
    seabed_z = surface_z - positive("SeabedOriginDepth", env.get("SeabedOriginDepth"))

    vessel = _one(model, "Vessels")
    connection = vessel.get("Connection")
    if not (isinstance(connection, str) and connection in _GLOBAL_VESSEL_CONNECTIONS):
        raise ValueError(
            f"vessel Connection must be Free or Fixed (global InitialPosition), got {connection!r}"
        )
    for key in ("InitialHeel", "InitialTrim"):
        if key in vessel:
            _zero(key, vessel[key])
    if vessel.get("SupportGeometrySpecification") != "Explicit":
        raise ValueError("SupportGeometrySpecification must be Explicit")
    position = _point("InitialPosition", vessel.get("InitialPosition"))
    heading = finite("InitialHeading", vessel.get("InitialHeading"))
    length = positive("Length", vessel.get("Length"))
    systems = {}
    for i, cs in enumerate(vessel.get("SupportCoordinateSystems") or []):
        if not isinstance(cs, dict):
            raise ValueError(f"SupportCoordinateSystems[{i}] must be a mapping")
        name = cs.get("SupportCoordinateSystemName")
        if name is None:
            raise ValueError(f"SupportCoordinateSystems[{i}] has no SupportCoordinateSystemName")
        if name in systems:
            raise ValueError(f"duplicate support coordinate system name {name!r}")
        orientation = _point(f"{name} orientation", cs.get("SupportCoordinateSystemOrientation"))
        for j, v in enumerate(orientation):
            _zero(f"{name} SupportCoordinateSystemOrientation[{j}]", v)
        systems[name] = _point(f"{name} position", cs.get("SupportCoordinateSystemPos"))
    cos_h, sin_h = math.cos(math.radians(heading)), math.sin(math.radians(heading))
    supports = []
    for i, support in enumerate(vessel.get("Supports") or []):
        if not isinstance(support, dict):
            raise ValueError(f"Supports[{i}] must be a mapping")
        cs_name = support.get("SupportCoordinateSystem")
        if cs_name not in systems:
            raise ValueError(f"support {i} names unknown coordinate system {cs_name!r}")
        ox, oy, oz = systems[cs_name]
        sx, sy, sz = _point(f"support {i} SupportPosition", support.get("SupportPosition"))
        lx, ly = ox + sx, oy + sy
        supports.append(
            (
                position[0] + lx * cos_h - ly * sin_h,
                position[1] + lx * sin_h + ly * cos_h,
                position[2] + oz + sz,
            )
        )

    end_a, end_b = _ends(_one(model, "Lines"))
    if end_a.get("Connection") != "Free":
        raise ValueError(f"End A Connection must be Free, got {end_a.get('Connection')!r}")
    if end_b.get("Connection") != "Anchored":
        raise ValueError(f"End B Connection must be Anchored, got {end_b.get('Connection')!r}")
    if end_b.get("ConnectionzRelativeTo") is not None:
        raise ValueError("End B ConnectionzRelativeTo must be unset (local seabed)")
    xyz = ("ConnectionX", "ConnectionY", "ConnectionZ")
    a = _point("End A", [end_a[k] for k in xyz])
    b = _point("End B", [end_b[k] for k in xyz])
    return SlayLayout(
        sea_surface_z=surface_z,
        seabed_z=seabed_z,
        vessel_name=str(vessel.get("Name")),
        vessel_length=length,
        vessel_position=position,
        vessel_heading_deg=heading,
        supports=tuple(supports),
        end_a=a,
        end_b=(b[0], b[1], seabed_z + b[2]),
    )


def read_layout(master: Path) -> SlayLayout:
    """Flatten the includes of ``master`` and return its declared layout."""
    return layout_from_model(ModularToSingleConverter().merge_to_dict(Path(master)))
