"""RollerBuilder: SRP sub-builder for roller buoy generation."""
from __future__ import annotations

import math
from typing import Any

from .base import BaseBuilder
from ._buoy_geometry import DEFAULT_WIREFRAME_EDGES, DEFAULT_WIREFRAME_VERTICES


# Roller drum diameter (m) when neither the station nor a named geometry gives one.
DEFAULT_STATION_DIAMETER = 0.5


def roller_types(equipment):
    """Resolve each station to a type with one diameter and friction pair.

    A station that omits ``diameter`` (None) takes the diameter of the named
    ``equipment.support_types`` geometry, else the 0.5 m station default.
    None survives ``model_dump`` and reload, so the choice does not depend on
    ``model_fields_set``. The returned station is a copy carrying the
    diameter that is written.
    """
    arrangement = equipment.get_effective_rollers()
    if not arrangement:
        return []
    geometry = {g.name: g.diameter for g in equipment.support_types}
    reserved = {r.support_type for r in equipment.stinger.rollers} if equipment.stinger else set()
    if equipment.tugs:
        reserved.add("Support type1")
    reserved.update(g.name for g in equipment.support_types)
    taken = reserved | {s.support_type for s in arrangement.stations}
    types = {}
    result = []
    for i, station in enumerate(arrangement.stations, 1):
        base = station.support_type
        if station.diameter is None:
            station = station.model_copy(
                update={"diameter": geometry.get(base, DEFAULT_STATION_DIAMETER)})
        key = (base, station.diameter, station.friction_coefficient)
        if key not in types:
            name = base
            if base in reserved:
                name = f"{base} roller {i}"
                while name in taken:
                    name += "_"
            types[key] = name
            taken.add(name)
            reserved.add(base)
        result.append((types[key], station))
    return result


class RollerBuilder(BaseBuilder):
    """Builds roller buoys for pipeline support arrangements.

    Not registered in BuilderRegistry — instantiated by BuoysBuilder orchestrator.
    """

    def build(self) -> dict[str, Any]:
        """Build roller buoys from effective roller arrangement.

        Returns:
            Dict with 'buoys' (list of 6D buoy dicts) and 'names' (list of str).
        """
        arrangement = self.spec.equipment.get_effective_rollers()
        if arrangement is None:
            return {"buoys": [], "names": []}

        pipeline_name = self.spec.pipeline.name
        buoys: list[dict[str, Any]] = []
        names: list[str] = []

        for idx, (support_name, station) in enumerate(roller_types(self.spec.equipment)):
            name = f"Roller_{idx + 1}" if len(arrangement.stations) > 1 else "Rollers"
            supports = self.get_support_geometry(station, arrangement.type)
            for support in supports:
                support["SupportType"] = support_name

            buoy: dict[str, Any] = {
                "Name": name,
                "BuoyType": "Lumped buoy",
                "Connection": "Fixed",
                "DampingRelativeTo": "Earth",
                "DisturbanceVessel": "(none)",
                "WaveCalculationMethod": "Specified by environment",
                "InitialPosition": station.position,
                "InitialAttitude": [0, 0, 0],
                "Mass": 0,
                "MomentsOfInertia": [0, 0, 0],
                "CentreOfMass": [0, 0, 0],
                "LumpedBuoyAddedMassMethod": "Diagonal values",
                "Volume": 0,
                "Height": 6,
                "CentreOfVolume": [0, 0, 0],
                "UnitDampingForce": [0, 0, 0],
                "UnitDampingMoment": [0, 0, 0],
                "DragArea": [0, 0, 0],
                "DragAreaMoment": [0, 0, 0],
                "DragForceCoefficient": [0, 0, 0],
                "DragMomentCoefficient": [0, 0, 0],
                "HydrodynamicMass": [0, 0, 0],
                "HydrodynamicInertia": [0, 0, 0],
                "AddedMassCoefficient": [0, 0, 0],
                "AddedInertiaCoefficient": [0, 0, 0],
                "FluidAccelerationForceCoefficient": [0, 0, 0],
                "LumpedBuoySlamArea": 0,
                "LumpedBuoySlamForceDataEntry": 0,
                "LumpedBuoySlamForceDataExit": 0,
                "SupportGeometrySpecification": "Explicit",
                "SupportReleaseStage": None,
                "SupportCoordinateSystems": [{
                    "SupportCoordinateSystemName": "Coordinate system1",
                    "SupportCoordinateSystemPos": [0, 0, 0],
                    "SupportCoordinateSystemOrientation": [0, 0, 0],
                }],
                "SupportedLine": [pipeline_name],
                "Supports": supports,
                "TotalContactArea": 0,
                "WireFrameOrigin": [0, 0, 0],
                "WireFrameSymmetry": "None",
                "WireFrameType": "Edges",
                "VertexX, VertexY, VertexZ": DEFAULT_WIREFRAME_VERTICES,
                "EdgeFrom, EdgeTo, EdgeDiameter": DEFAULT_WIREFRAME_EDGES,
            }
            buoys.append(buoy)
            names.append(name)

        self._register_entity("roller_buoy_names", names)
        return {"buoys": buoys, "names": names}

    @staticmethod
    def get_support_geometry(station, roller_type) -> list[dict[str, Any]]:
        """Calculate support positions based on roller type and geometry.

        V-roller geometry (per support pair):
            half_angle = v_angle / 2
            r = diameter / 2
            lateral_offset = r * sin(radians(half_angle))
            vertical_offset = -r * cos(radians(half_angle))

        Args:
            station: RollerStation instance.
            roller_type: RollerType enum value.

        Returns:
            List of support dicts for OrcaFlex.
        """
        from digitalmodel.solvers.orcaflex.modular_generator.schema._enums import RollerType

        supports: list[dict[str, Any]] = []
        # A bare station with no diameter takes the station default; named
        # geometry diameters are resolved by roller_types().
        diameter = DEFAULT_STATION_DIAMETER if station.diameter is None else station.diameter
        r = diameter / 2
        h_off = station.height_offset

        if roller_type == RollerType.V_ROLLER and station.v_angle is not None:
            half_angle = station.v_angle / 2
            lateral = r * math.sin(math.radians(half_angle))
            vertical = -r * math.cos(math.radians(half_angle)) + h_off

            supports.append({
                "SupportType": station.support_type,
                "SupportCoordinateSystem": "Coordinate system1",
                "SupportPosition": [0, lateral, vertical],
                "SupportOrientation": [0, 0, 0],
            })
            supports.append({
                "SupportType": station.support_type,
                "SupportCoordinateSystem": "Coordinate system1",
                "SupportPosition": [0, -lateral, vertical],
                "SupportOrientation": [0, 180, 0],
            })

            for j in range(2, station.support_count):
                x_offset = (j - 1) * 0.5 * (1 if j % 2 == 0 else -1)
                side = 1 if j % 2 == 0 else -1
                supports.append({
                    "SupportType": station.support_type,
                    "SupportCoordinateSystem": "Coordinate system1",
                    "SupportPosition": [x_offset, side * lateral, vertical],
                    "SupportOrientation": [0, 0 if side > 0 else 180, 0],
                })

        elif roller_type == RollerType.FLAT:
            for j in range(station.support_count):
                y_offset = (j - station.support_count / 2 + 0.5) * r
                supports.append({
                    "SupportType": station.support_type,
                    "SupportCoordinateSystem": "Coordinate system1",
                    "SupportPosition": [0, y_offset, h_off],
                    "SupportOrientation": [0, 0, 0],
                })

        elif roller_type == RollerType.CRADLE:
            for j in range(station.support_count):
                angle = math.pi * (j + 0.5) / station.support_count
                y = r * math.cos(angle)
                z = -r * math.sin(angle) + h_off
                supports.append({
                    "SupportType": station.support_type,
                    "SupportCoordinateSystem": "Coordinate system1",
                    "SupportPosition": [0, y, z],
                    "SupportOrientation": [0, 0, 0],
                })

        return supports
