"""Synthetic installation cases. Geometry follows Orcina support and connection data."""

import math

import numpy as np
import pytest

from digitalmodel.solvers.orcaflex.modular_generator.builders.context import BuilderContext
from digitalmodel.solvers.orcaflex.modular_generator.builders.lines_builder import LinesBuilder
from digitalmodel.solvers.orcaflex.modular_generator.builders.roller_builder import RollerBuilder
from digitalmodel.solvers.orcaflex.modular_generator.builders.shapes_builder import ShapesBuilder
from digitalmodel.solvers.orcaflex.modular_generator.builders.supports_builder import SupportsBuilder
from digitalmodel.solvers.orcaflex.modular_generator.builders.winch_builder import WinchBuilder
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec
from digitalmodel.solvers.orcaflex.modular_generator.schema.equipment import (
    Ramp, Tensioner, Vessel, VesselProperties,
)
from digitalmodel.solvers.orcaflex.modular_generator.schema.riser import EndConnection, RiserLineType
from digitalmodel.solvers.orcaflex.modular_generator.schema.riser_tensioner import RiserTensioner

from .builders.test_roller_builder import _make_floating_spec
from .test_riser_line_connection_placement_7696 import _with


@pytest.fixture
def rollers():
    spec = _make_floating_spec(roller_arrangement={
        "type": "flat",
        "stations": [
            dict(position=[x, 0, 0], diameter=d, friction_coefficient=mu,
                 height_offset=1, support_count=1)
            for x, d, mu in [(0, 0.5, 0.3), (10, 0.7, 0.1), (20, 0.5, 0.2)]
        ],
    })
    context = BuilderContext()
    data = SupportsBuilder(spec, context).build()
    buoys = RollerBuilder(spec, context).build()["buoys"]
    data.update(LinesBuilder(spec, context).build())
    return data, buoys


def test_global_height(rollers):
    buoy = rollers[1][0]
    assert buoy["InitialAttitude"] == [0, 0, 0]
    assert buoy["Supports"][0]["SupportPosition"] == [0, 0, 1]


def test_roller_radii(rollers):
    data, buoys = rollers
    radii = {s["Name"]: s["Diameter"] / 2 for s in data["SupportTypes"]}
    assert [radii[b["Supports"][0]["SupportType"]] for b in buoys] == [0.25, 0.35, 0.25]


def test_sliding_force(rollers):
    data, buoys = rollers
    # Orcina E03 support friction table, synthetic normal force 100 kN.
    key = ("FrictionCoefficientSupportTypeName, SupportTypeFrictionCoefficientLineName, "
           "SupportTypeLateralCoefficient, SupportTypeAxialCoefficient")
    rows = {(s, line): (lat, ax) for s, line, lat, ax in data["FrictionCoefficients"][key]}
    for buoy, force in zip(buoys, [30, 10, 20], strict=True):
        pair = buoy["Supports"][0]["SupportType"], buoy["SupportedLine"][0]
        assert [100 * mu for mu in rows[pair]] == [force, force]


VESSEL = dict(loa=100, beam=20, draft=5, cog=[0, 0, 0], gyration_radii=[6, 25, 25])


def test_no_unscaled_wire_properties():
    spec = _make_floating_spec(with_tugs=False)
    spec.equipment.vessel = Vessel(name="v", properties=VESSEL)
    spec.equipment.tensioner = Tensioner(tension_value=500, stiffness=1000, damping=50)
    with pytest.raises(ValueError, match="stiffness"):
        WinchBuilder(spec, BuilderContext()).build()


def test_curved_plate_profile():
    spec = _make_floating_spec()
    spec.equipment.ramps = [Ramp(type="curved_plate", name="r", size=[12, 4, 4])]
    plate = ShapesBuilder(spec, BuilderContext()).build()["Shapes"][0]
    assert plate["ProfileDistanceAlongAxis, ProfileDiameter"] == [[0, 4], [12, 4]]
    spec.equipment.ramps[0].size = [12, 4, 5]
    with pytest.raises(ValueError, match="size"):
        ShapesBuilder(spec, BuilderContext()).build()


@pytest.mark.parametrize("changes", [
    {"drag_coefficient": v} for v in (False, -1.2, math.nan, "-1.2", "NaN")
] + [{"stress_od": 0.24}, {"stress_id": 0.30}, {"stress_od": 0.2, "stress_id": 0.25}])
def test_riser_section(changes):
    values = dict(name="pipe", outer_diameter=0.30, inner_diameter=0.25,
                  mass_per_length=0.1, bending_stiffness=100, axial_stiffness=500000)
    assert RiserLineType(**values, drag_coefficient="Cd table").drag_coefficient == "Cd table"
    with pytest.raises(ValueError, match="drag_coefficient|stress"):
        RiserLineType(**values, **changes)


@pytest.mark.parametrize("x,z", [(0, 180), (0, -1), (0, math.nan), (1, 15)])
def test_link_on_parent(x, z):
    data = _with()
    parent = data["riser"]["lines"][0]
    parent["sections"][0]["length"] = 150
    end = dict(object_name=parent["name"], x=0, y=0, z=150, z_relative_to="End A")
    data["riser"]["links"] = [dict(
        name="link", link_type="tether", stiffness=100, unstretched_length=10,
        connections=[end, dict(object_name="Anchored", x=0, y=0, z=0)],
    )]
    ProjectInputSpec(**data)
    end.update(x=x, z=z)
    with pytest.raises(ValueError):
        ProjectInputSpec(**data)


def test_downward_declination():
    end = EndConnection(type="fixed", position=[0, 0, -100], declination=180)
    assert math.cos(math.radians(end.declination)) == -1
    assert "180" in EndConnection.model_fields["declination"].description


def test_riser_boolean_load():
    with pytest.raises(ValueError, match="total_tension"):
        RiserTensioner(name="unit", line="r", count=4, radius=3, vessel_z=4,
                       stiffness=500, total_tension=True)


@pytest.mark.parametrize("tension,capacity", [(True, 500), (1000, "inf"), (1, True)])
def test_tensioner_pass_requires_measurements(tension, capacity):
    with pytest.raises(ValueError):
        Tensioner(tension_value=tension, capacity_kn=capacity)


@pytest.mark.parametrize("value", [0, math.inf])
def test_displacement(value):
    assert VesselProperties(**VESSEL).displacement is None
    with pytest.raises(ValueError, match="displacement"):
        VesselProperties(**VESSEL, displacement=value)


@pytest.mark.parametrize("name", ["CWC80", None])
def test_unique_weight_coatings(name):
    data = _make_floating_spec().model_dump()
    data["pipeline"]["coatings"]["weight"] = [
        dict(name="CWC80", thickness=0.08, density=3),
        dict(name=name, thickness=0.08, density=2.2),
    ]
    with pytest.raises(ValueError, match="CWC80"):
        ProjectInputSpec(**data)


@pytest.mark.parametrize("start", [80, 120])
def test_section_continuity(start):
    data = _make_floating_spec().model_dump()
    data["pipeline"]["segments"] = [
        dict(type="pipe", length=100, segment_length=5),
        dict(type="pipe+CWC", length=50, segment_length=5, start_arc_length=start),
    ]
    with pytest.raises(ValueError, match="start_arc_length"):
        ProjectInputSpec(**data)


@pytest.mark.parametrize("field,value", [
    ("outer_diameter", True), ("outer_diameter", "inf"), ("youngs_modulus", True),
])
def test_pipe_measurements(field, value):
    data = _make_floating_spec().model_dump()
    pipe = data["pipeline"]
    target = pipe["dimensions"] if field == "outer_diameter" else pipe
    target[field] = value
    with pytest.raises(ValueError, match=field):
        ProjectInputSpec(**data)


@pytest.mark.parametrize("end", [0, 120, math.inf])
def test_buoyancy_bounds(end):
    data = _make_floating_spec(with_tugs=False).model_dump()
    data["pipeline"]["segments"][0]["length"] = 100
    data["equipment"]["buoyancy_modules"] = dict(
        spacing=10, end_arc_length=end, properties={"volume": 1},
    )
    with pytest.raises(ValueError, match="arc_length|buoyancy"):
        ProjectInputSpec(**data).get_buoyancy_module_positions()


def test_named_support_diameter_kept_when_station_omits_it():
    # Orcina Supports, Support type data: contact radius = Diameter / 2.
    spec = _make_floating_spec(roller_arrangement={
        "type": "flat",
        "stations": [dict(position=[0, 0, 0], support_type="Deck", support_count=1)],
    })
    data = spec.model_dump(exclude_unset=True)
    data["equipment"]["support_types"] = [
        {"name": "Deck", "geometry": "Flat", "diameter": 1.2, "flat_length": 3}]
    spec = ProjectInputSpec(**data)
    assert "diameter" not in spec.equipment.roller_arrangement.stations[0].model_fields_set
    context = BuilderContext()
    types = {s["Name"]: s for s in SupportsBuilder(spec, context).build()["SupportTypes"]}
    (buoy,) = RollerBuilder(spec, context).build()["buoys"]
    used = types[buoy["Supports"][0]["SupportType"]]
    assert used["Diameter"] / 2 == pytest.approx(0.60)
    assert used["Geometry"] == "Flat" and used["FlatSupportLength"] == 3
    assert types["Deck"]["Diameter"] == 1.2


def _deck_spec(**station):
    spec = _make_floating_spec(roller_arrangement={
        "type": "flat",
        "stations": [dict(position=[0, 0, 0], support_type="Deck", support_count=1, **station)],
    })
    data = spec.model_dump(exclude_unset=True)
    data["equipment"]["support_types"] = [
        {"name": "Deck", "geometry": "Flat", "diameter": 1.2, "flat_length": 3}]
    return ProjectInputSpec(**data)


def _contact_diameter(spec):
    context = BuilderContext()
    types = {s["Name"]: s for s in SupportsBuilder(spec, context).build()["SupportTypes"]}
    (buoy,) = RollerBuilder(spec, context).build()["buoys"]
    return types[buoy["Supports"][0]["SupportType"]]["Diameter"]


def test_named_support_diameter_survives_export_and_reload():
    # Orcina Supports, Support type data: a full model_dump and reload keeps
    # the omitted diameter omitted, so the radius stays 1.2 / 2 = 0.60 m.
    spec = _deck_spec()
    spec = ProjectInputSpec(**spec.model_dump())
    assert _contact_diameter(spec) / 2 == pytest.approx(0.60)
    explicit = ProjectInputSpec(**_deck_spec(diameter=0.6).model_dump())
    assert _contact_diameter(explicit) == pytest.approx(0.6)


def test_default_station_diameter_without_named_geometry():
    spec = _make_floating_spec(roller_arrangement={
        "type": "flat", "stations": [dict(position=[0, 0, 0], support_count=1)]})
    assert _contact_diameter(ProjectInputSpec(**spec.model_dump())) == pytest.approx(0.5)


@pytest.mark.parametrize("field,value", [
    ("diameter", True), ("diameter", np.bool_(True)), ("diameter", math.nan),
    ("diameter", np.timedelta64(1, "s")), ("diameter", 1 + 0j), ("diameter", "abc"),
    ("friction_coefficient", True), ("friction_coefficient", np.bool_(False)),
    ("friction_coefficient", None), ("friction_coefficient", math.nan),
    ("height_offset", True), ("v_angle", True),
])
def test_roller_station_refuses_non_measurements(field, value):
    with pytest.raises(ValueError, match=field):
        _deck_spec(**{field: value})


def test_roller_station_takes_numpy_numbers():
    spec = _deck_spec(diameter=np.float32(0.75), friction_coefficient=np.int32(0))
    station = spec.equipment.roller_arrangement.stations[0]
    assert station.diameter == pytest.approx(0.75) and station.friction_coefficient == 0


@pytest.mark.parametrize("size", [[12, True, True], [12, 1, np.bool_(True)],
                                  [math.nan, 1, 1], [12, None, 1]])
def test_ramp_size_refuses_non_measurements(size):
    with pytest.raises(ValueError, match="size"):
        Ramp(name="r", type="curved_plate", size=size)


def test_named_geometry_refuses_boolean_diameter():
    data = _deck_spec().model_dump(exclude_unset=True)
    data["equipment"]["support_types"][0]["diameter"] = True
    with pytest.raises(ValueError, match="diameter"):
        ProjectInputSpec(**data)


@pytest.mark.parametrize("name", ["", "   "])
def test_blank_roller_support_name_refused(name):
    spec = _make_floating_spec(roller_arrangement={"type": "flat", "stations": [
        dict(position=[0, 0, 0], support_count=1)]})
    data = spec.model_dump(exclude_unset=True)
    data["equipment"]["roller_arrangement"]["stations"][0]["support_type"] = name
    with pytest.raises(ValueError, match="support_type"):
        ProjectInputSpec(**data)


def test_bare_station_support_geometry_uses_default_diameter():
    from digitalmodel.solvers.orcaflex.modular_generator.schema._enums import RollerType
    from digitalmodel.solvers.orcaflex.modular_generator.schema.equipment import RollerStation
    station = RollerStation(position=[0, 0, 0], v_angle=120)
    supports = RollerBuilder.get_support_geometry(station, RollerType.V_ROLLER)
    # r = 0.5 / 2 = 0.25 m; lateral = 0.25 sin 60° = 0.216506 m.
    assert abs(supports[0]["SupportPosition"][1]) == pytest.approx(0.25 * math.sin(math.radians(60)))
