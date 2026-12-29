# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Offline conversion contracts using authored synthetic riser input.

All physical numbers below are synthetic input, not design recommendations.
Expected values are copied from that authored input; the length check is the
independent hand sum of the two authored section lengths.
"""

from copy import deepcopy
from datetime import datetime, timedelta

import numpy as np
import pytest
import yaml

from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec, Riser
from digitalmodel.solvers.orcaflex.spec_upgrader import (
    DetectedModelType,
    detect_model_type,
    upgrade_spec,
)

CONNECTIONS = (
    "Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionAzimuth, "
    "ConnectionDeclination, ConnectionGamma, ConnectionReleaseStage, "
    "ConnectionzRelativeTo"
)
SECTIONS = "LineType, Length, TargetSegmentLength, NumberOfSegments"


@pytest.fixture
def single_riser():
    """An authored two-section riser with deliberate pass-through properties."""
    return {
        "metadata": {
            "name": "synthetic_riser",
            "description": "Synthetic conversion contract",
            "structure": "riser",
            "operation": "in-place",
        },
        "environment": {"water": {"depth": 200}, "seabed": {"stiffness": {}}},
        "generic": {
            "vessel_types": [{"name": "SupportType", "length": 80}],
            "vessels": [{
                "name": "Support",
                "vessel_type": "SupportType",
                "initial_position": [1, 2, 3],
                "properties": {"PrimaryMotion": "None", "InitialHeading": 25},
            }],
            "line_types": [{
                "name": "Flexible Riser",
                "category": "General",
                "outer_diameter": 0.3,
                "inner_diameter": 0.2,
                "mass_per_length": 0.1,
                "bending_stiffness": 120,
                "axial_stiffness": 500000,
                "properties": {"GJ": 15, "Cd": 1.1, "UnmappedTable": [[2, 4]]},
            }],
            "lines": [{
                "name": "Synthetic Riser",
                "line_type_refs": ["Flexible Riser"],
                "properties": {
                    CONNECTIONS: [
                        ["Support", 4, 5, -10, 15, 80, 7, None, "End A"],
                        ["Anchored", 150, 8, 0.2, 190, 95, -3, 2, "End B"],
                    ],
                    SECTIONS: [
                        ["Flexible Riser", 120, 2, 60],
                        ["Flexible Riser", 45, 1.5, 30],
                    ],
                    "ContentsDensity": 0.8,
                    "UnmappedSetting": {"enabled": True, "values": [3, None]},
                },
            }],
            "general_properties": {"StaticsMaxIterations": 500},
            "groups": {"data": {"Structure": {"Synthetic Riser": "Model"}}},
        },
        "unmapped_root": {"annotation": ["retain", "verbatim"]},
    }


def generated_mapping(spec, output):
    """Compare every generated YAML document, including master and parameters."""
    generator = ModularModelGenerator.from_spec(ProjectInputSpec(**spec))
    generator.generate(output)
    return {
        path.relative_to(output).as_posix(): yaml.safe_load(path.read_text(encoding="utf-8"))
        for path in output.rglob("*.yml")
    }


def test_upgrade_single_riser_preserves_sections_and_connections(single_riser):
    assert detect_model_type(single_riser).model_type == DetectedModelType.RISER
    upgraded = upgrade_spec(single_riser, DetectedModelType.RISER)
    riser = Riser(**upgraded["riser"])
    line = riser.lines[0]
    authored = single_riser["generic"]["lines"][0]["properties"]
    assert line.name == single_riser["generic"]["lines"][0]["name"]
    for section, row in zip(line.sections, authored[SECTIONS], strict=True):
        assert [section.line_type, section.length, section.segment_length] == row[:3]
    assert line.get_total_length() == 120 + 45  # independent authored length sum
    for end, row in zip((line.end_a, line.end_b), authored[CONNECTIONS], strict=True):
        assert end.position == row[1:4]
        assert [end.azimuth, end.declination, end.gamma] == row[4:7]
    assert line.end_a.type.value == "vessel"
    assert line.end_a.name == "Support"
    assert line.end_b.type.value == "anchor"
    line_type = riser.line_types[0]
    for field in ("outer_diameter", "inner_diameter", "mass_per_length",
                  "bending_stiffness", "axial_stiffness"):
        assert getattr(line_type, field) == single_riser["generic"]["line_types"][0][field]
    assert line_type.torsional_stiffness == single_riser["generic"]["line_types"][0]["properties"]["GJ"]
    assert riser.vessel.position == single_riser["generic"]["vessels"][0]["initial_position"]


def test_upgrade_riser_preserves_unmapped_properties(single_riser):
    upgraded = upgrade_spec(single_riser, DetectedModelType.RISER)
    fallback = upgraded["generic"]
    assert upgraded["unmapped_root"] == single_riser["unmapped_root"]
    for field in ("vessel_types", "general_properties", "groups"):
        assert fallback[field] == single_riser["generic"][field]
    assert fallback["lines"][0]["properties"]["UnmappedSetting"] == single_riser["generic"]["lines"][0]["properties"]["UnmappedSetting"]
    assert fallback["line_types"][0]["properties"]["UnmappedTable"] == single_riser["generic"]["line_types"][0]["properties"]["UnmappedTable"]
    # Scalar properties have moved to the typed section, not a shadow copy.
    assert "outer_diameter" not in fallback["line_types"][0]
    assert "GJ" not in fallback["line_types"][0]["properties"]


def test_upgrade_riser_leaves_input_unchanged(single_riser):
    original = deepcopy(single_riser)
    upgraded = upgrade_spec(single_riser, DetectedModelType.RISER)
    assert single_riser == original
    upgraded["generic"]["lines"][0]["properties"]["UnmappedSetting"]["values"].append("changed")
    upgraded["riser"]["lines"][0]["end_a"]["position"][0] = 99
    assert single_riser == original


def test_upgrade_riser_yaml_round_trip(single_riser, tmp_path):
    before = generated_mapping(single_riser, tmp_path / "before")
    upgraded = upgrade_spec(single_riser, DetectedModelType.RISER)
    # Exercise a serialized public spec, not an in-memory-only adapter.
    upgraded = yaml.safe_load(yaml.safe_dump(upgraded))
    assert generated_mapping(upgraded, tmp_path / "after") == before


def test_validated_model_serialization_preserves_mapped_scalars(single_riser, tmp_path):
    upgraded = ProjectInputSpec(**upgrade_spec(single_riser, DetectedModelType.RISER))
    reloaded = yaml.safe_load(yaml.safe_dump(upgraded.model_dump(mode="json")))
    objects = generated_mapping(reloaded, tmp_path / "serialized")["includes/20_generic_objects.yml"]
    line_type = objects["LineTypes"][0]
    assert [line_type[key] for key in ("OD", "ID", "MassPerUnitLength", "EI", "EA")] == [
        0.3, 0.2, 0.1, 120, 500000,
    ]
    assert objects["Vessels"][0]["VesselType"] == "SupportType"
    assert objects["Vessels"][0]["InitialPosition"] == [1, 2, 3]


@pytest.mark.parametrize("alias_value", [None, 0.4])
def test_typed_edits_override_conflicting_fallback_aliases(single_riser, tmp_path, alias_value):
    upgraded = upgrade_spec(single_riser, DetectedModelType.RISER)
    upgraded["generic"]["line_types"][0]["outer_diameter"] = alias_value
    upgraded["generic"]["vessels"][0].update(vessel_type="OtherType", initial_position=[9, 9, 9])
    upgraded["riser"]["line_types"][0]["outer_diameter"] = 0.35
    upgraded["riser"]["vessel"]["position"] = [4, 5, 6]
    original = deepcopy(upgraded)
    objects = generated_mapping(upgraded, tmp_path / "conflict")["includes/20_generic_objects.yml"]
    assert objects["LineTypes"][0]["OD"] == 0.35
    assert objects["Vessels"][0]["VesselType"] == "SupportType"
    assert objects["Vessels"][0]["InitialPosition"] == [4, 5, 6]
    assert upgraded == original


@pytest.mark.parametrize("target", [DetectedModelType.MOORING, DetectedModelType.PIPELINE,
                                    DetectedModelType.GENERIC])
def test_other_upgrades_remain_unsupported(single_riser, target):
    with pytest.raises(NotImplementedError, match="planned for v2"):
        upgrade_spec(single_riser, target)


def test_typed_edits_reach_generated_yaml(single_riser, tmp_path):
    upgraded = upgrade_spec(single_riser, DetectedModelType.RISER)
    # Synthetic edit values; expected values are these authored assignments.
    line = upgraded["riser"]["lines"][0]
    line["sections"][0]["length"] = 125
    line["end_b"]["position"] = [160, 9, 0.3]
    upgraded["riser"]["line_types"][0]["outer_diameter"] = 0.35
    mapping = generated_mapping(upgraded, tmp_path / "edited")
    objects = mapping["includes/20_generic_objects.yml"]
    assert objects["Lines"][0][SECTIONS][0][1] == 125
    assert objects["Lines"][0][CONNECTIONS][1][1:4] == [160, 9, 0.3]
    assert objects["LineTypes"][0]["OD"] == 0.35


@pytest.mark.parametrize("field,value", [("azimuth", 45), ("declination", 60), ("gamma", 12)])
@pytest.mark.parametrize("end_name", ["end_a", "end_b"])
@pytest.mark.parametrize("layout", ["four_columns", "short_row"])
def test_unrepresentable_angular_edits_are_rejected(single_riser, tmp_path, field, value, end_name, layout):
    props = single_riser["generic"]["lines"][0]["properties"]
    rows = props.pop(CONNECTIONS)
    key = ", ".join(CONNECTIONS.split(", ")[:4]) if layout == "four_columns" else CONNECTIONS
    props[key] = [row[:4] for row in rows]
    upgraded = upgrade_spec(single_riser, DetectedModelType.RISER)
    upgraded["riser"]["lines"][0][end_name][field] = value
    original = deepcopy(upgraded)
    with pytest.raises(ValueError, match="Cannot render riser connection angle"):
        generated_mapping(upgraded, tmp_path / "unrepresentable")
    assert upgraded == original


@pytest.mark.parametrize("native", ["ConnectionAzimuth", "ConnectionDeclination", "ConnectionGamma"])
@pytest.mark.parametrize("stage", ["upgrade", "render"])
def test_standalone_connection_angles_are_rejected(single_riser, tmp_path, native, stage):
    spec = single_riser if stage == "upgrade" else upgrade_spec(single_riser, DetectedModelType.RISER)
    props = spec["generic"]["lines"][0]["properties"]
    rows = props.pop(CONNECTIONS)
    props[", ".join(CONNECTIONS.split(", ")[:4])] = [row[:4] for row in rows]
    props[native] = [row[CONNECTIONS.split(", ").index(native)] for row in rows]
    original = deepcopy(spec)
    with pytest.raises(ValueError, match="Standalone riser connection angles are not supported"):
        if stage == "upgrade":
            upgrade_spec(spec, DetectedModelType.RISER)
        else:
            generated_mapping(spec, tmp_path / "standalone")
    assert spec == original


def test_unedited_four_column_connections_round_trip(single_riser, tmp_path):
    props = single_riser["generic"]["lines"][0]["properties"]
    rows = props.pop(CONNECTIONS)
    props[", ".join(CONNECTIONS.split(", ")[:4])] = [row[:4] for row in rows]
    upgraded = upgrade_spec(single_riser, DetectedModelType.RISER)
    assert generated_mapping(upgraded, tmp_path / "after") == generated_mapping(single_riser, tmp_path / "before")


@pytest.mark.parametrize("field,column,value", [("azimuth", 4, 45), ("declination", 5, 60), ("gamma", 6, 12)])
@pytest.mark.parametrize("end_name,row", [("end_a", 0), ("end_b", 1)])
def test_representable_angular_edits_reach_generated_yaml(single_riser, tmp_path, field, column, value, end_name, row):
    upgraded = upgrade_spec(single_riser, DetectedModelType.RISER)
    upgraded["riser"]["lines"][0][end_name][field] = value
    objects = generated_mapping(upgraded, tmp_path / "angle")["includes/20_generic_objects.yml"]
    assert objects["Lines"][0][CONNECTIONS][row][column] == value


def test_reordered_table_columns_extract_by_header(single_riser):
    props = single_riser["generic"]["lines"][0]["properties"]
    for key in (CONNECTIONS, SECTIONS):
        rows = props.pop(key)
        props[", ".join(reversed(key.split(", ")))] = [list(reversed(row)) for row in rows]
    upgraded = upgrade_spec(single_riser, DetectedModelType.RISER)
    line = upgraded["riser"]["lines"][0]
    assert [section["length"] for section in line["sections"]] == [120, 45]
    assert line["end_a"]["name"] == "Support"
    assert line["end_b"]["position"] == [150, 8, 0.2]


@pytest.mark.parametrize("connection", ["Fixed", "Free"])
def test_non_object_end_connections(single_riser, connection, tmp_path):
    single_riser["generic"]["lines"][0]["properties"][CONNECTIONS][1][0] = connection
    upgraded = upgrade_spec(single_riser, DetectedModelType.RISER)
    assert upgraded["riser"]["lines"][0]["end_b"]["type"] == connection.lower()
    assert generated_mapping(upgraded, tmp_path / "after") == generated_mapping(single_riser, tmp_path / "before")


@pytest.mark.parametrize("defect", ["multiple_lines", "multiple_vessels", "missing_sections",
                                  "missing_connections", "unknown_connection", "missing_dimension"])
def test_unsupported_riser_shapes_fail_without_mutation(single_riser, defect):
    generic = single_riser["generic"]
    props = generic["lines"][0]["properties"]
    if defect == "multiple_lines":
        generic["lines"].append(deepcopy(generic["lines"][0]))
    elif defect == "multiple_vessels":
        generic["vessels"].append({"name": "Other"})
    elif defect == "missing_sections":
        del props[SECTIONS]
    elif defect == "missing_connections":
        del props[CONNECTIONS]
    elif defect == "unknown_connection":
        props[CONNECTIONS][1][0] = "Unresolved"
    else:
        del generic["line_types"][0]["outer_diameter"]
    original = deepcopy(single_riser)
    with pytest.raises(ValueError):
        upgrade_spec(single_riser, DetectedModelType.RISER)
    assert single_riser == original


def test_native_scalar_properties_round_trip(single_riser, tmp_path):
    obj = single_riser["generic"]["line_types"][0]
    # Native spellings are the existing generic schema's public field mapping.
    native_fields = {
        "outer_diameter": "OD", "inner_diameter": "ID",
        "mass_per_length": "MassPerUnitLength", "bending_stiffness": "EI",
        "axial_stiffness": "EA",
    }
    for field, native in native_fields.items():
        obj["properties"][native] = obj.pop(field)
    upgraded = upgrade_spec(single_riser, DetectedModelType.RISER)
    assert upgraded["riser"]["line_types"][0]["outer_diameter"] == obj["properties"]["OD"]
    assert generated_mapping(upgraded, tmp_path / "after") == generated_mapping(single_riser, tmp_path / "before")


def test_typed_generic_fields_take_precedence(single_riser, tmp_path):
    obj = single_riser["generic"]["line_types"][0]
    # A deliberately conflicting synthetic value exercises existing precedence.
    obj["properties"]["OD"] = 0.4
    upgraded = upgrade_spec(single_riser, DetectedModelType.RISER)
    assert upgraded["riser"]["line_types"][0]["outer_diameter"] == obj["outer_diameter"]
    assert generated_mapping(upgraded, tmp_path / "after") == generated_mapping(single_riser, tmp_path / "before")


@pytest.mark.parametrize("defect", ["duplicate_table", "short_row", "unknown_line_type",
                                  "non_scalar_stiffness", "missing_vessel"])
def test_invalid_riser_data_is_rejected(single_riser, defect):
    generic = single_riser["generic"]
    props = generic["lines"][0]["properties"]
    if defect == "duplicate_table":
        props["LineType, Length, TargetSegmentLength"] = [row[:3] for row in props[SECTIONS]]
    elif defect == "short_row":
        props[SECTIONS][0] = ["Flexible Riser"]
    elif defect == "unknown_line_type":
        props[SECTIONS][0][0] = "Unresolved"
    elif defect == "non_scalar_stiffness":
        # Isotropic native lists [EI, ~] are converted (#3980); an anisotropic
        # pair has no representation in the riser schema.
        generic["line_types"][0]["bending_stiffness"] = [120, 200]
    else:
        del generic["vessels"]
    original = deepcopy(single_riser)
    with pytest.raises(ValueError):
        upgrade_spec(single_riser, DetectedModelType.RISER)
    assert single_riser == original


def test_unused_line_types_remain_in_fallback(single_riser, tmp_path):
    unused = {"name": "Unused", "category": "Chain", "properties": {"ChainBarDiameter": 0.05}}
    single_riser["generic"]["line_types"].append(unused)
    upgraded = upgrade_spec(single_riser, DetectedModelType.RISER)
    assert [obj["name"] for obj in upgraded["riser"]["line_types"]] == ["Flexible Riser"]
    assert upgraded["generic"]["line_types"][1] == unused
    assert generated_mapping(upgraded, tmp_path / "after") == generated_mapping(single_riser, tmp_path / "before")


def test_multiple_referenced_line_types_preserve_order(single_riser, tmp_path):
    other = deepcopy(single_riser["generic"]["line_types"][0])
    other["name"] = "Other Riser Type"
    other["outer_diameter"] = 0.4  # authored synthetic second diameter
    single_riser["generic"]["line_types"].append(other)
    rows = single_riser["generic"]["lines"][0]["properties"][SECTIONS]
    rows[1][0] = other["name"]
    upgraded = upgrade_spec(single_riser, DetectedModelType.RISER)
    assert [s["line_type"] for s in upgraded["riser"]["lines"][0]["sections"]] == [row[0] for row in rows]
    assert generated_mapping(upgraded, tmp_path / "after") == generated_mapping(single_riser, tmp_path / "before")


def test_typed_tensioners_are_rejected_on_fallback_route(single_riser, tmp_path):
    """Typed tensioners must not be dropped silently on the riser-plus-generic route.

    The fallback renders only the line and vessel templates and emits no
    tensioner links (#3976), so generation must refuse a typed tensioner.
    """
    upgraded = upgrade_spec(single_riser, DetectedModelType.RISER)
    line = upgraded["riser"]["lines"][0]
    line["end_a"]["type"] = "free"
    line["end_a"].pop("name", None)
    upgraded["riser"]["tensioners"] = [{
        "name": "Tensioner", "line": line["name"], "count": 4, "total_tension": 1000,
        "stiffness": 50, "radius": 3, "vessel_z": 20,
    }]
    original = deepcopy(upgraded)
    with pytest.raises(ValueError, match="tensioners"):
        generated_mapping(upgraded, tmp_path / "out")
    assert upgraded == original


@pytest.mark.parametrize("stiffness", [[120, None], [120, 120]])
def test_isotropic_native_stiffness_list_is_converted(single_riser, tmp_path, stiffness):
    """The [EI, ~] input formerly pinned as rejected now converts (#3980).

    Comparator: the authored EI of 120 kN.m2; the native list layout is
    written back unchanged and the upgrade is lossless.
    """
    single_riser["generic"]["line_types"][0]["bending_stiffness"] = stiffness
    upgraded = upgrade_spec(single_riser, DetectedModelType.RISER)
    assert upgraded["riser"]["line_types"][0]["bending_stiffness"] == 120
    after = generated_mapping(upgraded, tmp_path / "after")
    assert after == generated_mapping(single_riser, tmp_path / "before")
    (line_type,) = after["includes/20_generic_objects.yml"]["LineTypes"]
    assert line_type["EI"] == stiffness


@pytest.mark.parametrize("explicit_second", [False, True])
@pytest.mark.parametrize("source", ["typed", "properties"])
def test_typed_stiffness_edit_preserves_isotropy(
    single_riser, tmp_path, explicit_second, source
):
    """A synthetic EI edit updates both directions or retains inheritance."""
    native_type = single_riser["generic"]["line_types"][0]
    stiffness = [120, 120 if explicit_second else None]
    if source == "typed":
        native_type["bending_stiffness"] = stiffness
    else:
        native_type.pop("bending_stiffness")
        native_type["properties"]["EI"] = stiffness
    upgraded = upgrade_spec(single_riser, DetectedModelType.RISER)
    upgraded["riser"]["line_types"][0]["bending_stiffness"] = 150
    original = deepcopy(upgraded)
    reloaded = yaml.safe_load(yaml.safe_dump(upgraded))
    after = generated_mapping(reloaded, tmp_path / "edited")
    (line_type,) = after["includes/20_generic_objects.yml"]["LineTypes"]
    assert line_type["EI"] == [150, 150 if explicit_second else None]
    assert upgraded == original
    assert reloaded == original


def test_typed_buoys_are_rejected_on_fallback_route(single_riser, tmp_path):
    """Typed buoys must not be dropped silently on the riser-plus-generic route.

    The fallback renders only the line and vessel templates; a typed buoy
    (#3974) has no generic template there, so generation must refuse it.
    """
    upgraded = upgrade_spec(single_riser, DetectedModelType.RISER)
    upgraded["riser"]["buoys"] = [{
        "name": "SupportBuoy", "position": [0, 0, -100], "mass": 150,
        "moments_of_inertia": [1245.2, 1245.2, 1590.5], "volume": 400, "height": 6,
        "drag_area": [55.3, 55.3, 66.6], "drag_coefficient": [1.0, 1.0, 1.0],
        "added_mass_coefficient": [1.0, 1.0, 1.0],
    }]
    original = deepcopy(upgraded)
    with pytest.raises(ValueError, match="buoys"):
        generated_mapping(upgraded, tmp_path / "out")
    assert upgraded == original


@pytest.mark.parametrize("layout", ["original", "reordered", "short_row"])
def test_buoyancy_zone_reaches_fallback_yaml(single_riser, tmp_path, layout):
    """Split native rows while retaining their extra cells and column layout."""
    bare, buoyant = "Flexible Riser", "Synthetic Buoyant"
    extra_type = deepcopy(single_riser["generic"]["line_types"][0])
    extra_type["name"] = buoyant
    single_riser["generic"]["line_types"].append(extra_type)
    props = single_riser["generic"]["lines"][0]["properties"]
    key = SECTIONS
    if layout == "reordered":
        rows = props.pop(key)
        key = "LineType, NumberOfSegments, TargetSegmentLength, Length"
        props[key] = [[row[0], row[3], row[2], row[1]] for row in rows]
    elif layout == "short_row":
        props[key][1].pop()
    upgraded = upgrade_spec(single_riser, DetectedModelType.RISER)
    typed_type = deepcopy(upgraded["riser"]["line_types"][0])
    typed_type["name"] = buoyant
    upgraded["riser"]["line_types"].append(typed_type)
    upgraded["riser"]["lines"][0]["buoyancy_zone"] = {
        "start_arc_length": 30, "end_arc_length": 60, "line_type": buoyant,
    }
    original = deepcopy(upgraded)
    objects = generated_mapping(upgraded, tmp_path / "zone")["includes/20_generic_objects.yml"]
    expected = [
        [bare, 30, 2, 15], [buoyant, 30, 2, 15],
        [bare, 60, 2, 30], [bare, 45, 1.5, 30],
    ]
    if layout == "reordered":
        expected = [[row[0], row[3], row[2], row[1]] for row in expected]
    elif layout == "short_row":
        expected[-1].pop()
    line = objects["Lines"][0]
    assert line[key] == expected
    columns = key.split(", ")
    rows = line[key]
    assert sum(row[columns.index("Length")] for row in rows) == 165
    assert sum(row[columns.index("Length")] for row in rows
               if row[columns.index("LineType")] == buoyant) == 30
    assert line["UnmappedSetting"] == props["UnmappedSetting"]
    assert line[CONNECTIONS] == props[CONNECTIONS]
    assert upgraded == original


@pytest.mark.parametrize("units", [
    {"UnitsSystem": "US"}, {"UnitsSystem": "User", "LengthUnits": "ft"}, {"UnitsSystem": "User"},
])
def test_riser_requires_si_before_extraction_and_rendering(single_riser, tmp_path, units):
    upgraded = upgrade_spec(single_riser, DetectedModelType.RISER)
    single_riser["generic"]["general_properties"].update(units)
    with pytest.raises(ValueError, match="metres"):
        upgrade_spec(single_riser, DetectedModelType.RISER)
    upgraded["generic"]["general_properties"].update(units)
    with pytest.raises(ValueError, match="metres"):
        generated_mapping(upgraded, tmp_path / "plain")
    upgraded["riser"]["lines"][0]["buoyancy_zone"] = {
        "start_arc_length": 10, "end_arc_length": 20, "line_type": "Flexible Riser",
    }
    with pytest.raises(ValueError, match="metres"):
        generated_mapping(upgraded, tmp_path / "zone")


def test_zone_split_updates_section_count_and_rejects_indexed_overrides(single_riser, tmp_path):
    upgraded = upgrade_spec(single_riser, DetectedModelType.RISER)
    props = upgraded["generic"]["lines"][0]["properties"]
    props["NumberOfSections"] = 2
    props["ConnectionX[2]"] = 150
    upgraded["riser"]["lines"][0]["buoyancy_zone"] = {
        "start_arc_length": 10, "end_arc_length": 20, "line_type": "Flexible Riser",
    }
    objects = generated_mapping(upgraded, tmp_path / "split")["includes/20_generic_objects.yml"]
    assert objects["Lines"][0]["NumberOfSections"] == 4
    assert objects["Lines"][0]["ConnectionX[2]"] == 150
    props["Length[2]"] = 45
    with pytest.raises(ValueError, match=r"Length\[2\]"):
        generated_mapping(upgraded, tmp_path / "indexed")


@pytest.mark.parametrize(("table", "rows"), [
    ("ExpansionFactor, ClashCheck", [[1.0, "Yes"], [1.1, "No"]]),
    ("ReactsToWake, WakeModel", [["Yes", "Huse"], ["No", None]]),
])
def test_zone_split_rejects_separate_section_table(single_riser, tmp_path, table, rows):
    upgraded = upgrade_spec(single_riser, DetectedModelType.RISER)
    props = upgraded["generic"]["lines"][0]["properties"]
    props[table] = rows
    upgraded["riser"]["lines"][0]["buoyancy_zone"] = {
        "start_arc_length": 10, "end_arc_length": 20, "line_type": "Flexible Riser",
    }
    with pytest.raises(ValueError, match=table):
        generated_mapping(upgraded, tmp_path / "table")
    del props[table]
    props["ExpansionFactor[2]"] = 1.2
    with pytest.raises(ValueError, match="ExpansionFactor"):
        generated_mapping(upgraded, tmp_path / "override")


@pytest.mark.parametrize("override", ["ConnectionReleaseStage[2]", "ConnectionPayoutRate[2]"])
def test_zone_split_preserves_independent_end_override(single_riser, tmp_path, override):
    props = single_riser["generic"]["lines"][0]["properties"]
    props[CONNECTIONS.replace(", ConnectionReleaseStage", "")] = [
        row[:7] + row[8:] for row in props.pop(CONNECTIONS)
    ]
    props[override] = 3
    upgraded = upgrade_spec(single_riser, DetectedModelType.RISER)
    upgraded["riser"]["lines"][0]["buoyancy_zone"] = {
        "start_arc_length": 10, "end_arc_length": 20, "line_type": "Flexible Riser",
    }
    objects = generated_mapping(upgraded, tmp_path / "split")["includes/20_generic_objects.yml"]
    line = objects["Lines"][0]
    assert len(line[SECTIONS]) == 4
    assert line[override] == 3



@pytest.mark.parametrize("edit", ["radius", "stiffness", "contents", "diameter", "heading", "torsion"])
def test_riser_edit_reaches_native_object(single_riser, tmp_path, edit):
    """Check one edit at a time against the authored native layout."""
    stiffness = "ConnectionxBendingStiffness, ConnectionyBendingStiffness"
    generic = single_riser["generic"]
    generic["line_types"][0]["properties"].update(
        MinRadius=[2, None], NormalDragLiftDiameter=0.3, AxialDragLiftDiameter=0.3)
    generic["lines"][0]["properties"].update({
        stiffness: [[0, None], [0, None]], "IncludeTorsion": "No",
        "ContentsMethod": "Uniform", "ContentsPressure": 0,
    })
    spec = upgrade_spec(single_riser, DetectedModelType.RISER)
    riser = spec["riser"]
    pipe, line = riser["line_types"][0], riser["lines"][0]
    if edit == "radius":
        pipe["min_bend_radius"] = 5
    elif edit == "stiffness":
        line["end_a"]["bending_stiffness"] = 1000
    elif edit == "contents":
        line["contents"] = {"density": 1.2, "pressure": 5000}
    elif edit == "diameter":
        pipe["drag_diameter"] = 0.45
    elif edit == "heading":
        riser["vessel"]["orientation"] = [0, 0, 90]
    else:
        line["include_torsion"] = True

    native = generated_mapping(spec, tmp_path / "model")["includes/20_generic_objects.yml"]
    lt, line = native["LineTypes"][0], native["Lines"][0]
    assert lt["MinRadius"] == [5 if edit == "radius" else 2, None]
    # 0.1 rad = 5.72957795 degrees. The native spring is per degree.
    assert line[stiffness][0][0] * 5.72957795 == pytest.approx(100 if edit == "stiffness" else 0)
    # 1000 kN.m/rad x pi/180 = 17.453293 kN.m/degree.
    assert line[stiffness][0][0] == pytest.approx(17.453293 if edit == "stiffness" else 0)
    assert line[stiffness][0][1] is None and line[stiffness][1] == [0, None]
    assert line["ContentsDensity"] == (1.2 if edit == "contents" else 0.8)
    assert line["ContentsPressure"] == (5000 if edit == "contents" else 0)
    assert lt["NormalDragLiftDiameter"] == lt["AxialDragLiftDiameter"] == (
        0.45 if edit == "diameter" else 0.3)
    assert native["Vessels"][0]["InitialHeading"] == (90 if edit == "heading" else 25)
    assert line["IncludeTorsion"] == ("Yes" if edit == "torsion" else "No")


def test_named_end_spring_emits_its_table(single_riser, tmp_path):
    """A named end spring is defined in the same generated model."""
    stiffness = "ConnectionxBendingStiffness, ConnectionyBendingStiffness"
    single_riser["generic"]["lines"][0]["properties"][stiffness] = [[0, None], [0, None]]
    spec = upgrade_spec(single_riser, DetectedModelType.RISER)
    spec["riser"]["end_stiffness_tables"] = [{"name": "springA", "angle": [0, 10], "moment": [0, 90]}]
    spec["riser"]["lines"][0]["end_a"]["bending_stiffness_table"] = "springA"
    native = generated_mapping(spec, tmp_path / "model")["includes/20_generic_objects.yml"]
    assert native["Lines"][0][stiffness] == [["springA", None], [0, None]]
    assert native["VariableData"]["Bendingconnectionstiffness"] == [
        {"Name": "springA", "IndependentValue, DependentValue": [[0, 0], [10, 90]]}]
    assert list(native).index("VariableData") < list(native).index("Lines")


def campaign_run(spec, sweeps=None, **axes):
    """The one generated spec of a campaign with single-value axes."""
    from digitalmodel.solvers.orcaflex.modular_generator.schema.campaign import CampaignSpec

    campaign = CampaignSpec(base=ProjectInputSpec(**spec), campaign={
        "sweeps": [{"parameter": path, "values": [value], "alias": f"s{i}"}
                   for i, (path, value) in enumerate((sweeps or {}).items())], **axes},
        output_naming="{base_name}_" + "_".join(f"{{s{i}}}" for i in range(len(sweeps or {}))))
    (_, run), = campaign.generate_run_specs()
    return run.model_dump(exclude_unset=True)


def test_time_step_sweep_keeps_omitted_north(single_riser, tmp_path):
    """An omitted North stays omitted, so 90 degrees is written unchanged."""
    spec = upgrade_spec(single_riser, DetectedModelType.RISER)
    spec["environment"].update(waves={"trains": [{"direction": 90}]},
                               current={"direction": 90}, wind={"direction": 90})
    assert "simulation" not in spec
    run = campaign_run(spec, {"simulation.time_step": 0.2})
    assert run["simulation"] == {"time_step": 0.2}
    env = generated_mapping(run, tmp_path / "model")["includes/03_environment.yml"]["Environment"]
    assert env["WaveTrains"][0]["WaveDirection"] == 90
    assert env["RefCurrentDirection"] == env["WindDirection"] == 90


@pytest.mark.parametrize("field, value, kept, native_kept", [
    ("density", 1.2, "ContentsPressure", 3000),
    ("pressure", 5000, "ContentsDensity", 0.8),
])
def test_contents_sweep_keeps_other_native_property(single_riser, tmp_path, field, value, kept, native_kept):
    """A single-field contents sweep leaves the other native value alone."""
    single_riser["generic"]["lines"][0]["properties"].update(
        ContentsMethod="Uniform", ContentsPressure=3000)
    spec = upgrade_spec(single_riser, DetectedModelType.RISER)
    run = campaign_run(spec, {f"riser.lines.0.contents.{field}": value})
    assert run["riser"]["lines"][0]["contents"] == {field: value}
    line = generated_mapping(run, tmp_path / "model")["includes/20_generic_objects.yml"]["Lines"][0]
    edited = "ContentsDensity" if field == "density" else "ContentsPressure"
    assert (line[edited], line[kept]) == (value, native_kept)


@pytest.mark.parametrize("value", [float("nan"), True, np.bool_(True), None, "fast", 0.2j,
                                   np.timedelta64(1, "s")])
def test_time_step_sweep_refuses_invalid_value(single_riser, value):
    spec = upgrade_spec(single_riser, DetectedModelType.RISER)
    with pytest.raises(ValueError, match="simulation.time_step"):
        campaign_run(spec, {"simulation.time_step": value})


def test_time_step_sweep_takes_numpy_integer(single_riser):
    spec = upgrade_spec(single_riser, DetectedModelType.RISER)
    assert campaign_run(spec, {"simulation.time_step": np.int32(1)})["simulation"] == {"time_step": 1}


def test_authored_spec_save_and_reload_keeps_native_values(single_riser, tmp_path):
    """Saving an authored spec writes no unset default, so a reload generates the same model."""
    from digitalmodel.solvers.orcaflex.inverse_resolver import resolve
    from digitalmodel.solvers.orcaflex.spec_author import AuthoredSpec

    single_riser["generic"]["lines"][0]["properties"].update(
        ContentsMethod="Uniform", ContentsPressure=3000, IncludeTorsion="Yes")
    partial = upgrade_spec(single_riser, DetectedModelType.RISER)
    partial["environment"].update(waves={"trains": [{"direction": 90}]},
                                  current={"direction": 90}, wind={"direction": 90})
    spec, ledger = resolve("riser_static", {"partial_spec": partial})
    saved = AuthoredSpec(spec=spec, ledger=ledger, intent=None).to_spec_yaml(tmp_path / "spec.yml")
    reloaded = yaml.safe_load(saved.read_text(encoding="utf-8"))
    assert "north_direction" not in reloaded.get("simulation", {})

    def native(data, out):
        model = generated_mapping(data, tmp_path / out)
        env = model["includes/03_environment.yml"]["Environment"]
        objects = model["includes/20_generic_objects.yml"]
        line = objects["Lines"][0]
        return (env["WaveTrains"][0]["WaveDirection"], env["RefCurrentDirection"],
                env["WindDirection"], line["ContentsPressure"], line["ContentsDensity"],
                objects["Vessels"][0]["InitialHeading"], line["IncludeTorsion"])

    direct = native(spec.model_dump(exclude_unset=True), "direct")
    assert direct == (90, 90, 90, 3000, 0.8, 25, "Yes")
    assert native(reloaded, "reloaded") == direct


def _uniform_contents_spec(single_riser):
    single_riser["generic"]["lines"][0]["properties"].update(
        ContentsMethod="Uniform", ContentsPressure=3000)
    return upgrade_spec(single_riser, DetectedModelType.RISER)


@pytest.mark.parametrize("field", ["density", "pressure"])
@pytest.mark.parametrize("value", [False, True, np.bool_(False), float("nan"), float("inf"), None,
                                   "3000", "", 1j, np.timedelta64(1, "s"),
                                   np.datetime64("2026-01-01"), -1])
def test_contents_edit_refuses_non_measurement(single_riser, tmp_path, field, value):
    """A boolean or nonfinite contents edit is refused, not written as 0 or 1."""
    spec = _uniform_contents_spec(single_riser)
    spec["riser"]["lines"][0]["contents"] = {field: value}
    with pytest.raises(ValueError, match=f"contents.{field}"):
        generated_mapping(spec, tmp_path / "model")


@pytest.mark.parametrize("field, value, native", [
    ("density", np.int32(2), "ContentsDensity"),
    ("pressure", np.float32(5000), "ContentsPressure"),
    ("pressure", 0, "ContentsPressure"),
])
def test_contents_edit_takes_numpy_number(single_riser, tmp_path, field, value, native):
    spec = _uniform_contents_spec(single_riser)
    spec["riser"]["lines"][0]["contents"] = {field: value}
    line = generated_mapping(spec, tmp_path / "model")["includes/20_generic_objects.yml"]["Lines"][0]
    assert line[native] == float(value)


def test_authored_null_restores_drag_defaults_after_reload(single_riser, tmp_path):
    """Explicit null selects the OD for both diameters, even after saving."""
    from digitalmodel.solvers.orcaflex.inverse_resolver import resolve
    from digitalmodel.solvers.orcaflex.spec_author import AuthoredSpec

    single_riser["generic"]["line_types"][0]["properties"].update(
        NormalDragLiftDiameter=0.45, AxialDragLiftDiameter=0.45, MinRadius=[5, None])
    partial = upgrade_spec(single_riser, DetectedModelType.RISER)
    partial["riser"]["line_types"][0]["drag_diameter"] = None
    spec, ledger = resolve("riser_static", {"partial_spec": partial})
    saved = AuthoredSpec(spec=spec, ledger=ledger, intent=None).to_spec_yaml(tmp_path / "spec.yml")
    reloaded = yaml.safe_load(saved.read_text(encoding="utf-8"))
    for name, data in (("direct", spec.model_dump(exclude_unset=True)), ("reload", reloaded)):
        native = generated_mapping(data, tmp_path / name)["includes/20_generic_objects.yml"]
        pipe = native["LineTypes"][0]
        assert pipe["NormalDragLiftDiameter"] is pipe["AxialDragLiftDiameter"] is None
        assert pipe["OD"] * 100 == 30  # normal projected area over 100 m, m²
        assert pipe["MinRadius"] == [5, None]  # omitted edit retains native limit


@pytest.mark.parametrize("field", ["min_bend_radius", "drag_diameter", "orientation", "bending_stiffness"])
@pytest.mark.parametrize("value", [
    True, False, np.bool_(True), np.ma.masked, np.nan, -np.inf, "5", "invalid", 1j,
    np.timedelta64(1, "s"), np.datetime64("2026-01-01"), datetime(2026, 1, 1), timedelta(1),
], ids=repr)
def test_riser_measurements_refuse_coercion(single_riser, field, value):
    """Apply one typed edit. Validation must fail before native values can change."""
    generic = single_riser["generic"]
    generic["line_types"][0]["properties"].update(
        MinRadius=[5, None], NormalDragLiftDiameter=0.45, AxialDragLiftDiameter=0.45)
    generic["lines"][0]["properties"]["ConnectionxBendingStiffness, ConnectionyBendingStiffness"] = [
        [42, None], [0, None]]
    spec = upgrade_spec(single_riser, DetectedModelType.RISER)
    riser = spec["riser"]
    if field == "orientation":
        riser["vessel"][field] = [0, 0, value]
    elif field == "bending_stiffness":
        riser["lines"][0]["end_a"][field] = value
    else:
        riser["line_types"][0][field] = value
    with pytest.raises(ValueError, match=field):
        ProjectInputSpec(**spec)


def test_riser_integer_edits_and_fixed_end(single_riser, tmp_path):
    stiffness = "ConnectionxBendingStiffness, ConnectionyBendingStiffness"
    single_riser["generic"]["lines"][0]["properties"][stiffness] = [[42, None], [0, None]]
    spec = upgrade_spec(single_riser, DetectedModelType.RISER)
    riser = spec["riser"]
    riser["line_types"][0].update(min_bend_radius=np.int32(5), drag_diameter=np.float64(0.45))
    riser["vessel"]["orientation"] = np.array([0, 0, -25], dtype=np.int32)
    riser["lines"][0]["end_a"]["bending_stiffness"] = np.int32(0)
    riser["lines"][0]["end_b"]["bending_stiffness"] = np.inf
    native = generated_mapping(spec, tmp_path / "model")["includes/20_generic_objects.yml"]
    pipe = native["LineTypes"][0]
    assert pipe["MinRadius"] == [5, None]
    assert pipe["NormalDragLiftDiameter"] == pipe["AxialDragLiftDiameter"] == 0.45
    assert native["Vessels"][0]["InitialHeading"] == -25
    assert native["Lines"][0][stiffness] == [[0, None], ["Infinity", None]]
