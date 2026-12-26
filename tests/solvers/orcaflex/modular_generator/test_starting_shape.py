"""AQG r0 G0.6 offline checks of SI node coordinates (#2514)."""

from copy import deepcopy
from datetime import date, time
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.solvers.orcaflex.modular_generator import (
    ModelValidationError,
    ModularModelGenerator,
)
from digitalmodel.solvers.orcaflex.modular_generator.post_validator import PostGenerationValidator
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec
from digitalmodel.solvers.orcaflex.modular_generator.starting_shape import (
    StartingShapeNotCertified,
    check_starting_shape,
)
from scripts.semantic_validate import load_modular

NODES = "StartingShapeX, StartingShapeY, StartingShapeZ"
SECTIONS = "LineType, Length, NumberOfSegments"
ENDS = "Connection, ConnectionX, ConnectionY, ConnectionZ"


@pytest.fixture
def line():
    # Two 2 m segments followed by one 3 m segment. Arc 7 m, chord 5 m.
    return {
        "Name": "Elbow", "StaticsStep1": "User specified",
        ENDS: [["Fixed", 0, 0, 0], ["Fixed", 4, 0, -3]],
        "NumberOfSections": 2,
        SECTIONS: [["A", 4, 2], ["B", 3, 1]],
        NODES: [[0, 0, 0], [2, 0, 0], [4, 0, 0], [4, 0, -3]],
    }


def test_d04_export_matches_its_own_sections_and_fixed_ends():
    case = (Path(__file__).resolve().parents[4]
            / "docs/domains/orcaflex/library/model_library/d04_j_tube_pull_in/modular")
    lines = load_modular(case)["Lines"]
    tower, = [item for item in lines if item["StaticsStep1"] == "User specified"]
    assert tower["Name"] == "Tower"
    assert tower["LineType, Length, TargetSegmentLength"] == [["Tower LineType", 65, 5]]
    check_starting_shape(tower)


def test_valid_multisection_shape_and_scalar_ends(line):
    check_starting_shape(line)
    scalar = {k: v for k, v in line.items() if k != ENDS}
    scalar.update(EndAConnection="Fixed", EndAX=0, EndAY=0, EndAZ=0,
                  EndBConnection="Free", EndBX=4, EndBY=0, EndBZ=-3)
    check_starting_shape(scalar)


def test_both_endpoints_use_euclidean_distance_in_metres(line):
    for row in line[ENDS]:
        row[2] = 0.01
    check_starting_shape(line)
    line[ENDS][1][1] += 0.001
    with pytest.raises(ValueError, match="EndB endpoint"):
        check_starting_shape(line)


@pytest.mark.parametrize("length", [0.999, 1.001])
def test_length_boundary_is_inclusive(length):
    check_starting_shape({
        SECTIONS: [["A", 1, 1]],
        ENDS: [["Fixed", 0, 0, 0], ["Fixed", length, 0, 0]],
        NODES: [[0, 0, 0], [length, 0, 0]],
    })


@pytest.mark.parametrize("change,reason", [
    ({NODES: []}, "finite starting shape"),
    ({NODES: [[0, 0, 0], [4, 0, 0], [4, 0, -3]]}, "nodes"),
    ({"NumberOfSections": 1}, "section count"),
    ({SECTIONS: [["A", 4, 2], ["B", 4, 1]]}, "arc length"),
    ({SECTIONS: [["A", 3, 2], ["B", 4, 1]]}, "segment size"),
    ({SECTIONS: [["A", 4, True], ["B", 3, 1]]}, "NumberOfSegments"),
    ({ENDS: [[None, 0, 0, 0], ["Fixed", 4, 0, -3]]}, "non-empty name"),
    ({ENDS: [["Fixed", 0, 0, 0]]}, "two connection rows"),
])
def test_incomplete_or_mismatched_shapes(line, change, reason):
    with pytest.raises(ValueError, match=reason):
        check_starting_shape({**line, **change})


@pytest.mark.parametrize("value", [False, None, float("inf"), float("nan")])
def test_nonfinite_or_missing_coordinate(line, value):
    line[NODES][1][0] = value
    with pytest.raises(ValueError, match="finite starting shape"):
        check_starting_shape(line)


def test_swapped_table_same_ends_and_total_length_and_missing_table(line):
    other = deepcopy(line)
    other["Name"] = "Other"
    other[SECTIONS] = [["A", 4, 1], ["B", 3, 2]]
    other[NODES] = [[0, 0, 0], [4, 0, 0], [4, 0, -1.5], [4, 0, -3]]
    check_starting_shape(other)
    missing = {k: v for k, v in line.items() if k != NODES}
    other[NODES] = line[NODES]
    findings = PostGenerationValidator().validate_data({
        "first.yml": {"General": {"UnitsSystem": "SI"}, "Lines": [missing]},
        "second.yml": {"Lines": {"Other": other}},
    })
    errors = {f.object_name: f for f in findings if f.category == "starting_shape"}
    assert set(errors) == {"Elbow", "Other"}
    assert "missing" in errors["Elbow"].message
    assert "segment size" in errors["Other"].message
    assert errors["Other"].file == "second.yml"


@pytest.mark.parametrize("method", ["generate", "generate_with_overrides"])
def test_invalid_generic_shape_stops_publication(line, tmp_path, method):
    spec = ProjectInputSpec(
        metadata=dict(name="shape", description="shape", structure="generic",
                      operation="generic", project="test"),
        environment=dict(water=dict(depth=100), seabed=dict(stiffness=dict(normal=100, shear=100))),
        generic={"line_types": [{"name": "A"}, {"name": "B"}],
                 "lines": [{"name": "Elbow", "properties": line}]},
    )
    generator = ModularModelGenerator.from_spec(spec)
    getattr(generator, method)(tmp_path / "valid")
    spec.generic.lines[0].properties[NODES][1][0] = 1
    with pytest.raises(ModelValidationError, match="segment size"):
        getattr(generator, method)(tmp_path / "invalid")
    assert not (tmp_path / "invalid/master.yml").exists()


def test_generated_wire_without_node_data_uses_solver_start(golden_output):
    wire, = [line for line in golden_output["07_lines.yml"]["Lines"]
             if line["Name"] == "Winch wire"]
    assert wire["StaticsStep1"] == "Catenary"
    assert wire["LineType, Length, TargetSegmentLength"] == [["Winch wire_LT", 165, 5]]


@pytest.mark.parametrize("length", [0.998999, 1.001001])
def test_just_outside_arc_length_limit_is_refused(length):
    with pytest.raises(ValueError, match="arc length"):
        check_starting_shape({
            SECTIONS: [["A", 1, 1]],
            ENDS: [["Fixed", 0, 0, 0], ["Fixed", length, 0, 0]],
            NODES: [[0, 0, 0], [length, 0, 0]],
        })


def test_no_implicit_metres_or_relative_vertical_coordinate(line):
    issues = PostGenerationValidator().validate_data({"input.yml": {"Lines": [line]}})
    assert any(f.category == "starting_shape" and "SI" in f.message for f in issues)
    relative = {k: v for k, v in line.items() if k != ENDS}
    relative[ENDS + ", ConnectionzRelativeTo"] = [
        [*line[ENDS][0], "End A"], line[ENDS][1],
    ]
    with pytest.raises(ValueError, match="global connection"):
        check_starting_shape(relative)


def test_parallel_arrays_and_translated_threshold():
    # At 10^6 m the roundoff in the difference exceeds an ulp of the chord.
    line = {
        "StaticsStep1": "User specified",
        "LineType": ["A"], "Length": [0.4], "TargetSegmentLength": [0.4],
        "StartingShapeX": [1e6, 1e6 + 0.4004],
        "StartingShapeY": [0, 0], "StartingShapeZ": [0, 0],
        ENDS: [["Fixed", 1e6, 0, 0], ["Fixed", 1e6 + 0.4, 0, 0]],
    }
    check_starting_shape(line)
    line["StartingShapeX"][1] += 1e-6
    with pytest.raises(ValueError, match="arc length"):
        check_starting_shape(line)


# --- #6614: attached ends follow the shared screen (NOT_EVALUATED) --------

ATTACHED = [["Vessel1", 50, 0, -10, "End B"], ["Anchored", 9, 9, 3, "~"]]


def test_attached_ends_are_not_evaluated_but_the_shape_still_is(line):
    attached = {k: v for k, v in line.items() if k != ENDS}
    attached[ENDS + ", ConnectionzRelativeTo"] = ATTACHED
    check_starting_shape(attached)
    attached[SECTIONS] = [["A", 4, 2], ["B", 4, 1]]
    with pytest.raises(ValueError, match="arc length"):
        check_starting_shape(attached)


def test_fixed_end_is_still_checked_beside_an_attached_end(line):
    line[ENDS][1][0] = "Vessel1"
    line[ENDS][1][1] = 99
    check_starting_shape(line)
    line[ENDS][0][1] = 0.02
    with pytest.raises(ValueError, match="EndA endpoint FAIL"):
        check_starting_shape(line)


def test_attached_scalar_end(line):
    scalar = {k: v for k, v in line.items() if k != ENDS}
    scalar.update(EndAConnection="Fixed", EndAX=0, EndAY=0, EndAZ=0,
                  EndBConnection="Sling#1", EndBX=0, EndBY=0, EndBZ=0,
                  EndBzRelativeTo="End A")
    check_starting_shape(scalar)


@pytest.mark.parametrize("target", [
    None, "", "  ", "~", True, float("nan"), np.int32(1), 3.0,
])
def test_malformed_connection_target_is_refused(line, target):
    line[ENDS][1][0] = target
    with pytest.raises(ValueError, match="connection"):
        check_starting_shape(line)


@pytest.mark.parametrize("value", [
    float("nan"), np.float64("nan"), float("inf"), None, "~", "abc", True,
    10**400, np.int64(10), date(2026, 12, 24), time(12, 0),
], ids=["nan", "np-nan", "inf", "null", "tilde", "text", "bool", "int-overflow",
        "np-int64", "date", "time"])
@pytest.mark.parametrize("target", ["Vessel1", "Anchored"])
@pytest.mark.parametrize("axis", [1, 2, 3])
def test_attached_end_needs_finite_connection_xyz(line, target, axis, value):
    # #6621 follow-up: the screen skips attached ends, so their XYZ is checked
    # here, as for Fixed ends. NumPy integers are refused on both end types
    # because the shared _finite accepts only Python int and float.
    line[ENDS][1][0] = target
    line[ENDS][1][axis] = value
    with pytest.raises(ValueError, match="connection XYZ must be finite"):
        check_starting_shape(line)


def test_numpy_integer_xyz_is_refused_on_a_fixed_end_too(line):
    line[ENDS][1][1] = np.int64(4)
    with pytest.raises(ValueError, match="connection XYZ must be finite"):
        check_starting_shape(line)


def test_attached_end_with_finite_xyz_still_passes(line):
    line[ENDS][1][0] = "Vessel1"
    line[ENDS][1][1:] = [np.float64(99.5), -0.0, 10**3]
    check_starting_shape(line)


def test_attached_scalar_end_with_missing_xyz_key_is_refused(line):
    scalar = {k: v for k, v in line.items() if k != ENDS}
    scalar.update(EndAConnection="Fixed", EndAX=0, EndAY=0, EndAZ=0,
                  EndBConnection="Vessel1", EndBX=0, EndBY=0)
    with pytest.raises(ValueError, match="connection XYZ must be finite"):
        check_starting_shape(scalar)


@pytest.mark.parametrize("value", [".nan", "abc", "~"])
def test_attached_nan_coordinate_blocks_publication(tmp_path, value):
    includes = tmp_path / "includes"
    includes.mkdir()
    (includes / "lines.yml").write_text(
        "Lines:\n"
        "  - Name: Elbow\n"
        "    StaticsStep1: User specified\n"
        f"    {ENDS}:\n"
        "      - [Fixed, 0, 0, 0]\n"
        f"      - [Vessel1, {value}, 0, -3]\n"
        "    NumberOfSections: 2\n"
        f"    {SECTIONS}:\n"
        "      - [A, 4, 2]\n"
        "      - [B, 3, 1]\n"
        f"    {NODES}:\n"
        "      - [0, 0, 0]\n      - [2, 0, 0]\n      - [4, 0, 0]\n      - [4, 0, -3]\n",
        encoding="utf-8")
    (includes / "general.yml").write_text(
        "General:\n  UnitsSystem: SI\n", encoding="utf-8")
    (includes / "vessels.yml").write_text(
        "Vessels:\n  - Name: Vessel1\n", encoding="utf-8")
    findings = [f for f in PostGenerationValidator().validate_directory(includes)
                if f.category == "starting_shape"]
    assert [f.object_name for f in findings] == ["Elbow"]
    assert "connection XYZ must be finite" in findings[0].message


def test_plet_to_plem_attached_lines_reach_the_geometry_checks(tmp_path):
    spec_path = (Path(__file__).resolve().parents[4]
                 / "docs/domains/orcaflex/jumper/plet_to_plem/spec.yml")
    spec = ProjectInputSpec(**yaml.safe_load(spec_path.read_text(encoding="utf-8")))
    ModularModelGenerator.from_spec(spec).generate(
        tmp_path, allow_validation_errors=True)
    findings = [f for f in PostGenerationValidator().validate_directory(tmp_path / "includes")
                if f.category == "starting_shape"]
    # No line is refused for an attached end any more, and no generated
    # attached row carries a non-finite connection XYZ. Ten of the eleven
    # User specified lines still fail the 0.1 % arc-length screen (polyline
    # from +0.12 % to +572 % of the section sum, Connector1-2 at -0.64 %);
    # JumperLine passes at -0.007 %. The model stays unpublished until the
    # spec or an allowance is decided.
    assert {f.object_name for f in findings} == {
        "Cranewire#1", "Cranewire#2", "Connector1", "Connector2",
        *(f"Sling#{i}" for i in range(1, 7)),
    }
    assert all("arc length FAIL" in f.message for f in findings)


def _elbow_spec(line):
    return ProjectInputSpec(
        metadata=dict(name="shape", description="shape", structure="generic",
                      operation="generic", project="test"),
        environment=dict(water=dict(depth=100), seabed=dict(stiffness=dict(normal=100, shear=100))),
        generic={"line_types": [{"name": "A"}, {"name": "B"}],
                 "lines": [{"name": "Elbow", "properties": line}]},
    )


def test_named_starting_guess_is_reported_but_publishes(line, tmp_path, caplog):
    # A shape copied from a native model is a statics starting guess (#6574).
    line[NODES][1][0] = 1
    generator = ModularModelGenerator.from_spec(_elbow_spec(line))
    with pytest.raises(ModelValidationError, match="segment size"):
        generator.generate(tmp_path / "gated")
    generator.generate(tmp_path / "guess", starting_guess_lines={"Elbow"})
    assert (tmp_path / "guess/master.yml").exists()
    assert "Line 'Elbow': segment size FAIL" in caplog.text
    # Naming a different line leaves this one gated.
    with pytest.raises(ModelValidationError, match="segment size"):
        generator.generate(tmp_path / "other", starting_guess_lines=["Other"])


@pytest.mark.parametrize("names", ["Elbow", None, [1], [None], [b"Elbow"], [True]])
def test_starting_guess_lines_must_be_line_names(line, tmp_path, names):
    generator = ModularModelGenerator.from_spec(_elbow_spec(line))
    with pytest.raises(TypeError, match="starting_guess_lines must be"):
        generator.generate(tmp_path / "out", starting_guess_lines=names)
    assert not (tmp_path / "out").exists()


# After-merge read of #6616: naming a starting guess downgrades only the
# geometry screen. A NaN or missing node gives native statics no position to
# start from, so data errors still block a named line.
@pytest.mark.parametrize("change,reason", [
    ({NODES: [[0, 0, 0], [float("nan"), 0, 0], [4, 0, 0], [4, 0, -3]]},
     "finite starting shape"),
    ({NODES: [[0, 0, 0], [float("inf"), 0, 0], [4, 0, 0], [4, 0, -3]]},
     "finite starting shape"),
    ({NODES: [[0, 0, 0], [None, 0, 0], [4, 0, 0], [4, 0, -3]]}, "finite starting shape"),
    ({NODES: None}, "missing user-specified starting shape table"),
    ({"NumberOfSections": 3}, "section count"),
    ({SECTIONS: [["A", 4, 2], ["B", float("nan"), 1]]}, "positive finite section lengths"),
    ({SECTIONS: [["A", 4, 2], ["B", 0, 1]]}, "positive finite section lengths"),
])
def test_named_starting_guess_keeps_data_errors_blocking(line, tmp_path, change, reason):
    line.update(change)
    if line[NODES] is None:
        del line[NODES]
    generator = ModularModelGenerator.from_spec(_elbow_spec(line))
    with pytest.raises(ModelValidationError, match=reason):
        generator.generate(tmp_path / "out", starting_guess_lines=["Elbow"])
    assert not (tmp_path / "out").exists()


def test_named_starting_guess_numpy_integer_node_is_data_not_geometry(line):
    # _finite accepts only built-in int and float (and float subclasses).
    # A NumPy integer node is refused as data, never downgraded as geometry.
    line[NODES][1][0] = np.int64(2)
    with pytest.raises(ValueError, match="finite starting shape") as caught:
        check_starting_shape(line)
    assert type(caught.value) is ValueError
    line[NODES][1][0] = np.float64(1)  # float subclass: a geometry finding
    with pytest.raises(StartingShapeNotCertified, match="segment size FAIL"):
        check_starting_shape(line)


@pytest.mark.parametrize("change,reason", [
    ({SECTIONS: [["A", 4, 2], ["B", 4, 1]]}, "arc length FAIL"),
    ({NODES: [[0, 0, 0], [4, 0, 0], [4, 0, -3]]}, "nodes disagree"),
    ({ENDS: [["Fixed", 0, 0, 0], ["Fixed", 4, 0.5, -3]]}, "EndB endpoint FAIL"),
])
def test_geometry_findings_are_certification_only(line, change, reason):
    line.update(change)
    with pytest.raises(StartingShapeNotCertified, match=reason):
        check_starting_shape(line)


def test_seabed_relative_fixed_end_is_certification_only(line):
    del line[ENDS]
    line[ENDS + ", ConnectionzRelativeTo"] = [
        ["Fixed", 0, 0, 0, None], ["Fixed", 4, 0, -3, "Seabed"]]
    with pytest.raises(StartingShapeNotCertified, match="global connection position"):
        check_starting_shape(line)


@pytest.mark.parametrize("change", [
    {ENDS: [["Fixed", 0, 0, 0], ["Fixed", float("nan"), 0, -3]]},
    {NODES: [[0, 0, 0], [-1.7e308, 0, 0], [1.7e308, 0, 0], [4, 0, -3]]},
])
def test_nonfinite_fixed_end_or_overflow_is_a_data_error(line, change):
    line.update(change)
    with pytest.raises(ValueError) as caught:
        check_starting_shape(line)
    assert not isinstance(caught.value, StartingShapeNotCertified)


def _write_attached_line(includes, value, units="SI"):
    includes.mkdir()
    (includes / "lines.yml").write_text(
        "Lines:\n"
        "  - Name: Elbow\n"
        "    StaticsStep1: User specified\n"
        f"    {ENDS}:\n"
        "      - [Fixed, 0, 0, 0]\n"
        f"      - [Vessel1, {value}, 0, -3]\n"
        "    NumberOfSections: 2\n"
        f"    {SECTIONS}:\n"
        "      - [A, 4, 2]\n"
        "      - [B, 3, 1]\n"
        f"    {NODES}:\n"
        "      - [0, 0, 0]\n      - [2, 0, 0]\n      - [4, 0, 0]\n      - [4, 0, -3]\n",
        encoding="utf-8")
    (includes / "general.yml").write_text(
        f"General:\n  UnitsSystem: {units}\n", encoding="utf-8")
    (includes / "vessels.yml").write_text(
        "Vessels:\n  - Name: Vessel1\n", encoding="utf-8")


@pytest.mark.parametrize("value,units,reason", [
    (".nan", "SI", "connection XYZ must be finite"),
    ("abc", "SI", "connection XYZ must be finite"),
    ("~", "SI", "connection XYZ must be finite"),
    ("0", "US", "SI length units not established"),
])
def test_named_attached_end_data_errors_still_block(line, tmp_path, value, units, reason):
    includes = tmp_path / "includes"
    _write_attached_line(includes, value, units)
    generator = ModularModelGenerator.from_spec(_elbow_spec(line))
    with pytest.raises(ModelValidationError, match=reason):
        generator._run_post_validation(includes, starting_guess_lines=frozenset({"Elbow"}))


# Second read of #6774: a geometry finding raised first must not hide a data
# error on the same line. Every data check runs before any certification
# finding is raised, so these stay plain ValueError and block a named line.
SEABED_ENDS = ENDS + ", ConnectionzRelativeTo"
MISMATCH = {NODES: [[0, 0, 0], [4, 0, 0], [4, 0, -3]]}  # 3 nodes for 2 + 1 segments
ARC_FAIL = {SECTIONS: [["A", 4, 2], ["B", 4, 1]]}  # 8 m of sections, 7 m of nodes


@pytest.mark.parametrize("geometry,data,reason", [
    (MISMATCH, {ENDS: [["Fixed", 0, 0, 0], ["Fixed", float("nan"), 0, -3]]},
     "connection XYZ must be finite"),
    (ARC_FAIL, {ENDS: [["Fixed", 0, 0, 0], ["Fixed", float("nan"), 0, -3]]},
     "connection XYZ must be finite"),
    (ARC_FAIL, {ENDS: [["Fixed", 0, 0, 0], ["Fixed", "abc", 0, -3]]},
     "connection XYZ must be finite"),
    (ARC_FAIL, {ENDS: [["Fixed", 0, 0, 0], ["Free", 4, 0, float("nan")]]},
     "connection XYZ must be finite"),
    (ARC_FAIL, {ENDS: [["Free", None, 0, 0], ["Fixed", 4, 0, -3]]},
     "connection XYZ must be finite"),
    (MISMATCH, {ENDS: [["Fixed", 0, 0, 0], [None, 4, 0, -3]]}, "non-empty name"),
    (MISMATCH, {ENDS: [["Fixed", 0, 0, 0], ["Fixed", 4, 0, -3], ["Free", 0, 0, 0]]},
     "two connection rows"),
    (MISMATCH, {ENDS: [["Fixed", 0, 0, 0], ["Vessel1", float("nan"), 0, -3]]},
     "connection XYZ must be finite"),
    (MISMATCH, {SECTIONS: [["A", 4, 2], [None, 3, 1]]}, "line type"),
    (ARC_FAIL, {SECTIONS: [["A", 4, 2], ["", 4, 1]]}, "line type"),
    ({NODES: [[0, 0, 0], [4, 0, 0], [4, 0, -3]]},
     {NODES: [[0, 0, 0], [-1.7e308, 0, 0], [1.7e308, 0, 0]]}, "arc length FAIL"),
    ({}, {NODES: [[0, 0, 0]], SECTIONS: [["A", 1, 1]], "NumberOfSections": 1},
     "table FAIL"),
    ({SEABED_ENDS: [["Fixed", 0, 0, 0, "Seabed"], ["Vessel1", float("nan"), 0, -3, None]]},
     {}, "connection XYZ must be finite"),
    ({SEABED_ENDS: [["Fixed", float("nan"), 0, 0, "Seabed"], ["Fixed", 4, 0, -3, None]]},
     {}, "connection XYZ must be finite"),
    ({SEABED_ENDS: [["Fixed", 0, 0, 0, "Seabed"], ["Fixed", 4, 0, -3, None]]},
     {NODES: [[0, 0, 0], [-1.7e308, 0, 0], [1.7e308, 0, 0], [4, 0, -3]]},
     "arc length FAIL"),
], ids=["A1-mismatch-fixed-nan", "A2-arc-fixed-nan", "A3-arc-fixed-text",
        "arc-free-endb-nan", "arc-free-enda-null", "A4-mismatch-null-name",
        "A5-mismatch-three-rows", "A7-mismatch-attached-nan", "mismatch-null-linetype",
        "arc-empty-linetype", "mismatch-overflow", "single-node",
        "A8-seabed-attached-nan", "seabed-fixed-nan", "seabed-overflow"])
def test_data_error_is_not_masked_by_a_geometry_finding(line, geometry, data, reason):
    if SEABED_ENDS in geometry:
        del line[ENDS]
    line.update(geometry)
    line.update(data)
    with pytest.raises(ValueError, match=reason) as caught:
        check_starting_shape(line)
    assert type(caught.value) is ValueError


@pytest.mark.parametrize("geometry,reason", [
    (MISMATCH, "nodes disagree"),
    (ARC_FAIL, "arc length FAIL"),
    ({SEABED_ENDS: [["Fixed", 0, 0, 0, "Seabed"], ["Fixed", 4, 0, -3, None]]},
     "global connection position"),
])
def test_geometry_finding_with_finite_data_stays_certification_only(line, geometry, reason):
    if SEABED_ENDS in geometry:
        del line[ENDS]
    line.update(geometry)
    line[ENDS if ENDS in line else SEABED_ENDS][1][0] = "Free"
    with pytest.raises(StartingShapeNotCertified, match=reason):
        check_starting_shape(line)


@pytest.mark.parametrize("value", [float("nan"), np.float64("nan"), None, np.int32(4),
                                   date(2026, 12, 24), "abc"],
                         ids=["nan", "np-nan", "null", "np-int32", "date", "text"])
@pytest.mark.parametrize("geometry", [MISMATCH, ARC_FAIL], ids=["mismatch", "arc"])
def test_bad_free_end_beside_a_geometry_finding_is_data(line, geometry, value):
    line.update(geometry)
    line[ENDS] = [["Fixed", 0, 0, 0], ["Free", value, 0, -3]]
    with pytest.raises(ValueError, match="connection XYZ must be finite") as caught:
        check_starting_shape(line)
    assert type(caught.value) is ValueError


@pytest.mark.parametrize("geometry", [MISMATCH, ARC_FAIL], ids=["mismatch", "arc"])
@pytest.mark.parametrize("value", [float("nan"), None, "abc"], ids=["nan", "null", "text"])
def test_named_line_with_geometry_finding_and_bad_free_end_blocks(line, tmp_path, geometry,
                                                                   value):
    line.update(geometry)
    line[ENDS] = [["Fixed", 0, 0, 0], ["Free", value, 0, -3]]
    generator = ModularModelGenerator.from_spec(_elbow_spec(line))
    with pytest.raises(ModelValidationError, match="connection XYZ must be finite"):
        generator.generate(tmp_path / "out", starting_guess_lines=["Elbow"])
    assert not (tmp_path / "out").exists()


def test_named_line_with_geometry_finding_and_finite_free_end_publishes(line, tmp_path):
    line.update(ARC_FAIL)
    line[ENDS] = [["Fixed", 0, 0, 0], ["Free", 4, 0, -3]]
    generator = ModularModelGenerator.from_spec(_elbow_spec(line))
    generator.generate(tmp_path / "out", starting_guess_lines=["Elbow"])
    assert (tmp_path / "out").exists()


@pytest.mark.parametrize("change,reason", [
    ({SECTIONS: [["A", 1e308, 2], ["B", 1e308, 1]]}, "section"),
    ({SECTIONS: [["A", 1e-310, 2], ["B", 1e-310, 1]]}, "arc length"),
    ({SECTIONS: [["A", 5e-324, 2], ["B", 3, 1]]}, "segment length"),
    ({"EndBX": float("nan")}, "connection"),
    *[({SEABED_ENDS: [["Fixed", 0, 0, 0, ref], ["Free", 4, 0, -3, None]]},
       "ConnectionzRelativeTo") for ref in (float("nan"), True, "", 0)],
], ids=["total-overflow", "ratio-overflow", "segment-underflow", "mixed-ends",
        "nan-reference", "bool-reference", "empty-reference", "numeric-reference"])
def test_named_mismatch_still_checks_line_data(line, tmp_path, change, reason):
    line.update(MISMATCH)
    if SEABED_ENDS in change:
        del line[ENDS]
    line.update(change)
    generator = ModularModelGenerator.from_spec(_elbow_spec(line))
    with pytest.raises(ModelValidationError, match=reason):
        generator.generate(tmp_path / "out", starting_guess_lines=["Elbow"])
    assert not (tmp_path / "out").exists()


def test_placeholder_line_type_is_missing_even_with_a_node_mismatch(line):
    line.update(MISMATCH)
    line[SECTIONS][0][0] = "~"
    with pytest.raises(ValueError, match="line type") as caught:
        check_starting_shape(line)
    assert type(caught.value) is ValueError


def test_segment_count_overflow_is_a_data_error(line):
    line[SECTIONS + ", TargetSegmentLength"] = [
        row + [5e-324] for row in line.pop(SECTIONS)]
    with pytest.raises(ValueError, match="TargetSegmentLength") as caught:
        check_starting_shape(line)
    assert type(caught.value) is ValueError


@pytest.mark.parametrize("change,reason", [
    ({SECTIONS: [["A", 6, 2], ["B", 1e-310, 1]]}, "segment size"),
    ({"ConnectionzRelativeTo": [None, float("nan")]}, "ConnectionzRelativeTo"),
    ({"TargetSegmentLength": [None, float("nan")]}, "segment"),
    ({"NumberOfSegments": [2, False]}, "segment"),
])
def test_named_line_cannot_hide_invalid_section_or_connection_data(line, tmp_path, change, reason):
    line.update(change)
    generator = ModularModelGenerator.from_spec(_elbow_spec(line))
    with pytest.raises(ModelValidationError, match=reason):
        generator.generate(tmp_path / "out", starting_guess_lines=["Elbow"])
    assert not (tmp_path / "out").exists()
