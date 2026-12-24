"""AQG r0 G0.6 offline checks of SI node coordinates (#2514)."""

from copy import deepcopy
from pathlib import Path

import pytest

from digitalmodel.solvers.orcaflex.modular_generator import (
    ModelValidationError,
    ModularModelGenerator,
)
from digitalmodel.solvers.orcaflex.modular_generator.post_validator import PostGenerationValidator
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec
from digitalmodel.solvers.orcaflex.modular_generator.starting_shape import check_starting_shape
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
    ({ENDS: [["Anchored", 0, 0, 0], ["Fixed", 4, 0, -3]]}, "not established"),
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
