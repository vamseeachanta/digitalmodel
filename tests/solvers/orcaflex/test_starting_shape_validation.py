# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Independent geometry examples for the starting-shape admission screen.

Synthetic dimensions below are test inputs, not design recommendations.
The two straight segments (0,0,0)->(3,4,0)->(6,8,0) each have length
sqrt(3**2 + 4**2) = 5, hence total length 10 and three nodes.
Distance basis: OpenStax, Calculus Volume 3 (2016), section 2.2.
Acceptance basis: AQG r0 section 4 G0.6, as transcribed in
src/digitalmodel/solvers/orcaflex/docs/agent-pack.md (C06).

Repository examples also characterize the current admission policy: every
starting-shape FAIL becomes an ERROR, including on hand-authored models.
Arc length is compared with unstretched section lengths; a mismatch alone
does not establish physical invalidity or native load failure. The severity
policy for hand-authored models remains a maintainer decision.
"""

from copy import deepcopy
from datetime import datetime, timedelta
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.solvers.orcaflex.starting_shape_validation import (
    _validate_lengths,
    validate_starting_shapes,
)
from digitalmodel.solvers.orcaflex.yaml_validator import OrcaFlexYAMLValidator

SHAPE = "StartingShapeX, StartingShapeY, StartingShapeZ"
SECTIONS = "LineType, Length, NumberOfSegments"
CONNECTIONS = "Connection, ConnectionX, ConnectionY, ConnectionZ"


@pytest.fixture
def model():
    return {
        "General": {"UnitsSystem": "SI"},
        "LineTypes": [{"Name": "pipe", "OD": 0.2}],
        "Lines": [{
            "Name": "test line", "StaticsStep1": "User specified",
            SHAPE: [[0, 0, 0], [3, 4, 0], [6, 8, 0]],
            SECTIONS: [["pipe", 5, 1], ["pipe", 5, 1]],
            CONNECTIONS: [["Fixed", 0, 0, 0], ["Fixed", 6, 8, 0]],
        }],
    }


def findings(model):
    return {f.check: f for f in validate_starting_shapes(model)}


def test_hand_calculated_geometry(model):
    result = findings(model)
    for name in ("table", "arc_length", "end_a", "end_b", "sections"):
        assert result[name].status == "PASS"
    assert result["arc_length"].actual == pytest.approx(0)
    # XYZ coordinates contain no evidence of the source line's diameter.
    assert result["dimensions"].status == "NOT_EVALUATED"


def test_repository_d04_example_passes_file_validation():
    """The existing library example passes the offline geometry screen.

    The source file is used directly so its sections, table encodings and
    coordinate frames are exercised together through the public validator.
    Passing this screen does not establish native statics acceptance.
    """
    root = Path(__file__).resolve().parents[3]
    path = root / "docs/domains/orcaflex/examples/yml/D04/D04 J-tube pull in.yml"
    result = OrcaFlexYAMLValidator().validate_file(path)
    assert result.valid, [str(issue) for issue in result.errors]
    lengths = [f for f in result.starting_shapes if f.check == "arc_length"]
    assert lengths
    assert all(f.status == "PASS" for f in lengths)
    assert not any(f.status == "FAIL" for f in result.starting_shapes)


def test_repository_installation_model_fails_arc_and_single_target_section():
    """The one 0.4 m section spans the full chord (0.4/0.4 = 1).

    This records the existing ERROR policy while its applicability to
    stretched starting shapes awaits a maintainer decision. No solver
    acceptance or physical defect is inferred from the geometric mismatch.
    """
    root = Path(__file__).resolve().parents[3]
    path = root / (
        "docs/domains/orcaflex/installation/pipeline/route_a/monolithic/Step1.yml"
    )
    result = OrcaFlexYAMLValidator().validate_file(path)
    assert not result.valid
    assert result.errors
    assert all(issue.property == "StartingShape" for issue in result.errors)
    failures = [f for f in result.starting_shapes if f.status == "FAIL"]
    assert [f.check for f in failures] == ["arc_length", "sections"]
    # Step1.yml, lines 6688-6689. Subtract the printed XYZ coordinates
    # before rounding to binary64, then apply OpenStax 2.2 and C06.
    chord = (0.3844311481792**2 + 0.000005086280402395**2 + 0.111994161829178**2)**0.5
    for failure in failures:
        assert failure.actual == pytest.approx((chord - 0.4) / 0.4)
        assert failure.actual > failure.limit
        assert failure.limit == pytest.approx(0.001)


def test_missing_table_is_distinct_from_bad_table(model):
    del model["Lines"][0][SHAPE]
    assert findings(model)["table"].message.startswith("Missing")
    assert findings(model)["table"].status == "FAIL"


@pytest.mark.parametrize("table", [[], [[0, 0, 0]], [[0, 0]],
                                    [[0, 0, 0], [True, 1, 1]],
                                    [[0, 0, 0], [float("nan"), 1, 1]],
                                    [[0, 0, 0], [float("inf"), 1, 1]],
                                    [[0, 0, 0], ["1", 1, 1]]])
def test_malformed_table(model, table):
    model["Lines"][0][SHAPE] = table
    assert findings(model)["table"].status == "FAIL"


def test_arc_length_boundary_and_excess(model):
    """Straight x-axis: L=1000, shape=1001 => |1001-1000|/1000=.001.

    AQG r0 G0.6 permits 0.1 percent including equality. At 1001.1 the
    independently calculated fraction is .0011, which must fail.
    """
    line = model["Lines"][0]
    line[SECTIONS] = [["pipe", 1000, 1]]
    line[SHAPE] = [[0, 0, 0], [1001, 0, 0]]
    assert findings(model)["arc_length"].status == "PASS"
    line[SHAPE][-1][0] = 1001.1
    assert findings(model)["arc_length"].status == "FAIL"


@pytest.mark.parametrize("end,index", [("end_a", 0), ("end_b", -1)])
def test_endpoint_boundary_and_excess(model, end, index):
    """A z-only displacement gives distance |dz|: .01 passes, .011 fails.

    AQG r0 G0.6 endpoint limit is .01 m, inclusive.
    """
    line = model["Lines"][0]
    line[SHAPE][index][2] = 0.01
    assert findings(model)[end].status == "PASS"
    line[SHAPE][index][2] = 0.011
    assert findings(model)[end].status == "FAIL"


@pytest.mark.parametrize("translation", [0.0, 1.0, 1_000_000.0])
@pytest.mark.parametrize("axis", [0, 1, 2])
@pytest.mark.parametrize("direction", [-1, 1])
def test_translated_length_limits_are_inclusive(model, translation, axis, direction):
    """Decimal lengths .4004 and .3996 differ from .4 by exactly .1%."""
    line = model["Lines"][0]
    line[SECTIONS] = [["pipe", 0.4, 1]]
    start = [translation] * 3
    end = start.copy()
    end[axis] = translation + 0.4 + direction * 0.0004
    line[SHAPE] = [start, end]
    result = findings(model)
    assert result["arc_length"].status == "PASS"
    assert result["sections"].status == "PASS"
    # The added .000001 m is far above binary64 roundoff at each origin.
    end[axis] += direction * 0.000001
    result = findings(model)
    assert result["arc_length"].status == "FAIL"
    assert result["sections"].status == "FAIL"


@pytest.mark.parametrize("translation", [0.0, 1.0, 1_000_000.0])
@pytest.mark.parametrize("axis", [0, 1, 2])
@pytest.mark.parametrize("end,index", [("end_a", 0), ("end_b", -1)])
@pytest.mark.parametrize("direction", [-1, 1])
def test_translated_endpoint_limits_are_inclusive(
    model, translation, axis, end, index, direction,
):
    """One coordinate displaced by .01 m is exactly at the endpoint limit."""
    line = model["Lines"][0]
    target = [translation] * 3
    point = target.copy()
    point[axis] += direction * 0.01
    line[CONNECTIONS][index] = ["Fixed", *target]
    line[SHAPE][index] = point
    assert findings(model)[end].status == "PASS"
    point[axis] += direction * 0.000001
    assert findings(model)[end].status == "FAIL"


@pytest.mark.parametrize("translation", [0.0, 1.0, 1_000_000.0])
@pytest.mark.parametrize("direction", [-1, 1])
def test_translated_section_boundary_with_matching_total(model, translation, direction):
    """Chords .4004 and .3996 sum to .8; each .4 section is at its limit."""
    line = model["Lines"][0]
    line[SECTIONS] = [["pipe", 0.4, 1], ["pipe", 0.4, 1]]
    line[SHAPE] = [
        [translation, 0, 0],
        [translation + 0.4 + direction * 0.0004, 0, 0],
        [translation + 0.8, 0, 0],
    ]
    result = findings(model)
    assert result["arc_length"].status == "PASS"
    assert result["sections"].status == "PASS"
    line[SHAPE][1][0] += direction * 0.000001
    result = findings(model)
    assert result["arc_length"].status == "PASS"
    assert result["sections"].status == "FAIL"


def test_small_resolvable_length_excess_is_rejected(model):
    """A 1e-12 m excess exceeds roundoff without a broad absolute epsilon."""
    line = model["Lines"][0]
    line[SECTIONS] = [["pipe", 0.4, 1]]
    line[SHAPE] = [[0, 0, 0], [0.4004 + 1e-12, 0, 0]]
    result = findings(model)
    assert result["arc_length"].status == "FAIL"
    assert result["sections"].status == "FAIL"


def test_small_resolvable_endpoint_excess_is_rejected(model):
    line = model["Lines"][0]
    line[CONNECTIONS][0] = ["Fixed", 0, 0, 0]
    line[SHAPE][0] = [0.01 + 1e-12, 0, 0]
    assert findings(model)["end_a"].status == "FAIL"


def test_coordinates_too_coarse_for_length_limit_are_not_accepted(model):
    """At 10**15, one binary64 coordinate step is .125 m."""
    line = model["Lines"][0]
    line[SECTIONS] = [["pipe", 0.4, 1]]
    line[SHAPE] = [[1e15, 0, 0], [1e15 + 0.5, 0, 0]]
    result = findings(model)
    assert result["arc_length"].status == "NOT_EVALUATED"
    assert result["sections"].status == "NOT_EVALUATED"
    line[SHAPE][-1][0] = 1e15 + 2
    result = findings(model)
    assert result["arc_length"].status == "FAIL"
    assert result["sections"].status == "FAIL"


def test_coordinates_too_coarse_for_endpoint_limit_are_not_accepted(model):
    """Coordinate uncertainty must never turn a resolvable excess into PASS."""
    line = model["Lines"][0]
    line[CONNECTIONS][0] = ["Fixed", 1e15, 0, 0]
    line[SHAPE][0] = [1e15 + 0.125, 0, 0]
    assert findings(model)["end_a"].status == "NOT_EVALUATED"
    line[SHAPE][0][0] = 1e15 + 2
    assert findings(model)["end_a"].status == "FAIL"


def test_wrong_line_table_cannot_hide_behind_other_line_geometry(model):
    """A substituted 6-8-10 segment pair totals 20, vs this line's 10.

    Relative error = |20-10|/10 = 1; end B error = sqrt(6**2+8**2)=10.
    """
    other = deepcopy(model["Lines"][0])
    other["Name"] = "other line"
    other[SHAPE] = [[0, 0, 0], [6, 8, 0], [12, 16, 0]]
    other[SECTIONS] = [["pipe", 10, 1], ["pipe", 10, 1]]
    other[CONNECTIONS][-1] = ["Fixed", 12, 16, 0]
    model["Lines"].append(other)
    model["Lines"][0][SHAPE] = deepcopy(other[SHAPE])
    results = validate_starting_shapes(model)
    wrong_line = next(f for f in results if f.line == "test line"
                      and f.check == "arc_length")
    assert wrong_line.actual == pytest.approx(1)
    assert wrong_line.status == "FAIL"
    assert next(f for f in results if f.line == "other line"
                and f.check == "arc_length").status == "PASS"


def test_section_mismatch_despite_correct_total_and_endpoints(model):
    """The first section expects 2, second 8; actual section chords are 5,5.

    Total 10 and end coordinates still match; per-section errors are 3/2
    and 3/8, so zero section size mismatches is not satisfied.
    """
    model["Lines"][0][SECTIONS] = [["pipe", 2, 1], ["pipe", 8, 1]]
    result = findings(model)
    assert result["arc_length"].status == "PASS"
    assert result["sections"].status == "FAIL"


def test_wrong_node_count(model):
    model["Lines"][0][SECTIONS][0][2] = 2
    assert findings(model)["sections"].status == "FAIL"


@pytest.mark.parametrize("connection", ["Anchored", "Free", "floating object"])
def test_unresolved_endpoint_frame(model, connection):
    model["Lines"][0][CONNECTIONS][0][0] = connection
    assert findings(model)["end_a"].status == "NOT_EVALUATED"
    assert findings(model)["end_b"].status == "PASS"


@pytest.mark.parametrize("parallel", [False, True])
@pytest.mark.parametrize("end,index", [("end_a", 0), ("end_b", -1)])
@pytest.mark.parametrize("relative_to", [None, "~", "Seabed", 0])
def test_fixed_endpoint_requires_global_vertical_reference(model, parallel, end, index, relative_to):
    line = model["Lines"][0]
    rows = [row + [None] for row in line.pop(CONNECTIONS)]
    rows[index][-1] = relative_to
    header = CONNECTIONS + ", ConnectionzRelativeTo"
    if parallel:
        for i, column in enumerate(header.split(", ")):
            line[column] = [row[i] for row in rows]
    else:
        line[header] = rows
    result = findings(model)
    expected = "PASS" if relative_to in (None, "~") else "NOT_EVALUATED"
    assert result[end].status == expected
    other = "end_b" if end == "end_a" else "end_a"
    assert result[other].status == "PASS"


def test_parallel_vertical_references_must_match_connection_row_count(model):
    line = model["Lines"][0]
    rows = line.pop(CONNECTIONS)
    for i, column in enumerate(CONNECTIONS.split(", ")):
        line[column] = [row[i] for row in rows]
    line["ConnectionzRelativeTo"] = [None]
    result = findings(model)
    assert result["end_a"].status == "FAIL"
    assert result["end_b"].status == "FAIL"


@pytest.mark.parametrize("units", [None, "US", "User"])
def test_missing_or_non_si_units_are_not_assumed(model, units):
    model["General"]["UnitsSystem"] = units
    result = findings(model)
    assert result["arc_length"].status == "NOT_EVALUATED"
    assert result["end_a"].status == "NOT_EVALUATED"


def test_target_segment_rounding_is_deferred(model):
    line = model["Lines"][0]
    del line[SECTIONS]
    line["LineType, Length, TargetSegmentLength"] = [["pipe", 10, 5]]
    result = findings(model)
    assert result["arc_length"].status == "PASS"
    assert result["sections"].status == "NOT_EVALUATED"


@pytest.mark.parametrize("dependency", ["BaseFile", "includefile"])
def test_unresolved_inheritance_does_not_report_missing_shape(model, dependency):
    model[dependency] = "base.yml"
    del model["Lines"][0][SHAPE]
    assert findings(model)["table"].status == "NOT_EVALUATED"


def test_non_user_specified_lines_are_ignored(model):
    model["Lines"][0]["StaticsStep1"] = "Catenary"
    assert validate_starting_shapes(model) == []


def test_parallel_columns_and_extra_orientation_columns(model):
    line = model["Lines"][0]
    rows = line.pop(SHAPE)
    for i, column in enumerate(SHAPE.split(", ")):
        line[column] = [row[i] for row in rows]
    assert findings(model)["table"].status == "PASS"
    for column in SHAPE.split(", "):
        del line[column]
    line[SHAPE + ", StartingShapeAzm"] = [row + [0] for row in rows]
    assert findings(model)["arc_length"].status == "PASS"


def test_yaml_validator_rejects_missing_and_mismatched_shapes(tmp_path, model):
    path = tmp_path / "model.yml"
    line = model["Lines"][0]
    del line[SHAPE]
    path.write_text(yaml.safe_dump(model))
    result = OrcaFlexYAMLValidator().validate_file(path)
    assert not result.valid
    assert any("Missing" in i.message for i in result.errors)
    assert result.starting_shapes
    line[SHAPE] = [[0, 0, 0], [6, 8, 0], [12, 16, 0]]
    path.write_text(yaml.safe_dump(model))
    assert not OrcaFlexYAMLValidator().validate_file(path).valid


def test_parallel_section_and_shape_columns_do_not_share_row_counts(model):
    line = model["Lines"][0]
    for key in (SECTIONS, SHAPE, CONNECTIONS):
        rows = line.pop(key)
        for i, column in enumerate(key.split(", ")):
            line[column] = [row[i] for row in rows]
    result = findings(model)
    assert result["table"].status == "PASS"
    assert result["sections"].status == "PASS"


@pytest.mark.parametrize("length", [0, -1, True, float("nan"), float("inf"), "5"])
def test_invalid_section_lengths_cannot_pass(model, length):
    model["Lines"][0][SECTIONS][0][1] = length
    assert findings(model)["sections"].status == "FAIL"


@pytest.mark.parametrize("count", [0, -1, True, 1.5, "1"])
def test_invalid_explicit_segment_counts_cannot_pass(model, count):
    model["Lines"][0][SECTIONS][0][2] = count
    assert findings(model)["sections"].status == "FAIL"


def test_missing_section_lengths_are_unevaluated(model):
    del model["Lines"][0][SECTIONS]
    assert findings(model)["arc_length"].status == "NOT_EVALUATED"


@pytest.mark.parametrize("length", [None, "~", 0, "calculated"])
def test_calculated_section_lengths_ignore_inactive_placeholders(model, length):
    line = model["Lines"][0]
    line["LengthAndEndOrientations"] = "Calculated from end positions"
    line[SECTIONS][0][1] = length
    result = findings(model)
    assert result["arc_length"].status == "NOT_EVALUATED"
    assert result["sections"].status == "NOT_EVALUATED"
    assert result["end_a"].status == "PASS"
    assert result["end_b"].status == "PASS"


def test_equal_geometry_cannot_certify_diameter_provenance(model):
    """Synthetic OD changes from .2 to .4; XYZ and chord lengths do not change.

    No distance equation can recover the original OD, so provenance must stay
    unevaluated even though both section chords still measure 5.
    """
    model["LineTypes"][0]["OD"] = 0.4
    result = findings(model)
    assert result["arc_length"].status == "PASS"
    assert result["dimensions"].status == "NOT_EVALUATED"


def test_duplicate_shape_encodings_fail(model):
    line = model["Lines"][0]
    for i, column in enumerate(SHAPE.split(", ")):
        line[column] = [row[i] for row in line[SHAPE]]
    assert findings(model)["table"].status == "FAIL"


def test_reordered_headers_use_column_names(model):
    line = model["Lines"][0]
    rows = line.pop(SHAPE)
    line["StartingShapeZ, StartingShapeX, StartingShapeY"] = [
        [z, x, y] for x, y, z in rows
    ]
    assert findings(model)["arc_length"].status == "PASS"


def test_directory_preserves_geometry_findings(tmp_path, model):
    (tmp_path / "model.yml").write_text(yaml.safe_dump(model))
    result = OrcaFlexYAMLValidator().validate_directory(tmp_path)
    assert result.valid
    assert len(result.starting_shapes) == len(validate_starting_shapes(model))
    assert any(f.status == "NOT_EVALUATED" for f in result.starting_shapes)
    assert any("NOT_EVALUATED" in i.message for i in result.warnings)


def test_malformed_fixed_coordinate_is_failure(model):
    model["Lines"][0][CONNECTIONS][0][1] = "unknown"
    assert findings(model)["end_a"].status == "FAIL"


def test_shape_distance_overflow_is_a_diagnostic(model):
    model["Lines"][0][SHAPE] = [[-1e308, 0, 0], [1e308, 0, 0]]
    assert findings(model)["arc_length"].status == "FAIL"


@pytest.mark.parametrize("violation", ["end_a", "end_b", "node_count", "section_size"])
def test_geometry_violations_invalidate_yaml_result(tmp_path, model, violation):
    """Distances .02 exceed .01 m; node count 4 differs from 3.

    The 2+8 section split still totals 10 but disagrees with the 5+5 chords.
    These are the same independent calculations exercised above, through the
    public file validator rather than only the geometry helper.
    """
    line = model["Lines"][0]
    if violation == "end_a":
        line[CONNECTIONS][0][3] = 0.02
    elif violation == "end_b":
        line[CONNECTIONS][-1][3] = 0.02
    elif violation == "node_count":
        line[SECTIONS][0][2] = 2
    else:
        line[SECTIONS] = [["pipe", 2, 1], ["pipe", 8, 1]]
    path = tmp_path / "model.yml"
    path.write_text(yaml.safe_dump(model))
    result = OrcaFlexYAMLValidator().validate_file(path)
    assert not result.valid
    assert any(f.status == "FAIL" for f in result.starting_shapes)


def test_three_dimensional_distance(model):
    """One 3-4-12 segment has sqrt(9+16+144)=13 length (OpenStax 2.2)."""
    line = model["Lines"][0]
    line[SHAPE] = [[0, 0, 0], [3, 4, 12]]
    line[SECTIONS] = [["pipe", 13, 1]]
    line[CONNECTIONS][-1] = ["Fixed", 3, 4, 12]
    result = findings(model)
    assert result["arc_length"].status == "PASS"
    assert result["end_b"].status == "PASS"


def test_target_length_takes_precedence_over_inactive_explicit_count(model):
    line = model["Lines"][0]
    rows = line.pop(SECTIONS)
    line[SECTIONS + ", TargetSegmentLength"] = [row + [5] for row in rows]
    # The explicit count is inactive when a target length is supplied.
    line[SECTIONS + ", TargetSegmentLength"][0][2] = 0
    assert findings(model)["sections"].status == "NOT_EVALUATED"


@pytest.mark.parametrize("selectors", [["SI"], ["si"], ["US", "Si"], None])
def test_units_selectors_resolve_si(model, selectors):
    # None reads the mapping's own General UnitsSystem (SI in the fixture).
    result = {f.check: f for f in validate_starting_shapes(model, units_selectors=selectors)}
    assert "units" not in result and result["arc_length"].status == "PASS"


@pytest.mark.parametrize("selectors", [["US"], ["SI", "user"], []])
def test_units_selectors_non_si_not_evaluated(model, selectors):
    result = {f.check: f for f in validate_starting_shapes(model, units_selectors=selectors)}
    assert "units" not in result and result["arc_length"].status == "NOT_EVALUATED"


@pytest.mark.parametrize("bad", [
    "Metric", "", None, float("nan"), True, np.bool_(True), np.int32(1),
    np.timedelta64(1, "s"), 1 + 0j, ["SI"], b"SI",
])
def test_units_selectors_unsupported_fail(model, bad):
    result = {f.check: f for f in validate_starting_shapes(model, units_selectors=["SI", bad])}
    assert result["units"].status == "FAIL"
    assert result["arc_length"].status == "NOT_EVALUATED"
    assert result["table"].status == "PASS"


# Indexed, end-property and mixed-case line edits (issue #9693). Orcina, Text
# data files: assignments apply in file order and row indices are one-based;
# case-insensitive data names are assumed (not stated on these pages)
# (https://www.orcina.com/webhelp/OrcaFlex/Content/html/Textdatafiles.htm,
# https://www.orcina.com/webhelp/OrcaFlex/Content/html/Textdatafiles%2CExamplesofsettingdata.htm).
# Dict order stands for file order.


def edited(**edits):
    line = {
        "Name": "L", "StaticsStep1": "User specified",
        SHAPE: [[0, 0, 0], [3, 4, 0], [6, 8, 0]],
        SECTIONS: [["pipe", 5, 1], ["pipe", 5, 1]],
        CONNECTIONS: [["Fixed", 0, 0, 0], ["Fixed", 6, 8, 0]],
    }
    line.update(edits)
    return {"General": {"UnitsSystem": "SI"}, "Lines": [line]}


def statuses(data):
    return {f.check: f.status for f in validate_starting_shapes(data)}


@pytest.mark.parametrize("edit, check", [
    ({"Length[2]": 55}, "arc_length"),
    ({"length[2]": 55}, "sections"),
    ({"StartingShapeX[2]": 30}, "arc_length"),
    ({"startingshapey[3]": 18}, "end_b"),
    ({"ConnectionX[2]": 60}, "end_b"),
    ({"connectionx[1]": 1}, "end_a"),
    ({"EndBX": 60}, "end_b"),
    ({"endAY": 1}, "end_a"),
    ({"numberOfSegments[1]": 2}, "sections"),
    ({"EndBConnection": "Free"}, "end_b"),
])
def test_edit_changes_the_checked_cell(edit, check):
    """Each edit moves a passing cell; the check no longer passes."""
    assert statuses(edited(**edit))[check] != "PASS"


def test_edit_that_restores_the_geometry_passes():
    data = edited(**{"Length[2]": 5, "EndBX": 60, "endbx": 6})
    data["Lines"][0][SECTIONS][1][1] = 55
    data["Lines"][0][CONNECTIONS][1][1] = 60
    result = statuses(data)
    assert all(result[c] == "PASS" for c in ("arc_length", "sections", "end_a", "end_b"))


def test_later_table_replaces_earlier_edit():
    data = edited(**{"Length[2]": 99,
                    "linetype, length, numberofsegments": [["pipe", 5, 1]] * 2})
    data["Lines"][0][SECTIONS][1][1] = 55
    assert statuses(data)["arc_length"] == "PASS"


def test_edit_before_any_table_fails():
    data = edited()
    line = data["Lines"][0]
    line["Length[2]"] = 5
    line[SECTIONS] = line.pop(SECTIONS)
    assert statuses(data)["table"] == "FAIL"


def test_mixed_case_parallel_columns_and_controls_are_read():
    line = {
        "name": "L", "staticsStep1": "User specified",
        "startingShapeX": [0, 3, 6], "STARTINGSHAPEY": [0, 4, 8],
        "StartingShapez": [0, 0, 0],
        "lineType": ["pipe", "pipe"], "length": [5, 5], "numberOfSegments": [1, 2],
    }
    result = {f.check: f for f in validate_starting_shapes(
        {"General": {"UnitsSystem": "SI"}, "Lines": [line]})}
    assert result["arc_length"].status == "PASS" and result["arc_length"].line == "L"
    assert result["sections"].status == "FAIL"


@pytest.mark.parametrize("key", ["Length[3]", "Length[0]", "ConnectionX[3]"])
def test_edit_outside_the_table_fails(key):
    assert statuses(edited(**{key: 5}))["table"] == "FAIL"


@pytest.mark.parametrize("value", [
    float("nan"), True, np.bool_(True), None, "5", 1 + 0j, np.timedelta64(1, "s"),
    np.int32(5),  # Refused like a NumPy value in the base table.
])
def test_edited_length_must_be_finite_number(value):
    assert statuses(edited(**{"Length[1]": value}))["sections"] == "FAIL"


def test_edit_to_unrelated_column_is_ignored():
    result = statuses(edited(**{"OD[1]": 0.3, "Length[2]": 55}))
    assert result["table"] == "PASS" and result["arc_length"] == "FAIL"


def test_line_edits_keep_main_geometry_failures():
    """Cells no edit touches keep the failures they establish (round-8 cases)."""
    zero = edited(**{"Length[1]": 5})
    zero["Lines"][0][SECTIONS][1][2] = 0
    assert statuses(zero)["sections"] == "FAIL"
    bad_length = edited(**{"Length[2]": 5})
    bad_length["Lines"][0][SECTIONS][0][1] = -5
    assert statuses(bad_length)["sections"] == "FAIL"
    for edit in ({"StartingShapeY[2]": 1}, {"Length[2]": 55}):
        counts = edited(**edit)
        counts["Lines"][0][SECTIONS][0][2] = 2  # 2 + 1 = 3 chords against 2.
        assert statuses(counts)["sections"] == "FAIL"
    for edit in ({"ConnectionY[2]": 8}, {"EndBY": 8}, {"StartingShapeY[3]": 8}):
        moved = edited(**edit)
        moved["Lines"][0][CONNECTIONS][1][1] = 16  # 10 m from the last node.
        end_b = {f.check: f for f in validate_starting_shapes(moved)}["end_b"]
        assert end_b.status == "FAIL" and end_b.actual == pytest.approx(10)
    repeated = edited(**{"staticsstep1": "User specified",
                        "LengthAndEndOrientations": "Explicit",
                        "lengthAndEndOrientations": "Explicit", "Length[2]": 55})
    assert statuses(repeated)["arc_length"] == "FAIL"


def test_target_length_precedence_is_per_section():
    data = edited()
    line = data["Lines"][0]
    line[SECTIONS + ", TargetSegmentLength"] = [["pipe", 5, 1, 5], ["pipe", 5, 0, None]]
    del line[SECTIONS]
    # Row 1's count is inactive; row 2 has no target, so its zero count fails.
    assert statuses(data)["sections"] == "FAIL"


@pytest.mark.parametrize("key", ["basefile", "BASEFILE", "IncludeFile", "INCLUDEFILE"])
def test_mixed_case_dependencies_defer_geometry(key):
    data = edited()
    data[key] = "base.yml"
    assert statuses(data)["table"] == "NOT_EVALUATED"


def test_yaml_file_applies_edits_in_file_order(tmp_path):
    data = edited(**{"Length[2]": 55})
    path = tmp_path / "edit.yml"
    path.write_text(yaml.safe_dump(data, sort_keys=False))
    result = OrcaFlexYAMLValidator().validate_file(path)
    shape = {f.check: f.status for f in result.starting_shapes}
    assert shape["arc_length"] == "FAIL" and not result.valid


@pytest.mark.parametrize("key", ["EndBzRelativeTo", "ConnectionzRelativeTo[2]"])
@pytest.mark.parametrize("reference, expected", [("~", "PASS"), ("Seabed", "NOT_EVALUATED")])
def test_end_reference_without_a_column_affects_only_that_end(tmp_path, key, reference, expected):
    valid, checks = validate_edits(tmp_path, edited(), f"{key}: {reference}")
    assert checks["table"].status == "PASS" and valid
    assert checks["end_b"].status == expected
    for check in ("end_a", "arc_length", "sections"):
        assert checks[check].status == "PASS"


def test_sparse_end_references_follow_assignment_order(tmp_path):
    valid, checks = validate_edits(
        tmp_path, edited(), "EndAzRelativeTo: Seabed", "ConnectionzRelativeTo[2]: Seabed",
        "EndBzRelativeTo: ~",
    )
    assert checks["table"].status == "PASS" and valid
    assert checks["end_a"].status == "NOT_EVALUATED"
    assert checks["end_b"].status == "PASS"


@pytest.mark.parametrize("value", [
    True, np.bool_(True), np.ma.masked, np.nan, np.inf, np.timedelta64(1, "s"),
    np.datetime64("2026-12-31"), datetime(2026, 12, 31), timedelta(days=1),
    1j, "  ", np.array([1, 2]),
])
def test_invalid_sparse_reference_fails_only_the_edited_end(value):
    result = statuses(edited(**{"ConnectionzRelativeTo[2]": value}))
    assert result["end_b"] == "FAIL"
    assert result["end_a"] == result["arc_length"] == result["sections"] == "PASS"


def test_end_property_without_connection_table_stays_unevaluated():
    data = edited(EndBX=6, **{"Length[2]": 55})
    del data["Lines"][0][CONNECTIONS]
    result = statuses(data)
    assert result["end_b"] == "NOT_EVALUATED" and result["arc_length"] == "FAIL"


@pytest.mark.parametrize("key", ["ConnectionX[2]", "EndBX"])
@pytest.mark.parametrize("offset, status", [(0.01, "PASS"), (0.0101, "FAIL")])
def test_edited_end_on_the_inclusive_limit(key, offset, status):
    # 6 + 0.01 as a caller builds it; ENDPOINT_LIMIT_M = 0.01 is inclusive.
    data = edited(**{key: 6 + offset})
    # The base cell fails the PASS case and passes the FAIL case unedited.
    data["Lines"][0][CONNECTIONS][1][1] = 99 if status == "PASS" else 6
    assert statuses(data)["end_b"] == status


def validate_edits(tmp_path, data, *assignments):
    """Append literal YAML pairs so even identical keys reach the file reader."""
    path = tmp_path / "assignments.yml"
    path.write_text(yaml.safe_dump(data, sort_keys=False)
                    + "".join(f"  {pair}\n" for pair in assignments))
    result = OrcaFlexYAMLValidator().validate_file(path)
    return result.valid, {f.check: f for f in result.starting_shapes}


@pytest.mark.parametrize("column, value", [("TargetSegmentLength", 5), ("NumberOfSegments", 1)])
@pytest.mark.parametrize("index", [1, 2])
def test_indexed_edit_of_omitted_section_column(tmp_path, column, value, index):
    data = edited()
    if column == "NumberOfSegments":
        line = data["Lines"][0]
        line["LineType, Length"] = [row[:2] for row in line.pop(SECTIONS)]
    valid, checks = validate_edits(tmp_path, data, f"{column}[{index}]: {value}")
    # Both 3-4-5 chords agree with the 5 + 5 m line. One row uses a
    # target or has no count, so segmentation cannot earn a PASS.
    assert checks["arc_length"].status == "PASS" and valid
    assert checks["arc_length"].actual == 0
    assert checks["sections"].status == "NOT_EVALUATED"


@pytest.mark.parametrize("column, value", [
    ("NumberOfSegments", np.int32(2)), ("TargetSegmentLength", np.int32(1)),
])
def test_sparse_segmentation_still_checks_chord_count(column, value):
    data = edited()
    line = data["Lines"][0]
    line["LineType, Length"] = [row[:2] for row in line.pop(SECTIONS)]
    line[f"{column}[2]"] = value
    result = findings(data)
    # Row one needs at least one chord. Row two needs two or 5/1 = five.
    assert result["arc_length"].status == "PASS"
    assert result["sections"].status == "FAIL"
    assert "Node count" in result["sections"].message


@pytest.mark.parametrize("value", [
    True, np.bool_(False), np.ma.masked, np.nan, np.inf, np.timedelta64(1, "s"),
    np.datetime64("2026-12-31"), 1j, "bad", -1, 0,
])
@pytest.mark.parametrize("column", ["NumberOfSegments", "TargetSegmentLength"])
def test_invalid_sparse_segmentation_preserves_the_arc_check(column, value):
    data = edited()
    line = data["Lines"][0]
    line["LineType, Length"] = [row[:2] for row in line.pop(SECTIONS)]
    line[f"{column}[2]"] = value
    result = findings(data)
    assert result["arc_length"].status == "PASS"
    assert result["sections"].status == "FAIL"


def test_null_sparse_count_is_invalid_but_a_null_target_selects_the_count():
    assert statuses(edited(**{"TargetSegmentLength[2]": None}))["sections"] == "PASS"
    data = edited()
    line = data["Lines"][0]
    line["LineType, Length"] = [row[:2] for row in line.pop(SECTIONS)]
    line["NumberOfSegments[2]"] = None
    result = statuses(data)
    assert result["arc_length"] == "PASS"
    assert result["sections"] == "FAIL"


@pytest.mark.parametrize("column", ["TargetSegmentLength", "ConnectionzRelativeTo"])
def test_sparse_edits_cannot_create_a_third_row(tmp_path, column):
    valid, checks = validate_edits(tmp_path, edited(), f"{column}[2]: ~", f"{column}[3]: ~")
    assert not valid and checks["table"].status == "FAIL"
    assert f"{column} row 3 is outside the table" in checks["table"].message


def test_shrink_sections_before_edit(tmp_path):
    data = edited()
    data["Lines"][0][SECTIONS][0][1] = 55
    valid, checks = validate_edits(tmp_path, data, "NumberOfSections: 1", "Length[1]: 5")
    assert not valid
    assert checks["arc_length"].status == "FAIL"
    assert checks["arc_length"].actual == (10 - 5) / 5
    assert checks["sections"].status == "FAIL"  # One segment needs just two nodes.


def test_deleted_row_cannot_be_edited_even_before_regrowth(tmp_path):
    valid, checks = validate_edits(tmp_path, edited(), "NumberOfSections: 1",
                                   "Length[2]: 5", "NumberOfSections: 2")
    assert not valid and checks["table"].status == "FAIL"


def test_regrowth_needs_fresh_cells(tmp_path):
    resize = ("NumberOfSections: 1", "NumberOfSections: 2")
    valid, checks = validate_edits(tmp_path, edited(), *resize)
    assert not valid and checks["sections"].status == "FAIL"
    valid, checks = validate_edits(tmp_path, edited(), *resize, "LineType[2]: pipe",
                                   "Length[2]: 5", "NumberOfSegments[2]: 1")
    assert valid and checks["sections"].status == "PASS"


def test_partial_table_overwrites_indexed_length(tmp_path):
    data = edited()
    data["Lines"][0][SECTIONS][1][1] = 55
    valid, checks = validate_edits(tmp_path, data, "Length[2]: 5",
                                   "Length, TargetSegmentLength: [[5, 5], [55, 5]]")
    assert not valid
    assert checks["arc_length"].actual == pytest.approx((60 - 10) / 60)
    # The targets require 5/5 + 55/5 = 12 chords, but the shape has two.
    assert checks["sections"].status == "FAIL"
    assert "Node count" in checks["sections"].message


def test_parallel_count_overwrites_combined_table(tmp_path):
    valid, checks = validate_edits(tmp_path, edited(), "numberOfSegments: [1, 2]")
    assert not valid and checks["sections"].status == "FAIL"  # 1 + 2 != 2 chords.
    assert checks["arc_length"].status == "PASS"


def test_index_can_edit_a_replaced_column(tmp_path):
    valid, checks = validate_edits(tmp_path, edited(), "Length: [5, 55]", "Length[2]: 5")
    assert valid and checks["sections"].status == "PASS"


def test_repeated_end_property_uses_source_order(tmp_path):
    data = edited()
    data["Lines"][0][CONNECTIONS][1][1] = 16
    valid, checks = validate_edits(tmp_path, data, "EndBX: 0", "ConnectionX[2]: 6", "EndBX: 16")
    assert not valid and checks["end_b"].status == "FAIL"
    assert checks["end_b"].actual == 16 - 6


@pytest.mark.parametrize("index", ["-1", "1.5", "", "two", "+2", "2][1"])
def test_malformed_index_is_a_table_failure(tmp_path, index):
    data = edited()
    data["Lines"][0][SECTIONS][1][1] = 55
    valid, checks = validate_edits(tmp_path, data, "Length[2]: 5", f"Length[{index}]: 55")
    assert not valid and checks["table"].status == "FAIL"


@pytest.mark.parametrize("value", [
    True, np.bool_(True), None, np.ma.masked, np.nan, np.inf, np.timedelta64(2, "s"),
    np.datetime64("2026-12-31"), 2 + 0j, "2", 1.5, -1, 0,
])
def test_invalid_section_count_fails(value):
    assert statuses(edited(NumberOfSections=value))["table"] == "FAIL"


def test_numpy_integer_section_count_applies_to_parallel_columns():
    data = edited()
    line = data["Lines"][0]
    rows = line.pop(SECTIONS)
    for column, cells in zip(SECTIONS.split(", "), zip(*rows)):
        line[column] = list(cells)
    line["numberOfSections"] = np.int32(1)
    assert findings(data)["arc_length"].actual == 1
    assert len(line["Length"]) == 2


def test_missing_xyz_column_after_edits_fails():
    data = edited()
    line = data["Lines"][0]
    del line[SHAPE]
    line["StartingShapeX, StartingShapeY"] = [[0, 0], [3, 4], [6, 8]]
    assert findings(data)["table"].status == "FAIL"


@pytest.mark.parametrize("value", [
    True, np.bool_(False), np.ma.masked, np.nan, np.inf, np.timedelta64(2, "s"),
    np.datetime64("2026-12-31"), 1j, "bad", -1, 0,
])
def test_invalid_active_target_edit_fails(value):
    data = edited(TargetSegmentLength=[value, 5])
    assert findings(data)["sections"].status == "FAIL"


def test_null_active_count_edit_fails():
    assert statuses(edited(**{"NumberOfSegments[1]": None}))["sections"] == "FAIL"


def test_end_edit_before_connection_names_overrides_indexed_cell(tmp_path):
    data = edited()
    del data["Lines"][0][CONNECTIONS]
    valid, checks = validate_edits(
        tmp_path, data, "ConnectionX: [0, 16]", "ConnectionY: [0, 8]",
        "ConnectionZ: [0, 0]", "ConnectionX[2]: 6", "EndBX: 16",
        "Connection: [Fixed, Fixed]",
    )
    assert checks["end_b"].actual == 16 - 6
    assert checks["end_b"].limit == 0.01
    assert checks["end_b"].status == "FAIL" and not valid
    assert checks["end_a"].status == "PASS"


@pytest.mark.parametrize("key", ["EndBzRelativeTo", "ConnectionzRelativeTo[2]"])
@pytest.mark.parametrize("reference, expected", [(".nan", "FAIL"), ("Seabed", "NOT_EVALUATED")])
def test_vertical_reference_before_connection_names(tmp_path, key, reference, expected):
    data = edited()
    del data["Lines"][0][CONNECTIONS]
    valid, checks = validate_edits(
        tmp_path, data, "ConnectionX: [0, 16]", "ConnectionX[2]: 6",
        "ConnectionY: [0, 8]", "ConnectionZ: [0, 0]", f"{key}: {reference}",
        "Connection: [Fixed, Fixed]",
    )
    assert checks["end_b"].status == expected
    assert checks["end_b"].actual is None
    assert valid == (expected == "NOT_EVALUATED")
    for check in ("table", "arc_length", "sections", "end_a"):
        assert checks[check].status == "PASS"


@pytest.mark.parametrize("reference", [
    True, np.bool_(False), np.ma.masked, np.nan, np.inf, np.timedelta64(1, "s"),
    np.datetime64("2026-12-31"), datetime(2026, 12, 31), timedelta(days=1),
    1j, "  ", np.array([1, 2]),
])
def test_early_reference_can_be_overwritten_after_connection_names(reference):
    data = edited()
    line = data["Lines"][0]
    del line[CONNECTIONS]
    line.update(ConnectionZ=[0, 0], EndAzRelativeTo=reference,
                ConnectionX=[0, 6], ConnectionY=[0, 8], Connection=["Fixed", "Fixed"])
    result = statuses(data)
    assert result["end_a"] == "FAIL"
    assert result["end_b"] == "PASS"
    line["ConnectionzRelativeTo[1]"] = np.int32(1)
    assert statuses(data)["end_a"] == "NOT_EVALUATED"
    line["endazrelativeto"] = None
    assert statuses(data)["end_a"] == "PASS"


@pytest.mark.parametrize("replacement", [
    "LineType, Length: [[pipe, 5]]",
    "Length, TargetSegmentLength: [[5, ~]]",
])
def test_replaced_sections_reject_deleted_count_before_regrowth(tmp_path, replacement):
    data = edited()
    data["Lines"][0][SECTIONS][1][2] = 2
    valid, checks = validate_edits(
        tmp_path, data, replacement, "NumberOfSegments[2]: 1",
        "NumberOfSections: 2", "LineType[2]: pipe", "Length[2]: 5",
    )
    assert checks["table"].status == "FAIL" and not valid
    assert "NumberOfSegments row 2 is outside the table" in checks["table"].message


def test_replaced_sections_discard_deleted_count_until_reassigned(tmp_path):
    edits = ("LineType, Length: [[pipe, 5]]", "NumberOfSections: 2",
             "LineType[2]: pipe", "Length[2]: 5")
    valid, checks = validate_edits(tmp_path, edited(), *edits)
    assert checks["arc_length"].status == "PASS" and valid
    assert checks["sections"].status == "NOT_EVALUATED"
    valid, checks = validate_edits(tmp_path, edited(), *edits, "NumberOfSegments[2]: 1")
    assert checks["sections"].status == "PASS" and valid



INTERIOR_SECTION_YAML = """\
General:
  UnitsSystem: SI
Lines:
  - Name: L
    StaticsStep1: User specified
    StartingShapeX, StartingShapeY, StartingShapeZ:
      - [0, 0, 0]
      - [3, 4, 0]
      - [6, 8, 0]
      - [9, 12, 0]
      - [12, 16, 0]
    LineType, Length, NumberOfSegments:
      - [pipe, 5, 1]
      - [pipe, 2, 1]
      - [pipe, 13, 2]
    Connection, ConnectionX, ConnectionY, ConnectionZ:
      - [Fixed, 0, 0, 0]
      - [Fixed, 12, 16, 0]
    TargetSegmentLength: [5, ~, 6.5]
"""


def test_interior_section_fails_when_every_placement_fails(tmp_path):
    # Four 5 m chords sum to 20 m. The outer targets require 5/5 = 1 and
    # 13/6.5 = 2 chords, leaving chord two for the 2 m middle section.
    path = tmp_path / "interior.yml"
    path.write_text(INTERIOR_SECTION_YAML)
    result = OrcaFlexYAMLValidator().validate_file(path)
    checks = {f.check: f for f in result.starting_shapes}
    assert checks["arc_length"].status == "PASS"
    assert checks["sections"].status == "FAIL" and not result.valid
    assert checks["sections"].actual == (5 - 2) / 2


def test_sparse_interior_count_fails_at_both_possible_offsets(tmp_path):
    data = yaml.safe_load(INTERIOR_SECTION_YAML)
    line = data["Lines"][0]
    line.pop("TargetSegmentLength")
    line["LineType, Length"] = [row[:2] for row in line.pop(SECTIONS)]
    # The outer sections each need at least one chord. Either remaining
    # chord gives the middle section (5 - 2) / 2 = 150% error.
    valid, checks = validate_edits(tmp_path, data, "NumberOfSegments[2]: 1")
    assert checks["arc_length"].status == "PASS"
    assert checks["sections"].status == "FAIL" and not valid
    assert checks["sections"].actual == (5 - 2) / 2


def test_interior_section_defers_when_one_placement_passes():
    data = yaml.safe_load(INTERIOR_SECTION_YAML)
    line = data["Lines"][0]
    # Chords 5, 2, 5 and 8 m (total 20 m): chord two fits the 2 m section.
    line[SHAPE] = [[0, 0, 0], [5, 0, 0], [7, 0, 0], [12, 0, 0], [20, 0, 0]]
    line[SECTIONS][1][2] = np.int32(1)
    line[CONNECTIONS][1] = ["Fixed", 20, 0, 0]
    result = findings(data)
    assert result["arc_length"].status == "PASS"
    assert result["sections"].status == "NOT_EVALUATED"


def test_omitted_counts_still_require_a_feasible_split(tmp_path):
    data = edited()
    line = data["Lines"][0]
    line[SHAPE] = [[x, 0, 0] for x in (0, 5, 7, 12)]
    line[CONNECTIONS][1] = ["Fixed", 12, 0, 0]
    del line[SECTIONS]
    line["LineType, Length"] = [["pipe", 6], ["pipe", 16]]
    # Both 5 + 7 and 7 + 5 give a 1 m error per 6 m section (C06).
    valid, checks = validate_edits(tmp_path, data, "Length[2]: 6")
    assert checks["arc_length"].status == "PASS"
    assert checks["sections"].status == "FAIL" and not valid
    assert checks["sections"].actual == pytest.approx(1 / 6)
    assert checks["sections"].limit == 0.001

    for first, last in ((5, 7), (7, 5)):
        valid, checks = validate_edits(tmp_path, data, f"Length: [{first}, {last}]")
        assert valid and checks["sections"].status == "NOT_EVALUATED"


@pytest.mark.parametrize("sections, expected", [
    # After the first chord, the middle section can span 2 or 7 m.
    ([["pipe", 5, np.int32(1)], ["pipe", 4], ["pipe", 5]], (4 - 2) / 4),
    # Neither 5 nor 7 m fits the first section. An unreachable middle
    # section cannot replace that discrepancy with its own.
    ([["pipe", 6], ["pipe", 3, np.int32(1)], ["pipe", 5]], (6 - 5) / 6),
])
def test_sparse_count_reports_the_first_impossible_split(sections, expected):
    data = edited()
    line = data["Lines"][0]
    line[SHAPE] = [[x, 0, 0] for x in (0, 5, 7, 12, 14)]
    line[CONNECTIONS][1] = ["Fixed", 14, 0, 0]
    line[SECTIONS] = sections
    result = findings(data)
    assert result["arc_length"].status == "PASS"
    assert result["sections"].status == "FAIL"
    assert result["sections"].actual == pytest.approx(expected)


@pytest.mark.parametrize("targets", [True, False])
def test_adjacent_sections_need_one_common_placement(tmp_path, targets):
    # Chords 5, 2, 5, 2, 5 sum to 19 m. No adjacent pair measures 2, 2.
    # With omitted end counts either offset is possible. With targets the
    # ends take 5/5 = 1 and 10/5 = 2 chords (Orcina, Line data: Structure).
    data = edited()
    line = data["Lines"][0]
    line[SHAPE] = [[x, 0, 0] for x in (0, 5, 7, 12, 14, 19)]
    line[CONNECTIONS][1] = ["Fixed", 19, 0, 0]
    line[SECTIONS] = [["pipe", 5], ["pipe", 2, 1], ["pipe", 2, 1], ["pipe", 10]]
    if targets:
        line[SECTIONS][0].append(1)
        line[SECTIONS][-1].append(2)
        line["TargetSegmentLength"] = [5, None, None, 5]
    valid, checks = validate_edits(tmp_path, data)
    assert checks["arc_length"].status == "PASS"
    assert checks["sections"].status == "FAIL" and not valid
    assert checks["sections"].actual == (5 - 2) / 2


def test_later_section_cannot_move_back_across_an_unknown_count():
    # The first 2 m span needs chord three, the second needs chord four.
    # An intervening section must consume at least one chord of its own.
    data = edited()
    line = data["Lines"][0]
    line[SHAPE] = [[x, 0, 0] for x in (0, 5, 12, 14, 16, 23, 28)]
    line[SECTIONS] = [["pipe", 5], ["pipe", 2, 1], ["pipe", 14],
                      ["pipe", 2, 1], ["pipe", 5]]
    line[CONNECTIONS][1] = ["Fixed", 28, 0, 0]
    result = findings(data)
    assert result["arc_length"].status == "PASS"
    assert result["sections"].status == "FAIL"
    assert result["sections"].actual == (7 - 2) / 2


def test_adjacent_sections_can_share_a_later_placement():
    # The first two chords total 8 m. Chords three and four fit together.
    data = edited()
    line = data["Lines"][0]
    line[SHAPE] = [[x, 0, 0] for x in (0, 5, 8, 10, 12, 17)]
    line[SECTIONS] = [["pipe", 8], ["pipe", 2, np.int32(1)], ["pipe", 2, 1], ["pipe", 5]]
    line[CONNECTIONS][1] = ["Fixed", 17, 0, 0]
    result = findings(data)
    assert result["arc_length"].status == "PASS"
    assert result["sections"].status == "NOT_EVALUATED"


@pytest.mark.parametrize("targets", ["[2, 8]", "[4, 16]"])
def test_targets_cannot_hide_forced_section_lengths(tmp_path, targets):
    # Two positive sections and two chords force one chord apiece.
    # At half-integer ratios the choice of rounding cannot change this.
    data = edited()
    data["Lines"][0][SECTIONS] = [["pipe", 2, 1], ["pipe", 8, 1]]
    valid, checks = validate_edits(tmp_path, data, f"TargetSegmentLength: {targets}")
    assert checks["arc_length"].status == "PASS"
    assert checks["sections"].status == "FAIL" and not valid
    assert checks["sections"].actual == (5 - 2) / 2


@pytest.mark.parametrize("target", [2.5, 3])
def test_targets_require_three_chords_even_with_two_supplied(tmp_path, target):
    # Orcina Structure gives one chord plus 5/2.5 = 2 or 5/3 nearest 2.
    data = edited()
    data["Lines"][0][SECTIONS] = [["pipe", 5, 1], ["pipe", 5, 2]]
    valid, checks = validate_edits(tmp_path, data, f"TargetSegmentLength: [5, {target}]")
    assert checks["arc_length"].status == "PASS"
    assert checks["sections"].status == "FAIL" and not valid
    assert "Node count" in checks["sections"].message


def test_target_without_segment_count_column_overrides_geometry_guess():
    data = edited()
    line = data["Lines"][0]
    del line[SECTIONS]
    line.update(LineType=["pipe", "pipe"], Length=[5, 5],
                TargetSegmentLength=[np.int32(5), np.int32(1)])
    # 5/5 + 5/1 = 6, even without a NumberOfSegments column.
    assert findings(data)["sections"].status == "FAIL"


def test_target_ratio_overflow_is_a_section_failure():
    result = findings(edited(TargetSegmentLength=[5e-324, 5]))
    assert result["sections"].status == "FAIL"
    assert "TargetSegmentLength" in result["sections"].message


@pytest.mark.parametrize("nodes", [[0, 0.3], [0, 0.15, 0.3]])
def test_decimal_half_segment_does_not_impose_a_tie_break(nodes):
    # 0.3/0.2 = 1.5 in decimal, one ulp below 1.5 in binary64.
    data = edited(TargetSegmentLength=[0.2])
    line = data["Lines"][0]
    line[SECTIONS] = [["pipe", 0.3, 0]]
    line[SHAPE] = [[x, 0, 0] for x in nodes]
    line[CONNECTIONS][1] = ["Fixed", 0.3, 0, 0]
    result = findings(data)
    assert result["arc_length"].status == "PASS"
    assert result["sections"].status == "NOT_EVALUATED"


@pytest.mark.parametrize("value", [
    True, np.bool_(False), None, np.ma.masked, np.nan, np.inf, np.timedelta64(1, "s"),
    np.datetime64("2026-12-31"), 1j, "bad", np.int32(1),
])
def test_end_a_edit_uses_existing_column_before_connection_names(value):
    data = edited()
    line = data["Lines"][0]
    del line[CONNECTIONS]
    line.update(ConnectionX=[0, 6], ConnectionY=[0, 8], ConnectionZ=[0, 0],
                EndAY=value, Connection=["Fixed", "Fixed"])
    result = findings(data)
    assert result["end_a"].status == "FAIL"
    assert result["end_a"].actual == (1 if isinstance(value, np.int32) else None)


def test_replacement_resizes_omitted_segment_columns(tmp_path):
    data = edited(TargetSegmentLength=[None, 5])
    valid, checks = validate_edits(tmp_path, data, "LineType, Length: [[pipe, 10]]",
                                   "NumberOfSegments[1]: 2")
    assert checks["sections"].status == "PASS" and valid


@pytest.mark.parametrize("replacement", [
    "Length: [5]", "linetype: [pipe]", "NumberOfSegments: [1]", "TargetSegmentLength: [~]",
])
def test_single_column_replacement_deletes_section_before_edit(tmp_path, replacement):
    data = edited()
    data["Lines"][0][SECTIONS][1][1] = 55
    valid, checks = validate_edits(tmp_path, data, replacement, "Length[2]: 5")
    assert checks["table"].status == "FAIL" and not valid
    assert "Length row 2 is outside the table" in checks["table"].message


def test_single_column_replacement_keeps_only_surviving_cells(tmp_path):
    # One 10 m section with two 5 m chords. The second count is deleted.
    valid, checks = validate_edits(tmp_path, edited(), "Length: [10]", "NumberOfSegments[1]: 2")
    assert valid and checks["sections"].status == "PASS"


@pytest.mark.parametrize("explicit_count", [3, 2])
def test_target_cannot_hide_too_few_chords(tmp_path, explicit_count):
    # The first section needs at least one chord in addition to the explicit ones.
    data = edited()
    data["Lines"][0][SECTIONS][1][2] = explicit_count
    valid, checks = validate_edits(tmp_path, data, "TargetSegmentLength: [5, ~]")
    assert checks["arc_length"].status == "PASS"
    assert checks["sections"].status == "FAIL" and not valid
    assert "Node count" in checks["sections"].message


@pytest.mark.parametrize("targets, expected", [
    ("[~, 8]", (5 - 2) / 2),
    ("[2, ~]", (8 - 5) / 8),
])
def test_target_preserves_explicit_section_at_either_end(tmp_path, targets, expected):
    data = edited()
    data["Lines"][0][SECTIONS] = [["pipe", 2, 1], ["pipe", 8, 1]]
    valid, checks = validate_edits(tmp_path, data, f"TargetSegmentLength: {targets}")
    assert checks["arc_length"].status == "PASS"
    assert checks["sections"].status == "FAIL" and not valid
    assert checks["sections"].actual == expected


def test_explicit_tail_uses_the_last_chord_after_an_unknown_count():
    data = edited(TargetSegmentLength=[2, None])
    line = data["Lines"][0]
    line[SHAPE].insert(1, [1.5, 2, 0])  # Chords now measure 2.5, 2.5 and 5 m.
    line[SECTIONS] = [["pipe", 7.5, 0], ["pipe", 2.5, np.int32(1)]]
    result = findings(data)
    assert result["sections"].status == "FAIL"
    # 7.5/2 = 3.75 rounds to four. With the tail that needs five chords.
    assert "Node count" in result["sections"].message
    # With 7.5/3 = 2.5 the available chords force two before the tail.
    line["TargetSegmentLength"][0] = 3
    result = findings(data)
    assert result["sections"].status == "FAIL"
    assert result["sections"].actual == (5 - 2.5) / 2.5
    line["TargetSegmentLength"][0] = 2
    line[SECTIONS] = [["pipe", 5, 0], ["pipe", 5, 1]]
    assert findings(data)["sections"].status == "NOT_EVALUATED"


def test_only_check_an_interior_section_when_its_boundaries_are_fixed():
    data = edited(TargetSegmentLength=[3, None, 5])
    line = data["Lines"][0]
    line[SECTIONS] = [["pipe", 3, 1], ["pipe", 2, np.int32(1)], ["pipe", 5, 1]]
    # Three sections and three chords force the middle chord to span 5 m.
    line[SHAPE] = [[0, 0, 0], [0, 4, 0], [5, 4, 0], [6, 4, 0]]
    line[CONNECTIONS][1] = ["Fixed", 6, 4, 0]
    result = findings(data)
    assert result["arc_length"].status == "PASS"
    assert result["sections"].status == "FAIL"
    assert result["sections"].actual == (5 - 2) / 2
    # The exact target ratios 3/3 and 5/5 leave no room for a fourth chord.
    line[SHAPE].insert(2, [3, 4, 0])
    result = findings(data)
    assert result["sections"].status == "FAIL"
    assert "Node count" in result["sections"].message


@pytest.mark.parametrize("value", [
    True, np.bool_(False), None, np.ma.masked, np.nan, np.inf, np.timedelta64(1, "s"),
    np.datetime64("2026-12-31"), 1j, "bad", -1,
])
def test_invalid_chord_inputs_are_refused(value):
    for lengths, errors, total in (([value], [0], 5), ([5], [value], 5), ([5], [0], value)):
        with pytest.raises((TypeError, ValueError)):
            _validate_lengths({}, lengths, errors, total, lambda *args: None)


@pytest.mark.parametrize("lengths, errors", [([], []), ([5], []), ([[5]], [[0]])])
def test_each_chord_needs_one_roundoff_bound(lengths, errors):
    with pytest.raises(ValueError, match="one roundoff bound per chord"):
        _validate_lengths({}, lengths, errors, 5, lambda *args: None)


def validate_text(tmp_path, *line_pairs, tail=""):
    """Write one SI line from literal YAML pairs, in the given order."""
    path = tmp_path / "ordered.yml"
    path.write_text("General: {UnitsSystem: SI}\nLines:\n  - Name: L\n"
                    "    StaticsStep1: User specified\n"
                    "    StartingShapeX, StartingShapeY, StartingShapeZ: "
                    "[[0,0,0],[3,4,0],[6,8,0]]\n"
                    "    LineType, Length, NumberOfSegments: [[pipe,5,1],[pipe,5,1]]\n"
                    + "".join(f"    {pair}\n" for pair in line_pairs) + tail)
    result = OrcaFlexYAMLValidator().validate_file(path)
    return result.valid, {f.check: f for f in result.starting_shapes}


TABLE_PAIR = "Connection, ConnectionX, ConnectionY, ConnectionZ: [[Fixed,0,0,0],[Fixed,6,8,0]]"


@pytest.mark.parametrize("key", ["EndBzRelativeTo", "ConnectionzRelativeTo[2]"])
@pytest.mark.parametrize("reference, expected", [
    (".nan", "FAIL"), ("true", "FAIL"), ("Seabed", "NOT_EVALUATED"), ("~", "PASS"),
])
@pytest.mark.parametrize("before", [True, False])
def test_vertical_reference_before_any_connection_column_is_kept(
    tmp_path, key, reference, expected, before,
):
    """r8.1: a line has two ends, so an early reference holds rows 1 and 2."""
    pairs = [f"{key}: {reference}", TABLE_PAIR]
    valid, checks = validate_text(tmp_path, *(pairs if before else pairs[::-1]))
    assert checks["table"].status == "PASS"
    assert checks["end_b"].status == expected
    assert valid == (expected != "FAIL")
    for check in ("end_a", "arc_length", "sections"):
        assert checks[check].status == "PASS"


def test_early_reference_row_three_still_fails_the_table(tmp_path):
    valid, checks = validate_text(tmp_path, "ConnectionzRelativeTo[3]: Seabed", TABLE_PAIR)
    assert checks["table"].status == "FAIL" and not valid


def test_early_nan_reference_keeps_main_failure_for_parallel_columns(tmp_path):
    """r8.1 repro: main reports end B FAIL at 16 - 6 = 10 m; keep a FAIL."""
    valid, checks = validate_text(
        tmp_path, "EndBzRelativeTo: .nan", "ConnectionX: [0, 16]", "ConnectionX[2]: 6",
        "ConnectionY: [0, 8]", "ConnectionZ: [0, 0]", "Connection: [Fixed, Fixed]",
    )
    assert checks["end_b"].status == "FAIL" and not valid


@pytest.mark.parametrize("dependency", ["includefile", "IncludeFile", "BaseFile"])
def test_dependency_survives_a_repeated_lines_section(tmp_path, dependency):
    """r8.2: a second Lines section must not hide an include of the first."""
    pairs = (TABLE_PAIR, f"{dependency}: more.yml")
    _, checks = validate_text(tmp_path, *pairs)
    assert checks["table"].status == "NOT_EVALUATED"
    valid, checks = validate_text(tmp_path, *pairs, tail="Lines:\n  - Name: other\n")
    assert checks["table"].status == "NOT_EVALUATED"
    for check in ("arc_length", "sections", "end_a", "end_b"):
        assert check not in checks


def test_dependency_in_assignments_alone_defers_geometry(model):
    line = model["Lines"][0]
    pairs = list(line.items()) + [("IncludeFile", "more.yml")]
    result = validate_starting_shapes(model, line_assignments=[pairs])
    assert [(f.check, f.status) for f in result] == [("table", "NOT_EVALUATED")]


@pytest.mark.parametrize("reference, expected", [
    (np.nan, "FAIL"), (True, "FAIL"), (np.bool_(True), "FAIL"), (np.ma.masked, "FAIL"),
    (np.timedelta64(1, "s"), "FAIL"), (datetime(2026, 12, 31), "FAIL"), (1j, "FAIL"),
    ("  ", "FAIL"), (None, "PASS"), (np.int32(1), "NOT_EVALUATED"),
])
def test_dict_reference_before_connection_table_is_kept(reference, expected):
    data = edited()
    line = data["Lines"][0]
    table = line.pop(CONNECTIONS)
    line["EndBzRelativeTo"] = reference
    line[CONNECTIONS] = table
    result = statuses(data)
    assert result["end_b"] == expected
    assert result["end_a"] == result["table"] == "PASS"
