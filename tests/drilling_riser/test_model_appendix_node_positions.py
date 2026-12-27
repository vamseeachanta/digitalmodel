"""C.5 node positions from synthetic snapshots (issue 2153).

Positions are arc length from the line top, s = (sum of lengths above) +
k * segment length, k = 0..count, worked exactly on the decimal text.
Shared end nodes appear once in the line list.
"""

import json

import pytest

from digitalmodel.drilling_riser import model_data_appendix as appendix
from tests.drilling_riser.test_model_data_appendix import build, component


def c5(*components):
    return build(*components)["tables"]["C.5"]


def test_component_and_line_node_positions_are_hand_checked():
    table = c5(component(length_m=1.0, segment_length_m=0.5),
               component("lower", 5, 0, length_m=1.0, segment_length_m=0.25))
    upper, lower = table["rows"]
    assert upper["node_arc_length_from_line_top_m"] == [0.0, 0.5, 1.0]
    # Lower starts at the upper length, 1.0: 1.0, 1.25, 1.5, 1.75, 2.0.
    assert lower["node_arc_length_from_line_top_m"] == [1.0, 1.25, 1.5, 1.75, 2.0]
    assert table["line_node_arc_length_from_line_top_m"] == [
        0.0, 0.5, 1.0, 1.25, 1.5, 1.75, 2.0]
    assert len(table["line_node_arc_length_from_line_top_m"]) == table["line_node_count"]
    assert table["line_node_position_status"] == "CALCULATED"
    assert table["units"]["node_arc_length_from_line_top_m"] == "m"
    json.dumps(table, allow_nan=False)


def test_decimal_steps_land_on_their_decimal_values():
    # 0.1 steps summed in floats give 0.30000000000000004; the exact text is 0.3.
    row = c5(component(length_m=1.1, segment_length_m=0.1))["rows"][0]
    positions = row["node_arc_length_from_line_top_m"]
    assert positions[3] == 0.3 and positions[-1] == 1.1 and len(positions) == 12


def test_unresolved_component_leaves_itself_and_below_not_evaluated():
    table = c5(component(segment_length_m=0.3),
               component("lower", 5, 0, length_m=1.0, segment_length_m=0.5))
    upper, lower = table["rows"]
    assert upper["node_arc_length_from_line_top_m"] is None
    # Lower count resolves, but its start depends on the unresolved component
    # above only through length_m, which is supplied: 5.0, 5.5, 6.0.
    assert lower["node_arc_length_from_line_top_m"] == [5.0, 5.5, 6.0]
    assert table["line_node_arc_length_from_line_top_m"] is None
    assert table["line_node_position_status"] == "NOT_EVALUATED"


@pytest.mark.parametrize("length", [None, 0.0, -0.0])
def test_missing_length_above_leaves_lower_positions_not_evaluated(length):
    table = c5(component(length_m=length),
               component("lower", 5, 0, length_m=1.0, segment_length_m=0.5))
    assert table["rows"][1]["node_arc_length_from_line_top_m"] is None
    assert table["rows"][1]["node_position_reason"]


def test_node_list_budget_is_an_edge(monkeypatch):
    monkeypatch.setattr(appendix, "MAX_LISTED_NODES", 11)
    on_edge = c5(component())  # 5 / 0.5 = 10 segments, 11 nodes: on the budget
    assert len(on_edge["line_node_arc_length_from_line_top_m"]) == 11
    over = c5(component(segment_length_m=0.25))  # 21 nodes: over the budget
    assert over["rows"][0]["node_arc_length_from_line_top_m"] is None
    assert "budget" in over["rows"][0]["node_position_reason"]
    assert over["line_node_position_status"] == "NOT_EVALUATED"
    assert over["line_node_count"] == 21  # the count itself is still reported


def test_tiny_segment_does_not_build_a_huge_list():
    table = c5(component(length_m=1000.0, segment_length_m=1e-6))
    assert table["line_node_count"] == 10**9 + 1
    assert table["rows"][0]["node_arc_length_from_line_top_m"] is None

