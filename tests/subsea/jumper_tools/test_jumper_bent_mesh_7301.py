"""Bends in the jumper FE mesh: tangent arcs in place of sharp corners (#7301).

Comparators are tangent-arc geometry worked by hand with ``math``: a bend of
radius R through deflection angle theta starts ``R tan(theta / 2)`` before the
vertex, ends the same distance after it, and n equal chords of the arc have
total length ``2 n R sin(theta / (2 n))``. Dimensions and radii are synthetic
(assumed), not published jumper data.
"""
import math

import pytest

from digitalmodel.subsea.jumper_tools.jumper_cases import (
    bend_geometry,
    expand_cases,
    mesh_bent_centreline,
)

L_SHAPE = [(0.0, 0.0, 0.0), (3.0, 0.0, 0.0), (3.0, 4.0, 0.0)]


def test_right_angle_bend_nodes_lie_on_the_arc():
    mesh = mesh_bent_centreline(L_SHAPE, 1.0, elements_per_straight=2, elements_per_bend=6)
    # Straight 0-2 m (2 elements), arc (6), straight 1-4 m (2): 10 elements, 11 nodes.
    assert len(mesh.elements) == 10
    assert len(mesh.nodes_m) == 11
    assert mesh.nodes_m[2] == pytest.approx((2.0, 0.0, 0.0), abs=1e-12)
    assert mesh.nodes_m[8] == pytest.approx((3.0, 1.0, 0.0), abs=1e-12)
    centre = (2.0, 1.0, 0.0)
    for node in mesh.nodes_m[2:9]:
        assert math.dist(node, centre) == pytest.approx(1.0, abs=1e-12)
    assert mesh.nodes_m[-1] == pytest.approx((3.0, 4.0, 0.0), abs=1e-12)


def test_chord_length_matches_hand_value_and_converges_to_bent_length():
    theta = math.pi / 2
    for n in (4, 16, 64):
        mesh = mesh_bent_centreline(L_SHAPE, 1.0, elements_per_straight=1, elements_per_bend=n)
        assert sum(mesh.chord_lengths_m) == pytest.approx(
            2.0 + 3.0 + 2 * n * math.sin(theta / (2 * n)), rel=1e-12)
    bent = bend_geometry(L_SHAPE, 1.0)["length_m"]
    fine = mesh_bent_centreline(L_SHAPE, 1.0, elements_per_straight=1, elements_per_bend=256)
    assert sum(fine.chord_lengths_m) == pytest.approx(bent, rel=1e-5)


def test_out_of_plane_bend_keeps_radius_and_tangency():
    # 60 deg bend in a tilted plane; R 2 m, so the tangent length is 2 tan(30 deg).
    v = [(0.0, 0.0, 0.0), (5.0, 0.0, 0.0), (5.0 + 2.5, 0.0, 2.5 * math.sqrt(3.0))]
    mesh = mesh_bent_centreline(v, 2.0, elements_per_straight=1, elements_per_bend=8)
    t = 2.0 * math.tan(math.radians(30.0))
    start, end = mesh.nodes_m[1], mesh.nodes_m[9]
    assert start == pytest.approx((5.0 - t, 0.0, 0.0), abs=1e-12)
    assert end == pytest.approx((5.0 + t * 0.5, 0.0, t * math.sqrt(3.0) / 2), abs=1e-12)
    centre = (5.0 - t, 0.0, 2.0)
    for node in mesh.nodes_m[1:10]:
        assert math.dist(node, centre) == pytest.approx(2.0, abs=1e-12)
        assert node[1] == 0.0


def test_straight_through_vertex_and_full_tangent_leg():
    # Collinear interior vertex: no arc. Square corner legs of exactly 2R: the
    # straight between the two bends is zero long and gets no element.
    straight = mesh_bent_centreline([(0, 0, 0), (1, 0, 0), (3, 0, 0)], 1.0,
                                    elements_per_straight=1, elements_per_bend=4)
    assert [n[0] for n in straight.nodes_m] == pytest.approx([0.0, 1.0, 3.0])
    u = mesh_bent_centreline([(0, 0, 0), (0, 0, 2), (2, 0, 2), (2, 0, 0)], 1.0,
                             elements_per_straight=1, elements_per_bend=4)
    assert len(u.elements) == 1 + 4 + 4 + 1
    assert min(u.chord_lengths_m) > 0


def test_overlapping_bends_are_refused():
    with pytest.raises(ValueError, match="overlap"):
        mesh_bent_centreline([(0, 0, 0), (0, 0, 2), (1, 0, 2), (1, 0, 0)], 1.0,
                             elements_per_straight=1, elements_per_bend=4)


def test_expand_cases_meshes_bends_when_asked():
    common = dict(families=["inverted_u"], pipes=[{"name": "j1", "od_m": 0.2731, "wt_m": 0.0183}],
                  spans_m=[30.0], leg_heights_m=[4.0], bend_radius_m=1.0)
    sharp = expand_cases(**common)[0]
    bent = expand_cases(**common, elements_per_bend=6)[0]
    # Two bends of six chords each: 3 straights + 12 arc elements + 1 node.
    assert sharp["geometry"]["mesh_node_count"] == 4
    assert bent["geometry"]["mesh_node_count"] == 16
    assert bent["method"].endswith("; mesh: tangent arcs, 6 chords per bend")
    with pytest.raises(ValueError, match="bend_radius_m"):
        expand_cases(**{**common, "bend_radius_m": None}, elements_per_bend=6)


def test_nearly_collinear_vertex_gets_no_arc_and_no_division_by_zero():
    # (1, 2, 19) lies on the line from the origin to (2, 4, 38); rounding gives
    # a deflection angle too small to fix a bend plane (#8304 review).
    vertices = [(0.0, 0.0, 0.0), (1.0, 2.0, 19.0), (2.0, 4.0, 38.0)]
    mesh = mesh_bent_centreline(vertices, 1.0, elements_per_straight=2, elements_per_bend=4)
    assert len(mesh.elements) == 4
    assert mesh.nodes_m[2] == pytest.approx(vertices[1], abs=1e-9)
    assert mesh.nodes_m[-1] == pytest.approx(vertices[-1], abs=1e-12)
    assert sum(mesh.chord_lengths_m) == pytest.approx(2 * math.sqrt(366.0), rel=1e-12)


def test_short_straight_far_from_the_origin_is_kept():
    # A 0.5 m straight at x = 1e9 m: the skip tolerance must follow the leg
    # length, not the coordinate size (#8304 review).
    vertices = [(1e9, 0.0, 0.0), (1e9 + 0.5, 0.0, 0.0)]
    mesh = mesh_bent_centreline(vertices, 1.0, elements_per_straight=2, elements_per_bend=2)
    assert len(mesh.elements) == 2
    assert mesh.nodes_m[0] == (1e9, 0.0, 0.0)
    assert mesh.nodes_m[-1] == (1e9 + 0.5, 0.0, 0.0)
    assert sum(mesh.chord_lengths_m) == pytest.approx(0.5, rel=1e-12)


def test_bend_far_from_the_origin_keeps_its_short_straights():
    # The L shape shifted by 1e9 m in x: same element count as at the origin.
    shift = 1e9
    shifted = [(x + shift, y, z) for x, y, z in L_SHAPE]
    mesh = mesh_bent_centreline(shifted, 1.0, elements_per_straight=2, elements_per_bend=6)
    assert len(mesh.elements) == 10
    assert mesh.nodes_m[-1] == shifted[-1]


def test_touching_tangent_arcs_far_from_the_origin_need_no_zero_length_straight():
    # Square U: two 90 deg bends of R 1 m on a 2 m middle leg meet tangent to
    # tangent, so the middle straight has zero length. Rotated 0.1 rad in XY
    # and shifted by 1e9 m, rounding of the coordinates (about 1e-7 m) exceeds
    # 1e-9 of the leg; the skip tolerance must also cover the coordinate size
    # (#8331 review, thread r5059856368). Hand count: straight 1 m (4), arc (4),
    # no straight, arc (4), straight 1 m (4) = 16 elements.
    c, s = math.cos(0.1), math.sin(0.1)
    shift = 1e9
    square_u = [(0.0, 0.0, 0.0), (0.0, 2.0, 0.0), (2.0, 2.0, 0.0), (2.0, 0.0, 0.0)]
    vertices = [(c * x - s * y + shift, s * x + c * y + shift, z) for x, y, z in square_u]
    mesh = mesh_bent_centreline(vertices, 1.0, elements_per_straight=4, elements_per_bend=4)
    assert len(mesh.elements) == 16
    assert mesh.nodes_m[-1] == pytest.approx(vertices[-1], abs=1e-6)
    assert sum(mesh.chord_lengths_m) == pytest.approx(
        2.0 + 2 * 8 * math.sin(math.pi / 16), rel=1e-6)


def test_one_metre_straight_at_1e15_m_is_kept():
    # The coordinate allowance applies only where the analytic straight is
    # zero; a 1 m leg at z = 1e15 m keeps its two elements (#8382 review).
    vertices = [(0.0, 0.0, 1e15), (1.0, 0.0, 1e15)]
    mesh = mesh_bent_centreline(vertices, 1.0, elements_per_straight=2, elements_per_bend=2)
    assert len(mesh.elements) == 2
    assert mesh.nodes_m[1] == (0.5, 0.0, 1e15)
    assert sum(mesh.chord_lengths_m) == pytest.approx(1.0, rel=1e-12)


@pytest.mark.parametrize("n", [4, 6])
def test_projected_survey_keeps_straight_vertex_and_one_quarter_circle(n):
    local = [(0, 0, 0), (0.07, 0.30, 0), (0.14, 0.60, 0), (0.14, 0.60, -2)]
    survey = [(x + 700000, y + 9000000, z) for x, y, z in local]
    expected = 2 * math.hypot(0.07, 0.30) + 2 - 0.30 + 0.30 * n * math.sin(math.pi / (4 * n))
    for points in (local, survey):
        mesh = mesh_bent_centreline(points, 0.15, elements_per_straight=1, elements_per_bend=n)
        assert len(mesh.nodes_m) == n + 4
        assert mesh.nodes_m[1] == points[1]
        assert sum(mesh.chord_lengths_m) == pytest.approx(expected, abs=1e-8)
