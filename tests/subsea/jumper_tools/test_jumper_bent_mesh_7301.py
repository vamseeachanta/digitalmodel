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
