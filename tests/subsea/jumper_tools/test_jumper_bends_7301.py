"""Bend radii on rigid jumper family templates (#7301).

Comparators are tangent-arc geometry worked by hand with ``math``: a bend of
radius R through deflection angle theta trims ``R tan(theta / 2)`` from each
adjacent leg and adds an arc of ``R theta``. Dimensions and radii are
synthetic (assumed), not published jumper data.
"""
import math

import pytest

from digitalmodel.subsea.jumper_tools.jumper_cases import (
    bend_geometry,
    expand_cases,
    family_vertices,
    load_families,
)

DIMENSIONS = {"span_m": 30.0, "leg_height_m": 4.0, "horizontal_m": 8.0,
              "dip_m": 2.0, "offset_m": 6.0}
PIPES = [{"name": "j1", "od_m": 0.2731, "wt_m": 0.0183}]


def test_inverted_u_two_right_angle_bends():
    vertices = family_vertices(load_families()["inverted_u"], DIMENSIONS)
    g = bend_geometry(vertices, 1.0)
    assert [b["deflection_deg"] for b in g["bends"]] == pytest.approx([90.0, 90.0])
    assert [b["tangent_length_m"] for b in g["bends"]] == pytest.approx([1.0, 1.0])
    assert [b["arc_length_m"] for b in g["bends"]] == pytest.approx([math.pi / 2] * 2)
    assert g["straight_lengths_m"] == pytest.approx([3.0, 28.0, 3.0])
    # Sharp 4 + 30 + 4 = 38 m; less 4 x 1 m of tangent, plus two quarter arcs.
    assert g["length_m"] == pytest.approx(38.0 - 4.0 + math.pi, rel=1e-12)
    assert g["minimum_straight_m"] == pytest.approx(3.0)


def test_oblique_bend_tangent_and_arc():
    g = bend_geometry([(0.0, 0.0, 0.0), (10.0, 0.0, 0.0), (20.0, 10.0, 0.0)], 2.0)
    (bend,) = g["bends"]
    assert bend["deflection_deg"] == pytest.approx(45.0)
    assert bend["tangent_length_m"] == pytest.approx(2.0 * (math.sqrt(2.0) - 1.0), rel=1e-12)
    assert bend["arc_length_m"] == pytest.approx(2.0 * math.pi / 4.0, rel=1e-12)
    sharp = 10.0 + 10.0 * math.sqrt(2.0)
    assert g["length_m"] == pytest.approx(sharp - 2 * bend["tangent_length_m"] + math.pi / 2, rel=1e-12)


def test_collinear_vertex_is_no_bend():
    g = bend_geometry([(0.0, 0.0, 0.0), (5.0, 0.0, 0.0), (9.0, 0.0, 0.0)], 3.0)
    assert g["bends"][0]["deflection_deg"] == pytest.approx(0.0)
    assert g["bends"][0]["tangent_length_m"] == pytest.approx(0.0)
    assert g["length_m"] == pytest.approx(9.0)


def test_m_dip_fits_at_radius_one_and_not_at_one_and_a_half():
    vertices = family_vertices(load_families()["m"], DIMENSIONS)
    g = bend_geometry(vertices, 1.0)
    assert len(g["bends"]) == 6
    assert g["minimum_straight_m"] == pytest.approx(0.0, abs=1e-12)
    # The 2 m dip legs need 2 x 1.5 m of tangent.
    with pytest.raises(ValueError, match="overlap"):
        bend_geometry(vertices, 1.5)


@pytest.mark.parametrize("bad", [0.0, -1.0, math.nan, True])
def test_bad_radius_refused(bad):
    with pytest.raises(ValueError):
        bend_geometry([(0.0, 0.0, 0.0), (1.0, 0.0, 0.0), (1.0, 1.0, 0.0)], bad)


def test_reversal_refused():
    with pytest.raises(ValueError, match="reverses"):
        bend_geometry([(0.0, 0.0, 0.0), (5.0, 0.0, 0.0), (1.0, 0.0, 0.0)], 0.5)


def test_expand_cases_records_bends_when_radius_given():
    (case,) = expand_cases(families=["inverted_u"], pipes=PIPES, spans_m=[30.0],
                           leg_heights_m=[4.0], bend_radius_m=1.0)
    geometry = case["geometry"]
    assert geometry["bend_radius_m"] == 1.0
    assert geometry["bent_length_m"] == pytest.approx(38.0 - 4.0 + math.pi, rel=1e-12)
    assert geometry["length_m"] == pytest.approx(38.0)
    assert len(geometry["bends"]) == 2
    assert "tangent arcs" in case["method"]


def test_expand_cases_without_radius_is_unchanged():
    (case,) = expand_cases(families=["inverted_u"], pipes=PIPES, spans_m=[30.0],
                           leg_heights_m=[4.0])
    assert "bend_radius_m" not in case["geometry"]
    assert case["method"] == "data/rigid_jumpers family template; mesh_polyline (sharp corners)"
