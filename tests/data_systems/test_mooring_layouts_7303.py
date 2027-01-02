# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Turret and CALM mooring layouts (#7303).

Layout numbers here are generic examples, not design values. Geometry is
checked against hand values: a 3 x 3 turret with 5 deg spacing and first
cluster at 0 deg has legs at 355, 0, 5, 115, 120, 125, 235, 240, 245 deg; a
fairlead on a 7 m chain table about a turret 60 m forward at azimuth 120 deg
is at (60 + 7 cos 120, 7 sin 120) = (56.5, 6.0622) m.
Chain and rope properties are those cited in test_mooring_composite_legs_7303
(R4 studless 76 mm MBL 6,001.31 kN, DNV-OS-E302 Ch.2 Sec.2 Table C1;
polyester 76 mm MBL 1,779.008 kN, MoorPy MoorProps_default.yaml).
"""

import math

import pytest

from digitalmodel.data_systems import mooring_layouts as layouts
from digitalmodel.data_systems import mooring_rope_cases as rope
from digitalmodel.parametrics.case_spec import validate_case_spec

TURRET = {"turret_x_m": 60.0, "n_clusters": 3, "legs_per_cluster": 3,
          "first_cluster_azimuth_deg": 0.0, "cluster_spacing_deg": 5.0,
          "anchor_radius_m": 1500.0, "fairlead_radius_m": 7.0, "fairlead_z_m": -15.0}
CALM = {"n_clusters": 3, "legs_per_cluster": 2, "first_cluster_azimuth_deg": 30.0,
        "cluster_spacing_deg": 10.0, "anchor_radius_m": 350.0, "fairlead_radius_m": 6.0,
        "fairlead_z_m": -4.0}
SEA_STATES = [{"theory": "jonswap", "hs_m": hs, "tp_s": tp, "heading_deg": 180.0}
              for hs, tp in ((2.0, 8.0), (4.0, 10.0), (6.0, 12.0))]


def _turret_leg(rope_material="polyester", rope_d=76.0):
    return [rope.chain_segment("R4", 76.0, "studless", length_m=150.0),
            rope.rope_segment(rope_material, rope_d, length_m=1500.0),
            rope.chain_segment("R4", 76.0, "studless", length_m=100.0)]


def _calm_leg():
    return [rope.chain_segment("R4", 76.0, "studless", length_m=400.0)]


def test_cluster_azimuths_match_hand_values():
    az = layouts.cluster_azimuths(n_clusters=3, legs_per_cluster=3,
                                  first_cluster_azimuth_deg=0.0, cluster_spacing_deg=5.0)
    assert az == pytest.approx([355.0, 0.0, 5.0, 115.0, 120.0, 125.0, 235.0, 240.0, 245.0])


def test_one_leg_per_cluster_is_symmetric():
    az = layouts.cluster_azimuths(n_clusters=4, legs_per_cluster=1,
                                  first_cluster_azimuth_deg=45.0)
    assert az == pytest.approx([45.0, 135.0, 225.0, 315.0])


@pytest.mark.parametrize("spacing", [40.0, 60.0])
def test_overlapping_clusters_are_refused(spacing):
    # 3 legs at 60 deg span 120 deg = the pitch of 3 clusters.
    with pytest.raises(ValueError, match="overlap"):
        layouts.cluster_azimuths(n_clusters=3, legs_per_cluster=3 if spacing == 60 else 4,
                                 first_cluster_azimuth_deg=0.0, cluster_spacing_deg=spacing)


def test_clustered_legs_need_a_spacing():
    with pytest.raises(ValueError, match="positive"):
        layouts.cluster_azimuths(n_clusters=3, legs_per_cluster=2,
                                 first_cluster_azimuth_deg=0.0)


@pytest.mark.parametrize("bad", [0, 2.5, True, None, -1])
def test_cluster_counts_must_be_positive_integers(bad):
    with pytest.raises((ValueError, TypeError)):
        layouts.cluster_azimuths(n_clusters=bad, legs_per_cluster=1,
                                 first_cluster_azimuth_deg=0.0)


def test_turret_places_fairleads_and_anchors_about_the_turret():
    case = layouts.turret_case(_turret_leg(), water_depth_m=800.0, **TURRET)
    validate_case_spec(case)
    lines = case["structure"]["lines"]
    assert len(lines) == 9
    leg5 = lines[4]  # cluster 2, centre leg, azimuth 120 deg
    c, s = math.cos(math.radians(120.0)), math.sin(math.radians(120.0))
    assert leg5["fairlead"]["position_m"] == pytest.approx([60 + 7 * c, 7 * s, -15.0])
    assert leg5["fairlead"]["position_m"][:2] == pytest.approx([56.5, 6.0622], abs=1e-4)
    assert leg5["anchor"]["position_m"] == pytest.approx([60 + 1500 * c, 1500 * s, -800.0])
    assert leg5["fairlead"]["vessel"] == "Host"
    comps = case["components"]
    assert [c["cluster"] for c in comps] == [1, 1, 1, 2, 2, 2, 3, 3, 3]
    assert comps[4]["leg_azimuth_deg"] == pytest.approx(120.0)
    assert comps[0]["leg_azimuth_deg"] == pytest.approx(355.0)
    assert comps[0]["turret_position_m"] == [60.0, 0.0]
    assert comps[0]["layout"] == "turret"
    assert "turret at x = 60 m" in case["basis"]["statement"]
    assert case["basis"]["status"] == "synthetic"


def test_every_turret_leg_has_the_same_radial_reach():
    case = layouts.turret_case(_turret_leg(), water_depth_m=800.0, **TURRET)
    for line in case["structure"]["lines"]:
        (xa, ya, _), (xf, yf, _) = line["anchor"]["position_m"], line["fairlead"]["position_m"]
        assert math.hypot(xa - xf, ya - yf) == pytest.approx(1500.0 - 7.0)
        assert math.hypot(xa - 60.0, ya) == pytest.approx(1500.0)


def test_turret_bridges_to_the_modular_generator():
    spec = layouts.to_orcaflex(layouts.turret_case(_turret_leg(), water_depth_m=800.0,
                                                   **TURRET))
    assert len(spec.mooring.lines) == 9
    segs = spec.mooring.lines[0].segments
    assert [s.type.value for s in segs] == ["chain", "polyester", "chain"]
    assert segs[0].breaking_load == pytest.approx(6001.31, abs=0.01)
    assert segs[1].breaking_load == pytest.approx(1779.008)
    fl = spec.mooring.lines[4].fairlead
    assert fl.vessel == "Host"
    assert list(fl.position) == pytest.approx([56.5, 6.0622, -15.0], abs=1e-4)


def test_turret_leg_shorter_than_reach_is_refused():
    short = [rope.chain_segment("R4", 76.0, "studless", length_m=500.0)]
    with pytest.raises(ValueError, match="shorter than"):
        layouts.turret_case(short, water_depth_m=800.0, **TURRET)


def test_calm_case_writes_the_buoy_as_host_and_records_gaps():
    case = layouts.calm_case(_calm_leg(), water_depth_m=100.0, **CALM)
    validate_case_spec(case)
    assert case["structure"]["vessel"]["name"] == "CALM buoy"
    az = [c["leg_azimuth_deg"] for c in case["components"]]
    assert az == pytest.approx([25.0, 35.0, 145.0, 155.0, 265.0, 275.0])
    first = case["structure"]["lines"][0]
    c, s = math.cos(math.radians(25.0)), math.sin(math.radians(25.0))
    assert first["fairlead"]["position_m"] == pytest.approx([6 * c, 6 * s, -4.0])
    assert first["fairlead"]["vessel"] == "CALM buoy"
    assert first["anchor"]["position_m"] == pytest.approx([350 * c, 350 * s, -100.0])
    assert case["components"][0]["buoy_model"].startswith("not established")
    spec = layouts.to_orcaflex(case)
    assert len(spec.mooring.lines) == 6


def test_worked_turret_matrix_is_three_depths_by_two_legs_by_three_sea_states():
    legs = {"chain-poly76-chain": _turret_leg("polyester", 76.0),
            "chain-wire32-chain": _turret_leg("wire", 32.0)}
    cases = layouts.expand_layout_matrix("turret", legs=legs,
                                         water_depths_m=[400.0, 600.0, 800.0],
                                         sea_states=SEA_STATES, **TURRET)
    assert len(cases) == 3 * 2 * 3 == 18
    assert len({c["case_id"] for c in cases}) == 18
    assert all(c["load_case"]["type"] == "dynamic" for c in cases)
    specs = [layouts.to_orcaflex(c) for c in cases]
    assert {s.environment.water.depth for s in specs} == {400.0, 600.0, 800.0}


def test_static_calm_matrix_and_unknown_layout():
    cases = layouts.expand_layout_matrix("calm", legs={"chain76": _calm_leg()},
                                         water_depths_m=[80.0, 100.0], **CALM)
    assert [c["load_case"]["type"] for c in cases] == ["static", "static"]
    with pytest.raises(ValueError, match="layout must be one of"):
        layouts.expand_layout_matrix("spar", legs={"a": _calm_leg()}, water_depths_m=[80.0])


def test_spread_case_is_unchanged_by_the_layout_extension():
    one = rope.rope_segment("wire", 32, length_m=1000.0)
    case = rope.spread_case(one, water_depth_m=200.0, n_legs=4, first_azimuth_deg=45.0,
                            anchor_radius_m=900.0, fairlead_radius_m=40.0,
                            fairlead_z_m=-10.0)
    assert case["basis"]["statement"].startswith("generic 4-leg spread layout, not a design")
    assert case["structure"]["lines"][1]["anchor"]["position_m"] == pytest.approx(
        [900 * math.cos(math.radians(135)), 900 * math.sin(math.radians(135)), -200.0])
