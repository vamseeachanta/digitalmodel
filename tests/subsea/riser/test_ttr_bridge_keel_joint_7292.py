# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""#7292 slice: keel-joint rotational stiffness written into ``to_modular_spec``.

:func:`digitalmodel.subsea.riser.ttr_keel_spring.solve_ttr_keel_spring`
models a hinged keel joint (``keel_joint="hinge"``) with a linear rotational
spring ``k_r`` (N.m/rad, zero is the free joint). The bridge writes that
hinge as two lines joined at the keel: ``TTR`` from the riser top to the keel
node and ``TTR_Lower`` from the keel node to the wellhead, whose End A is a
``line`` connection to the End B of ``TTR`` with end bending stiffness
``k_r`` (kN.m/rad). Comparators are the written lengths, weights and rows
against the continuous line of the same case. Inputs are the synthetic
values of ``test_ttr_bridge_keel_guide_7292.py`` (assumed, not catalogue
rows). No OrcaFlex licence is used, so OrcaFlex statics of the hinge are not
established.
"""
from __future__ import annotations

import math

import pytest
import yaml

from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec
from digitalmodel.subsea.riser import ttr_cases

OD, WT = 0.27305, 0.020244
RISER = {
    "outer_diameter_m": OD, "wall_thickness_m": WT, "inner_strings": [],
    "steel_density_kg_m3": 7850.0, "youngs_modulus_pa": 207.0e9,
    "contents_density_kg_m3": 800.0,
}
CRITERIA = {"minimum_tension_factor": 1.3, "stroke_capacity_m": 7.5}
BASIS = "synthetic generic 10.75 in casing; assumed values, not a design"
BRIDGE = {
    "drag_coefficient": 1.2, "added_mass_coefficient": 1.0, "poisson_ratio": 0.3,
    "segment_length_m": 10.0, "tensioner_count": 4, "tensioner_stiffness_kn_per_m": 500.0,
    "tensioner_radius_m": 3.0, "tensioner_height_m": 8.0,
    "seabed_normal_stiffness_kn_m_m2": 100.0, "seabed_shear_stiffness_kn_m_m2": 100.0,
}
DEPTH, TOP_Z, OFFSET = 1000.0, 20.0, 40.0
LENGTH = DEPTH + TOP_Z
ZK = 800.0
KEEL = {"elevation_m": ZK, "lateral_stiffness_kn_per_m": 1.0e5, "link_length_m": 2.0}
JOINT = {"length_m": 20.0, "base_wall_thickness_m": 0.050, "section_count": 4,
         "wellhead_bending_stiffness_kn_m_per_rad": 1.0e6}
KR = 2.5e4  # kN.m/rad, synthetic
HINGE = dict(KEEL, keel_joint_rotational_stiffness_kn_m_per_rad=KR)


def _case():
    return ttr_cases.ttr_case(
        host_type="spar", water_depth_m=DEPTH, top_elevation_m=TOP_Z,
        seawater_density_kg_m3=1025.0, tension_factor=1.5, top_offset_m=OFFSET,
        current_load_n_per_m=0.0, riser=RISER, criteria=CRITERIA, basis=BASIS)


def _spec(guide, joint=JOINT):
    return ttr_cases.to_modular_spec(_case(), bridge=BRIDGE, stress_joint=joint, keel_guide=guide)


def _length(line):
    return sum(s["length"] for s in line["sections"])


def test_hinge_splits_the_line_at_the_keel():
    upper, lower = _spec(HINGE)["riser"]["lines"]
    assert upper["name"] == "TTR" and lower["name"] == "TTR_Lower"
    assert _length(upper) == pytest.approx(LENGTH - ZK, rel=1e-12)
    assert _length(lower) == pytest.approx(ZK, rel=1e-12)


def test_lower_line_hangs_from_the_upper_end_b_with_the_rotational_stiffness():
    upper, lower = _spec(HINGE)["riser"]["lines"]
    end_a = lower["end_a"]
    assert end_a["type"] == "line" and end_a["name"] == "TTR"
    assert end_a["z_relative_to"] == "End B" and end_a["position"] == [0.0, 0.0, 0.0]
    assert end_a["declination"] == 0
    assert end_a["bending_stiffness"] == KR
    # The upper End B is free at the host centre; the wellhead end is unchanged.
    assert upper["end_b"]["type"] == "free"
    assert upper["end_b"]["position"] == pytest.approx(
        [OFFSET, 0.0, ZK - DEPTH], rel=1e-12)
    continuous = _spec(KEEL)["riser"]["lines"][0]
    assert lower["end_b"] == continuous["end_b"]


def test_hinge_keeps_the_sections_weight_and_tension_of_the_continuous_line():
    hinged, continuous = _spec(HINGE)["riser"], _spec(KEEL)["riser"]
    rows = [(s["line_type"], s["length"]) for line in hinged["lines"] for s in line["sections"]]
    cont = continuous["lines"][0]["sections"]
    # Both models have a casing boundary at the keel and the same joint steps.
    assert rows[0] == ("ttr_casing", pytest.approx(LENGTH - ZK, rel=1e-12))
    assert rows[1] == ("ttr_casing", pytest.approx(ZK - JOINT["length_m"], rel=1e-12))
    assert rows == [(s["line_type"], s["length"]) for s in cont]
    assert hinged["tensioners"] == continuous["tensioners"]
    assert hinged["links"] == continuous["links"]


def test_zero_stiffness_is_the_free_hinge():
    _, lower = _spec(dict(KEEL, keel_joint_rotational_stiffness_kn_m_per_rad=0.0))["riser"]["lines"]
    assert lower["end_a"]["bending_stiffness"] == 0.0


def test_hinge_without_stress_joint_has_one_casing_section_each():
    upper, lower = _spec(HINGE, joint=None)["riser"]["lines"]
    assert [s["line_type"] for s in upper["sections"] + lower["sections"]] == ["ttr_casing"] * 2
    assert lower["end_b"] == {"type": "anchor", "position": [0.0, 0.0, 0.0], "declination": 180}


def test_without_the_key_the_line_stays_continuous():
    assert [line["name"] for line in _spec(KEEL)["riser"]["lines"]] == ["TTR"]


@pytest.mark.parametrize("value", [-1.0, math.nan, math.inf])
def test_rotational_stiffness_out_of_range_is_refused(value):
    with pytest.raises(ValueError):
        _spec(dict(KEEL, keel_joint_rotational_stiffness_kn_m_per_rad=value))


@pytest.mark.parametrize("stiffness, torsion", [(KR, "Yes"), (0.0, "No")])
def test_parent_takes_child_moments_only_for_a_sprung_hinge(tmp_path, stiffness, torsion):
    # Orcina web help, Object connections, line as parent.
    data = _spec(dict(KEEL, keel_joint_rotational_stiffness_kn_m_per_rad=stiffness))
    ModularModelGenerator.from_spec(ProjectInputSpec(**data)).generate(tmp_path)
    lines = yaml.safe_load((tmp_path / "includes" / "07_riser_lines.yml").read_text("utf-8"))["Lines"]
    assert next(line for line in lines if line["Name"] == "TTR")["IncludeTorsion"] == torsion


def test_generator_writes_the_keel_hinge(tmp_path):
    data = _spec(dict(HINGE, clearance_m=0.05))
    ModularModelGenerator.from_spec(ProjectInputSpec(**data)).generate(tmp_path)
    lines = yaml.safe_load((tmp_path / "includes" / "07_riser_lines.yml").read_text("utf-8"))["Lines"]
    by_name = {line["Name"]: line for line in lines}
    assert list(by_name) == ["TTR", "TTR_Lower"]
    conn_key = next(k for k in by_name["TTR_Lower"] if k.startswith("Connection, "))
    stiff_key = next(k for k in by_name["TTR_Lower"] if k.startswith("ConnectionxBendingStiffness"))
    assert by_name["TTR_Lower"][conn_key][0] == ["TTR", 0.0, 0.0, 0.0, 0, 0, 0, None, "End B"]
    # Connection table units in UJME2-15108968, p. 38, Fig. 1 (kN.m/degree).
    per_degree = by_name["TTR_Lower"][stiff_key][0][0]
    assert per_degree == pytest.approx(436.332313, abs=1e-6)
    assert per_degree * math.degrees(0.01) == pytest.approx(250.0)


def test_bridge_gaps_carry_the_keel_joint_stiffness():
    gaps = " ".join(ttr_cases.MODULAR_BRIDGE_GAPS)
    assert "the keel-joint rotational stiffness and" not in gaps
    assert "keel_joint_rotational_stiffness_kn_m_per_rad" in gaps


def test_hinge_has_no_initial_preload():
    spec = _spec(HINGE)["riser"]
    keel = spec["lines"][0]["end_b"]["position"]
    for link in spec["links"]:
        a = link["connections"][0]
        host = [OFFSET + a["x"], a["y"], a["z"]]
        assert math.dist(keel, host) == pytest.approx(KEEL["link_length_m"])
