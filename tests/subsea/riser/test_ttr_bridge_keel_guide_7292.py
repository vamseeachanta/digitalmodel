# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""#7292 slice: the spar keel guide in the TTR modular-generator bridge.

The screen :func:`digitalmodel.subsea.riser.ttr_keel.screen_ttr_keel_guide`
holds the riser at the host offset at ``z_k`` above the wellhead. The bridge
writes that support as four horizontal linear spring/damper links from the
host, at the keel elevation, to the riser node at arc length ``L - z_k`` from
End A, at 0, 90, 180 and 270 degrees, each of unstretched length equal to the
link length, so a centred guide has no preload. Two opposed links
give the caller's lateral stiffness ``K`` in each horizontal direction:
``sum k_i cos^2(a_i) = 2 (K / 2) = K``. Comparators use ``math`` only.
Inputs are synthetic screening values (assumed), the generic 10.75 in casing
class of the other #7292 tests; they are not catalogue rows. No OrcaFlex
licence is used.
"""
from __future__ import annotations

import copy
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
KEEL = {"elevation_m": 800.0, "lateral_stiffness_kn_per_m": 1.0e5, "link_length_m": 2.0}
JOINT = {"length_m": 20.0, "base_wall_thickness_m": 0.050, "section_count": 4,
         "wellhead_bending_stiffness_kn_m_per_rad": 1.0e6}


def _case(host_type="spar"):
    return ttr_cases.ttr_case(
        host_type=host_type, water_depth_m=DEPTH, top_elevation_m=TOP_Z,
        seawater_density_kg_m3=1025.0, tension_factor=1.5, top_offset_m=OFFSET,
        current_load_n_per_m=0.0, riser=RISER, criteria=CRITERIA, basis=BASIS)


def _guide_links(data):
    return [link for link in data["riser"]["links"] if link["name"].startswith("KeelGuide")]


def test_keel_guide_is_four_links_from_the_host_at_the_keel_to_the_riser_node():
    data = ttr_cases.to_modular_spec(_case(), bridge=BRIDGE, keel_guide=KEEL)
    links = _guide_links(data)
    assert [link["name"] for link in links] == [f"KeelGuide_{i}" for i in range(1, 5)]
    r, keel_z = KEEL["link_length_m"], KEEL["elevation_m"] - DEPTH
    for i, link in enumerate(links):
        a = math.radians(90.0 * i)
        host, riser = link["connections"]
        assert link["link_type"] == "spring_damper"
        assert host["object_name"] == "Host"
        assert (host["x"], host["y"], host["z"]) == pytest.approx(
            (r * math.cos(a), r * math.sin(a), keel_z), abs=1e-12)
        assert riser == {"object_name": "TTR", "x": 0.0, "y": 0.0,
                         "z": pytest.approx(LENGTH - KEEL["elevation_m"]),
                         "z_relative_to": "End A"}
        assert link["unstretched_length"] == pytest.approx(r)


def test_opposed_links_give_the_lateral_stiffness_in_each_direction():
    links = _guide_links(ttr_cases.to_modular_spec(_case(), bridge=BRIDGE, keel_guide=KEEL))
    for axis in ("x", "y"):
        k = sum(link["stiffness"] * (link["connections"][0][axis] / KEEL["link_length_m"]) ** 2
                for link in links)
        assert k == pytest.approx(KEEL["lateral_stiffness_kn_per_m"], rel=1e-12)


def test_keel_guide_spec_is_valid_and_generator_writes_the_links(tmp_path):
    data = ttr_cases.to_modular_spec(_case(), bridge=BRIDGE, stress_joint=JOINT, keel_guide=KEEL)
    ModularModelGenerator.from_spec(ProjectInputSpec(**data)).generate(tmp_path)
    text = (tmp_path / "includes" / "08_riser_links.yml").read_text(encoding="utf-8")
    links = yaml.safe_load(text)["Links"]
    names = [link["Name"] for link in links]
    assert names == [f"KeelGuide_{i}" for i in range(1, 5)] + [f"Tensioner_{i}" for i in range(1, 5)]
    guide = links[0]
    assert guide["LinkType"] == "Spring/Damper" and guide["LinearSpring"] == "Yes"
    assert guide["Stiffness"] == pytest.approx(KEEL["lateral_stiffness_kn_per_m"] / 2)


@pytest.mark.parametrize("joint", [None, JOINT])
def test_off_mesh_guide_is_a_section_boundary_in_the_generated_line(tmp_path, joint):
    case = _case()
    case["load_case"]["top_offset_m"] = 0.0
    guide = dict(KEEL, elevation_m=796.0)
    data = ttr_cases.to_modular_spec(case, bridge=BRIDGE, stress_joint=joint, keel_guide=guide)
    ModularModelGenerator.from_spec(ProjectInputSpec(**data)).generate(tmp_path)
    includes = tmp_path / "includes"
    line, = yaml.safe_load((includes / "07_riser_lines.yml").read_text("utf-8"))["Lines"]
    rows = line["LineType, Length, TargetSegmentLength"]
    # Section ends are nodes regardless of rounding to whole segments.
    assert rows[0] == ["ttr_casing", 224.0, 10.0]
    assert sum(row[1] for row in rows) == LENGTH
    links = yaml.safe_load((includes / "08_riser_links.yml").read_text("utf-8"))["Links"]
    for link in links[:4]:
        host, node = link["Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionzRelativeTo"]
        assert node == ["TTR", 0.0, 0.0, rows[0][1], "End A"]
        dz = TOP_Z - node[3] - host[3]
        assert math.hypot(host[1], host[2], dz) == link["UnstretchedLength"] == 2.0


def test_submerged_top_bounds_the_guide_arc_length():
    case = _case()
    case["structure"]["top_elevation_m"] = -10.0
    with pytest.raises(ValueError, match="elevation_m"):
        ttr_cases.to_modular_spec(case, bridge=BRIDGE, keel_guide=dict(KEEL, elevation_m=995.0))
    data = ttr_cases.to_modular_spec(case, bridge=BRIDGE, keel_guide=dict(KEEL, elevation_m=990.0))
    assert _guide_links(data)[0]["connections"][1]["z"] == 0.0
    assert [s["length"] for s in data["riser"]["lines"][0]["sections"]] == [990.0]
    hinge = dict(KEEL, elevation_m=990.0, keel_joint_rotational_stiffness_kn_m_per_rad=0.0)
    with pytest.raises(ValueError, match="upper span"):
        ttr_cases.to_modular_spec(case, bridge=BRIDGE, keel_guide=hinge)


def test_without_a_keel_guide_no_link_is_written():
    data = ttr_cases.to_modular_spec(_case(), bridge=BRIDGE)
    assert data["riser"].get("links", []) == []


def test_a_tlp_has_no_keel_guide():
    with pytest.raises(ValueError, match="spar"):
        ttr_cases.to_modular_spec(_case("tlp"), bridge=BRIDGE, keel_guide=KEEL)


@pytest.mark.parametrize("drop", sorted(KEEL))
def test_every_keel_guide_input_is_required(drop):
    keel = copy.deepcopy(KEEL)
    del keel[drop]
    with pytest.raises(ValueError, match="no value is defaulted"):
        ttr_cases.to_modular_spec(_case(), bridge=BRIDGE, keel_guide=keel)


@pytest.mark.parametrize("key, value", [
    ("elevation_m", 0.0), ("elevation_m", -5.0), ("elevation_m", DEPTH),
    ("elevation_m", LENGTH), ("lateral_stiffness_kn_per_m", 0.0),
    ("link_length_m", 0.0), ("elevation_m", float("nan")),
])
def test_keel_guide_values_out_of_range_are_refused(key, value):
    keel = dict(KEEL, **{key: value})
    with pytest.raises(ValueError):
        ttr_cases.to_modular_spec(_case(), bridge=BRIDGE, keel_guide=keel)


def test_keel_guide_must_be_above_the_stress_joint():
    keel = dict(KEEL, elevation_m=JOINT["length_m"])
    with pytest.raises(ValueError, match="stress joint"):
        ttr_cases.to_modular_spec(_case(), bridge=BRIDGE, stress_joint=JOINT, keel_guide=keel)


def test_bridge_gaps_name_what_the_keel_guide_leaves_out():
    gaps = " ".join(ttr_cases.MODULAR_BRIDGE_GAPS)
    assert "keel joint (spar keel guide) is not carried" not in gaps
    assert "keel guide" in gaps and "clearance" in gaps and "friction" in gaps
