# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""#7292 slice: keel-guide radial clearance written into ``to_modular_spec``.

The spring keel-guide solver
(:func:`digitalmodel.subsea.riser.ttr_keel_spring.solve_ttr_keel_spring`)
takes a radial gap ``c`` between riser and guide: no guide force while the
riser is within ``c`` of the host point, then ``K (|u| - c)``. The bridge
writes the gap as an OrcaFlex nonlinear spring on each of the four links:
zero tension for link lengths from ``r - c`` up to ``2 r`` and a compression
of slope ``K`` below ``r - c``. For an in-line riser displacement ``u`` the
link towards the motion is ``r - |u|`` long and the opposed one ``r + |u|``,
so the pair carries ``K max(|u| - c, 0)``, the solver's guide force. With
``c = 0`` it is ``K |u|``, the linear pair's force. Comparators use ``math``
and linear interpolation of the written rows only. Inputs are the synthetic
values of ``test_ttr_bridge_keel_guide_7292.py`` (assumed, not catalogue
rows). No OrcaFlex licence is used, so OrcaFlex statics of the gap are not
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
KEEL = {"elevation_m": 800.0, "lateral_stiffness_kn_per_m": 1.0e5, "link_length_m": 2.0}
JOINT = {"length_m": 20.0, "base_wall_thickness_m": 0.050, "section_count": 4,
         "wellhead_bending_stiffness_kn_m_per_rad": 1.0e6}


def _case(host_type="spar"):
    return ttr_cases.ttr_case(
        host_type=host_type, water_depth_m=DEPTH, top_elevation_m=TOP_Z,
        seawater_density_kg_m3=1025.0, tension_factor=1.5, top_offset_m=OFFSET,
        current_load_n_per_m=0.0, riser=RISER, criteria=CRITERIA, basis=BASIS)


CLEARANCE = 0.05  # m, synthetic
GUIDE = dict(KEEL, clearance_m=CLEARANCE)
K, R = KEEL["lateral_stiffness_kn_per_m"], KEEL["link_length_m"]
# Expected rows, flattened: [length (m), tension (kN)] x 3.
TABLE = [0.0, -K * (R - CLEARANCE), R - CLEARANCE, 0.0, 2.0 * R, 0.0]


def _flat(rows):
    return [v for row in rows for v in row]


def _links(guide):
    data = ttr_cases.to_modular_spec(_case(), bridge=BRIDGE, keel_guide=guide)
    return [link for link in data["riser"]["links"] if link["name"].startswith("KeelGuide")]


def _tension(rows, length):
    """Linear interpolation of a [length, tension] table inside its range."""
    for (l0, t0), (l1, t1) in zip(rows, rows[1:]):
        if l0 <= length <= l1:
            return t0 + (t1 - t0) * (length - l0) / (l1 - l0)
    raise AssertionError(f"length {length} outside the written table")


def test_clearance_is_written_as_a_dead_band_table_on_every_link():
    for link in _links(GUIDE):
        assert link["link_type"] == "spring_damper"
        assert "stiffness" not in link and "unstretched_length" not in link
        assert _flat(link["length_tension"]) == pytest.approx(TABLE, rel=1e-12)


@pytest.mark.parametrize("u", [0.0, 0.03, CLEARANCE, 0.08, 0.5, 1.5])
def test_opposed_pair_gives_the_solver_guide_force(u):
    near, _, far, _ = _links(GUIDE)  # links at 0 and 180 degrees
    # The riser moves u towards the host point of the 0-degree link.
    push = -_tension(near["length_tension"], R - u) + _tension(far["length_tension"], R + u)
    assert push == pytest.approx(K * max(u - CLEARANCE, 0.0), rel=1e-12, abs=1e-9)


def test_off_axis_contact_follows_a_circular_arc():
    links = _links(GUIDE)

    def tensions(x, y):
        values = []
        for link in links:
            anchor = link["connections"][0]
            length = math.hypot(anchor["x"] - x, anchor["y"] - y)
            values.append(_tension(link["length_tension"], length))
        return values

    assert tensions(0.0505, 0.0)[0] == pytest.approx(-50.0)
    assert tensions(0.0505, 0.05) == [0.0] * 4
    onset = R - math.sqrt((R - CLEARANCE)**2 - 0.05**2)
    assert onset == pytest.approx(0.050641131, abs=1e-9)
    assert tensions(onset + 1e-6, 0.05)[0] < 0
    assert "circular arcs" in " ".join(ttr_cases.MODULAR_BRIDGE_GAPS)


def test_zero_clearance_table_matches_the_linear_pair():
    near, _, far, _ = _links(dict(KEEL, clearance_m=0.0))
    for u in (0.01, 0.2, 1.0):
        push = -_tension(near["length_tension"], R - u) + _tension(far["length_tension"], R + u)
        assert push == pytest.approx(K * u, rel=1e-12)


def test_without_clearance_the_links_stay_linear():
    for link in _links(KEEL):
        assert link["stiffness"] == pytest.approx(K / 2.0)
        assert link.get("length_tension") is None


@pytest.mark.parametrize("value", [-0.01, R, 3.0, float("nan")])
def test_clearance_out_of_range_is_refused(value):
    with pytest.raises(ValueError):
        _links(dict(KEEL, clearance_m=value))


def test_generator_writes_the_nonlinear_spring(tmp_path):
    data = ttr_cases.to_modular_spec(_case(), bridge=BRIDGE, stress_joint=JOINT, keel_guide=GUIDE)
    ModularModelGenerator.from_spec(ProjectInputSpec(**data)).generate(tmp_path)
    links = yaml.safe_load((tmp_path / "includes" / "08_riser_links.yml").read_text("utf-8"))["Links"]
    guide = links[0]
    assert guide["Name"] == "KeelGuide_1" and guide["LinearSpring"] == "No"
    assert _flat(guide["SpringLength, SpringTension"]) == pytest.approx(TABLE, rel=1e-12)


def test_bridge_gaps_no_longer_list_clearance_as_not_carried():
    gaps = " ".join(ttr_cases.MODULAR_BRIDGE_GAPS)
    assert "guide clearance, friction" not in gaps
    assert "friction" in gaps and "keel-joint" in gaps
