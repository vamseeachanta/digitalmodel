# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""#7292 slice: the tapered stress joint in the TTR modular-generator bridge.

The joint keeps the riser bore and tapers its wall linearly from the base
wall at the wellhead to the riser wall at the joint top, as in
:mod:`digitalmodel.subsea.riser.ttr_stress_joint`. The bridge writes it as
``section_count`` stepped sections, each at the taper wall of its midpoint.
Comparators use ``math`` only (annulus areas, Archimedes' principle,
``T_top = TF sum(w_i L_i)``). Inputs are synthetic screening values
(assumed), the generic 10.75 in casing class of the other #7292 tests; they
are not catalogue rows. No OrcaFlex licence is used.
"""
from __future__ import annotations

import copy
import math

import pytest
import yaml

from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec
from digitalmodel.subsea.riser import ttr_cases

G = 9.80665
OD, WT = 0.27305, 0.020244
BORE = OD - 2 * WT
E = 207.0e9
RISER = {
    "outer_diameter_m": OD, "wall_thickness_m": WT, "inner_strings": [],
    "steel_density_kg_m3": 7850.0, "youngs_modulus_pa": E,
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
JOINT = {"length_m": 20.0, "base_wall_thickness_m": 0.050, "section_count": 4,
         "wellhead_bending_stiffness_kn_m_per_rad": 1.0e6}


def _case():
    return ttr_cases.ttr_case(
        host_type="tlp", water_depth_m=1000.0, top_elevation_m=20.0,
        seawater_density_kg_m3=1025.0, tension_factor=1.5, top_offset_m=40.0,
        current_load_n_per_m=0.0, riser=RISER, criteria=CRITERIA, basis=BASIS)


def _w(od: float) -> float:
    """Submerged weight per length of a casing of outer diameter ``od`` and bore BORE."""
    steel = math.pi / 4 * (od**2 - BORE**2)
    return G * (7850 * steel + 800 * math.pi / 4 * BORE**2 - 1025 * math.pi / 4 * od**2)


def _walls():
    # Section k (1 at the wellhead) spans z in [(k-1) Lj/n, k Lj/n]; wall at the midpoint.
    n, tb = JOINT["section_count"], JOINT["base_wall_thickness_m"]
    return [tb + (WT - tb) * (k - 0.5) / n for k in range(1, n + 1)]


def test_joint_is_written_as_stepped_sections_below_the_uniform_riser():
    data = ttr_cases.to_modular_spec(_case(), bridge=BRIDGE, stress_joint=JOINT)
    line = data["riser"]["lines"][0]
    names = [s["line_type"] for s in line["sections"]]
    assert names == ["ttr_casing", "ttr_stress_joint_4", "ttr_stress_joint_3",
                     "ttr_stress_joint_2", "ttr_stress_joint_1"]
    lengths = [s["length"] for s in line["sections"]]
    assert lengths == pytest.approx([1000.0, 5.0, 5.0, 5.0, 5.0])
    types = {lt["name"]: lt for lt in data["riser"]["line_types"]}
    for k, t in enumerate(_walls(), start=1):
        lt = types[f"ttr_stress_joint_{k}"]
        od = BORE + 2 * t
        assert lt["inner_diameter"] == pytest.approx(BORE, rel=1e-12)
        assert lt["outer_diameter"] == pytest.approx(od, rel=1e-12)
        mass = lt["mass_per_length"] * 1000 + 800 * math.pi / 4 * BORE**2
        assert G * (mass - 1025 * math.pi / 4 * od**2) == pytest.approx(_w(od), rel=1e-12)
        assert lt["axial_stiffness"] == pytest.approx(
            E * math.pi / 4 * (od**2 - BORE**2) / 1000, rel=1e-12)
        assert lt["bending_stiffness"] == pytest.approx(
            E * math.pi / 64 * (od**4 - BORE**4) / 1000, rel=1e-12)
    # Walls step up towards the wellhead.
    assert _walls()[0] > _walls()[-1] > WT
    assert line["end_b"]["bending_stiffness"] == 1.0e6
    ProjectInputSpec(**data)


def test_tensioner_target_is_tf_times_the_written_line_weight():
    data = ttr_cases.to_modular_spec(_case(), bridge=BRIDGE, stress_joint=JOINT)
    weight = _w(OD) * 1000.0 + 1025 * G * math.pi * OD**2 / 4 * 20 + sum(_w(BORE + 2 * t) * 5.0 for t in _walls())
    assert data["riser"]["tensioners"][0]["total_tension"] == pytest.approx(
        1.5 * weight / 1000, rel=1e-12)


def test_generator_writes_every_joint_section(tmp_path):
    data = ttr_cases.to_modular_spec(_case(), bridge=BRIDGE, stress_joint=JOINT)
    ModularModelGenerator.from_spec(ProjectInputSpec(**data)).generate(tmp_path)
    text = (tmp_path / "includes" / "07_riser_lines.yml").read_text(encoding="utf-8")
    lines = yaml.safe_load(text)["Lines"]
    assert [line["Name"] for line in lines] == ["TTR"]
    for k in range(1, 5):
        assert f"ttr_stress_joint_{k}" in text


def test_without_a_joint_the_bridge_is_unchanged():
    plain = ttr_cases.to_modular_spec(_case(), bridge=BRIDGE)
    assert plain == ttr_cases.to_modular_spec(_case(), bridge=BRIDGE, stress_joint=None)
    assert [s["line_type"] for s in plain["riser"]["lines"][0]["sections"]] == ["ttr_casing"]
    assert "bending_stiffness" not in plain["riser"]["lines"][0]["end_b"]


@pytest.mark.parametrize("drop", sorted(JOINT))
def test_every_joint_input_is_required(drop):
    joint = copy.deepcopy(JOINT)
    del joint[drop]
    with pytest.raises(ValueError, match="no value is defaulted"):
        ttr_cases.to_modular_spec(_case(), bridge=BRIDGE, stress_joint=joint)


@pytest.mark.parametrize("key, value, match", [
    ("length_m", 1020.0, "shorter than the riser"),
    ("base_wall_thickness_m", 0.010, "below the riser wall"),
    ("section_count", 0, "positive integer"),
    ("section_count", True, "positive integer"),
    ("wellhead_bending_stiffness_kn_m_per_rad", -1.0, "not be negative"),
])
def test_bad_joint_inputs_are_refused(key, value, match):
    joint = {**JOINT, key: value}
    with pytest.raises(ValueError, match=match):
        ttr_cases.to_modular_spec(_case(), bridge=BRIDGE, stress_joint=joint)


def test_bridge_gaps_name_the_stepped_joint_and_the_keel():
    gaps = " ".join(ttr_cases.MODULAR_BRIDGE_GAPS)
    assert "stepped" in gaps and "keel" in gaps
