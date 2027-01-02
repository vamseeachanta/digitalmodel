# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""#7292 slice: TTR case spec to a modular-generator (OrcaFlex) spec.

Comparators use ``math`` only: steel areas and second moments of the
annulus, Archimedes' principle for the submerged weight that the generated
line type carries, and ``T_top = TF w L`` for the target tensioner tension.
All riser and bridge inputs are synthetic screening values (assumed), the
same generic 10.75 in casing class as test_ttr_cases_7292.py; they are not
catalogue rows. No OrcaFlex licence is used: the spec is validated by the
schema and written to include files, and static equilibrium is not run.
"""
from __future__ import annotations

import copy
import math

import pytest
import yaml

from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator
from digitalmodel.solvers.orcaflex.modular_generator.builders.riser_links_builder import (
    RiserLinksBuilder,
)
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec
from digitalmodel.subsea.riser import ttr_cases

G = 9.80665
OD, WT = 0.27305, 0.020244
TUBING = ((0.1143, 0.00688),)
E = 207.0e9
RISER = {
    "outer_diameter_m": OD, "wall_thickness_m": WT, "inner_strings": TUBING,
    "steel_density_kg_m3": 7850.0, "youngs_modulus_pa": E,
    "contents_density_kg_m3": 800.0,
}
CRITERIA = {"minimum_tension_factor": 1.3, "stroke_capacity_m": 7.5}
BASIS = "synthetic generic 10.75 in casing with 4.5 in tubing; assumed values, not a design"
BRIDGE = {
    "drag_coefficient": 1.2, "added_mass_coefficient": 1.0, "poisson_ratio": 0.3,
    "segment_length_m": 10.0, "tensioner_count": 4, "tensioner_stiffness_kn_per_m": 500.0,
    "tensioner_radius_m": 3.0, "tensioner_height_m": 8.0,
    "seabed_normal_stiffness_kn_m_m2": 100.0, "seabed_shear_stiffness_kn_m_m2": 100.0,
}


def _ann(d, t):
    return math.pi / 4 * (d**2 - (d - 2 * t) ** 2)


def _w() -> float:
    steel = _ann(OD, WT) + _ann(*TUBING[0])
    contents = math.pi / 4 * (OD - 2 * WT) ** 2 - _ann(*TUBING[0])
    return G * (7850 * steel + 800 * contents - 1025 * math.pi / 4 * OD**2)


def _case(**kw):
    args = dict(host_type="spar", water_depth_m=1000.0, top_elevation_m=20.0,
                seawater_density_kg_m3=1025.0, tension_factor=1.5, top_offset_m=40.0,
                current_load_n_per_m=0.0, riser=RISER, criteria=CRITERIA, basis=BASIS)
    args.update(kw)
    return ttr_cases.ttr_case(**args)


def test_bridge_spec_is_valid_and_keeps_the_case_geometry():
    data = ttr_cases.to_modular_spec(_case(), bridge=BRIDGE)
    spec = ProjectInputSpec(**data)
    line = spec.riser.lines[0]
    assert spec.environment.water.depth == 1000.0
    assert spec.environment.water.density == pytest.approx(1.025)
    assert line.get_total_length() == pytest.approx(1020.0)
    assert list(line.end_a.position) == [40.0, 0.0, 20.0]
    assert line.end_a.type.value == "free"
    assert line.end_b.type.value == "anchor"
    assert list(spec.riser.vessel.position) == [40.0, 0.0, 0.0]
    assert data["metadata"]["name"] == _case()["case_id"]


def test_line_type_carries_the_screen_submerged_weight_and_steel_stiffness():
    data = ttr_cases.to_modular_spec(_case(), bridge=BRIDGE)
    lt = data["riser"]["line_types"][0]
    bore = OD - 2 * WT
    assert lt["outer_diameter"] == OD and lt["inner_diameter"] == pytest.approx(bore)
    # OrcaFlex adds contents density x bore area; the line mass makes the sum
    # equal the screen's steel + contents mass with the tubing in the bore.
    mass = lt["mass_per_length"] * 1000 + 800 * math.pi / 4 * bore**2
    submerged = G * (mass - 1025 * math.pi / 4 * OD**2)
    assert submerged == pytest.approx(_w(), rel=1e-12)
    assert lt["axial_stiffness"] == pytest.approx(E * _ann(OD, WT) / 1000, rel=1e-12)
    ei = E * math.pi / 64 * (OD**4 - bore**4) / 1000
    assert lt["bending_stiffness"] == pytest.approx(ei, rel=1e-12)
    assert lt["torsional_stiffness"] == pytest.approx(ei / 1.3, rel=1e-12)
    assert lt["poisson_ratio"] == 0.3 and lt["drag_coefficient"] == 1.2


def test_tensioner_vertical_tension_equals_the_screen_top_tension():
    data = ttr_cases.to_modular_spec(_case(), bridge=BRIDGE)
    spec = ProjectInputSpec(**data)
    units = RiserLinksBuilder.tensioner_geometry(spec.riser.tensioners[0], spec.riser)
    assert len(units) == 4
    vertical = sum(u["tension"] * 8.0 / u["length"] for u in units)
    assert vertical == pytest.approx(1.5 * (_w() * 1020.0 + 1025 * G * math.pi * OD**2 / 4 * 20) / 1000, rel=1e-12)
    assert ttr_cases.run_ttr_case(_case())["top_tension_n"] / 1000 == pytest.approx(vertical)


def test_tensioner_case_uses_the_nominal_tension_factor():
    tensioner = {"arrangement": "push_up", "nominal_gas_pressure_pa": 10.0e6,
                 "gas_volume_m3": 2.0, "polytropic_exponent": 1.4}
    case = _case(tensioner=tensioner, host_set_down_m=1.0)
    data = ttr_cases.to_modular_spec(case, bridge=BRIDGE)
    assert data["riser"]["tensioners"][0]["total_tension"] == pytest.approx(
        1.5 * (_w() * 1020.0 + 1025 * G * math.pi * OD**2 / 4 * 20) / 1000, rel=1e-12)


def test_generator_writes_line_type_line_and_tensioner_links(tmp_path):
    data = ttr_cases.to_modular_spec(_case(), bridge=BRIDGE)
    ModularModelGenerator.from_spec(ProjectInputSpec(**data)).generate(tmp_path)
    inc = tmp_path / "includes"
    links = yaml.safe_load((inc / "08_riser_links.yml").read_text(encoding="utf-8"))["Links"]
    assert [link["Name"] for link in links] == [f"Tensioner_{i}" for i in range(1, 5)]
    lines = yaml.safe_load((inc / "07_riser_lines.yml").read_text(encoding="utf-8"))["Lines"]
    assert [line["Name"] for line in lines] == ["TTR"]


@pytest.mark.parametrize("drop", sorted(BRIDGE))
def test_every_bridge_input_is_required(drop):
    bridge = copy.deepcopy(BRIDGE)
    del bridge[drop]
    with pytest.raises(ValueError, match="no value is defaulted"):
        ttr_cases.to_modular_spec(_case(), bridge=bridge)


def test_current_load_is_refused_rather_than_dropped():
    with pytest.raises(ValueError, match="current_load_n_per_m"):
        ttr_cases.to_modular_spec(_case(current_load_n_per_m=50.0), bridge=BRIDGE)


def test_bridge_gaps_are_named():
    gaps = " ".join(ttr_cases.MODULAR_BRIDGE_GAPS)
    assert "static equilibrium" in gaps and "stress joint" in gaps and "keel" in gaps
