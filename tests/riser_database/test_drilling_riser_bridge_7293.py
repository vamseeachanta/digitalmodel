"""Modular-generator bridge for the B01 drilling riser case spec (#7293).

Hand checks (closed form, not a solver result):

* line mass per metre = main-tube steel + 2 x choke/kill effective mass, so
  that OrcaFlex, which adds the mud over the main bore and buoyancy over the
  main OD only, carries the catalogue's total effective mass per metre;
* the B01 tensioner links run from (+-2.8, 0, 25) m on the host to the
  tensioner ring at z = 20 m: link length hypot(2.8, 5) = 5.7341 m, inside
  the 4-8 m segment of the cited SpringLength/SpringTension table, so the
  tension is 2800 + (5.7341 - 4) x 200/4 = 2886.70 kN per unit and the
  tangent stiffness is 50 kN/m; vertical total 4 x 2886.70 x 5 / 5.7341.
"""

import math

import pytest
import yaml

from digitalmodel.riser_database import drilling_riser_bridge as bridge_mod
from digitalmodel.riser_database import drilling_riser_stackups as drs
from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec

ROW = "orcina-b01-drilling-riser"


def _bridge():
    geometry = bridge_mod.source_tensioner_geometry(drs.stackup_row(ROW))
    return {"segment_length_m": 10.0,
            "tensioner_radius_m": geometry["radius_m"],
            "top_elevation_m": geometry["ring_elevation_m"],
            "seabed_normal_stiffness_kn_m_m2": 100.0,
            "seabed_shear_stiffness_kn_m_m2": 10.0}


def test_source_geometry_is_read_from_the_held_example():
    g = bridge_mod.source_tensioner_geometry(drs.stackup_row(ROW))
    assert g == {"radius_m": pytest.approx(2.8, rel=1e-12),
                 "ring_elevation_m": pytest.approx(20.0, rel=1e-12),
                 "riser_base_elevation_m": pytest.approx(-1000.0, rel=1e-12)}


def test_line_type_carries_the_total_effective_mass():
    data = bridge_mod.to_modular_spec(drs.base_case_spec(ROW), bridge=_bridge())
    lt = data["riser"]["line_types"][0]
    row = drs.stackup_row(ROW)
    w = drs.effective_mass_per_length(row)
    od, bore = 0.65, 0.60
    orcaflex_effective = (lt["mass_per_length"] * 1000.0 + 2200.0 * math.pi / 4 * bore**2
                          - 1025.0 * math.pi / 4 * od**2)
    assert orcaflex_effective == pytest.approx(w["total_effective_kg_m"], rel=1e-12)
    assert lt["axial_stiffness"] == pytest.approx(212e9 * math.pi / 4 * (od**2 - bore**2) / 1000)
    assert lt["bending_stiffness"] == pytest.approx(212e9 * math.pi / 64 * (od**4 - bore**4) / 1000)


def test_riser_base_is_the_b01_flex_joint_height_above_the_seabed():
    data = bridge_mod.to_modular_spec(drs.base_case_spec(ROW), bridge=_bridge())
    line = data["riser"]["lines"][0]
    assert line["end_a"]["position"] == [0.0, 0.0, 20.0]
    assert line["end_b"]["type"] == "anchor"
    assert line["end_b"]["position"] == pytest.approx([0.0, 0.0, 20.0])  # 1020 + 20 - 1020
    assert sum(s["length"] for s in line["sections"]) == pytest.approx(1020.0)
    assert line["contents"]["density"] == pytest.approx(2.2)


def test_tensioners_are_linearised_on_the_cited_table_at_the_generated_link_length():
    data = bridge_mod.to_modular_spec(drs.base_case_spec(ROW), bridge=_bridge())
    t = data["riser"]["tensioners"][0]
    length = math.hypot(2.8, 5.0)
    per_unit = 2800.0 + (length - 4.0) * 200.0 / 4.0
    assert per_unit == pytest.approx(2886.70, abs=0.01)
    assert t["count"] == 4
    assert t["stiffness"] == pytest.approx(50.0)
    assert t["damping"] == pytest.approx(5.0)
    assert t["radius"] == pytest.approx(2.8)
    assert t["vessel_z"] == pytest.approx(25.0)
    assert t["total_tension"] == pytest.approx(4 * per_unit * 5.0 / length, rel=1e-12)


def test_generator_writes_the_riser_and_four_tensioner_links(tmp_path):
    data = bridge_mod.to_modular_spec(drs.base_case_spec(ROW), bridge=_bridge())
    ModularModelGenerator.from_spec(ProjectInputSpec(**data)).generate(tmp_path)
    lines = yaml.safe_load((tmp_path / "includes" / "07_riser_lines.yml").read_text())["Lines"]
    assert [line["Name"] for line in lines] == ["Riser"]
    links = yaml.safe_load((tmp_path / "includes" / "08_riser_links.yml").read_text())["Links"]
    assert len(links) == 4


def test_a_varied_depth_without_a_riser_length_is_refused():
    case = drs.expand_matrix(ROW, water_depths_m=[1500.0], mud_densities_kg_m3=[2200.0],
                             wave_heights_m=[1.5])[0]
    with pytest.raises(ValueError, match="riser_length_m"):
        bridge_mod.to_modular_spec(case, bridge=_bridge())


def test_a_link_length_outside_the_cited_table_is_refused():
    b = _bridge()
    b["top_elevation_m"] = 5.0  # link length hypot(2.8, 20) = 20.2 m > 16 m
    with pytest.raises(ValueError, match="outside the cited"):
        bridge_mod.to_modular_spec(drs.base_case_spec(ROW), bridge=b)


@pytest.mark.parametrize("drop", sorted(bridge_mod.BRIDGE_KEYS))
def test_every_bridge_input_is_required(drop):
    b = _bridge()
    del b[drop]
    with pytest.raises(ValueError, match=drop):
        bridge_mod.to_modular_spec(drs.base_case_spec(ROW), bridge=b)


def test_gaps_name_what_the_bridge_does_not_carry():
    text = " ".join(bridge_mod.MODULAR_BRIDGE_GAPS)
    for word in ("slip joint", "choke and kill", "drill string", "flex joint", "static"):
        assert word in text
