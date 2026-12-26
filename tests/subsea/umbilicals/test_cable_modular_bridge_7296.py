"""Dynamic power cable case spec to a modular-generator spec (#7296).

Cable properties are COREWIND D3.1 (2020) Table 3.3-2, p. 27, as transcribed
in data/cross_sections/power_cable_source_catalogue.yaml. Comparators use
``math`` only: the inextensible catenary with horizontal touchdown,
``s = sqrt(d (d + 2 H / w))`` and ``X = (H / w) asinh(s w / H)``, and
Archimedes' principle for the submerged mass the line type carries. Bridge
inputs (bending stiffness, coefficients, seabed) are synthetic, assumed
values, not cable data. No OrcaFlex licence is used: the spec is validated
by the schema and written to include files; static equilibrium is not run.
"""

import copy
import math

import pytest
import yaml

from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec
from digitalmodel.subsea.umbilicals import cable_cases

G = 9.80665
BRIDGE = {
    "seawater_density_kg_m3": 1025.0, "bending_stiffness_kn_m2": 10.0,
    "torsional_stiffness_kn_m2": 10.0, "poisson_ratio": 0.5, "drag_coefficient": 1.2,
    "added_mass_coefficient": 1.0, "segment_length_m": 5.0, "seabed_length_m": 100.0,
    "seabed_normal_stiffness_kn_m_m2": 100.0, "seabed_shear_stiffness_kn_m_m2": 100.0,
    "seabed_lateral_friction": 0.5, "seabed_axial_friction": 0.5,
}


def _case(conductor=150, depth=200.0, h=20e3):
    return cable_cases.expand_cases(water_depths_m=[depth], horizontal_tensions_n=[h],
                                    conductors_mm2=[conductor])[0]


def test_spec_is_valid_and_line_length_and_anchor_follow_the_catenary():
    data = cable_cases.to_modular_spec(_case(), bridge=BRIDGE)
    spec = ProjectInputSpec(**data)
    w = 22.4 * G
    s = math.sqrt(200.0 * (200.0 + 2 * 20e3 / w))
    x = 20e3 / w * math.asinh(s * w / 20e3)
    line = spec.riser.lines[0]
    assert line.get_total_length() == pytest.approx(s + 100.0, rel=1e-9)
    assert line.end_b.type.value == "anchor"
    assert line.end_b.position[0] == pytest.approx(x + 100.0, rel=1e-9)
    assert line.end_a.type.value == "vessel" and list(line.end_a.position) == [0.0, 0.0, 0.0]
    top_angle = math.degrees(math.atan2(20e3, w * s))
    assert line.end_a.declination == pytest.approx(180.0 - top_angle, rel=1e-12)
    assert spec.environment.water.depth == 200.0


@pytest.mark.parametrize("conductor, m_air, m_sw, od, ea_mn", [
    (150, 36.5, 22.4, 0.146, 439.0), (800, 72.3, 45.4, 0.192, 830.0)])
def test_line_type_carries_the_catalogue_submerged_mass(conductor, m_air, m_sw, od, ea_mn):
    data = cable_cases.to_modular_spec(_case(conductor), bridge=BRIDGE)
    lt = data["riser"]["line_types"][0]
    assert lt["outer_diameter"] == pytest.approx(od) and lt["inner_diameter"] == 0
    submerged = lt["mass_per_length"] * 1000 - 1025.0 * math.pi / 4 * od**2
    assert submerged == pytest.approx(m_sw, rel=1e-12)
    assert lt["axial_stiffness"] == pytest.approx(ea_mn * 1e3, rel=1e-12)
    assert lt["bending_stiffness"] == 10.0
    assert lt["seabed_lateral_friction"] == 0.5


def test_air_mass_difference_is_reported_not_hidden():
    note = cable_cases.modular_mass_note(_case(150), seawater_density_kg_m3=1025.0)
    # 22.4 + 1025 pi/4 0.146^2 = 39.560 kg/m against 36.5 kg/m in air.
    assert note["line_mass_kg_m"] == pytest.approx(22.4 + 1025 * math.pi / 4 * 0.146**2)
    assert note["source_mass_in_air_kg_m"] == 36.5
    assert note["implied_displaced_density_kg_m3"] == pytest.approx(
        (36.5 - 22.4) / (math.pi / 4 * 0.146**2))


def test_generator_writes_the_cable_line(tmp_path):
    data = cable_cases.to_modular_spec(_case(), bridge=BRIDGE)
    ModularModelGenerator.from_spec(ProjectInputSpec(**data)).generate(tmp_path)
    lines = yaml.safe_load((tmp_path / "includes" / "07_riser_lines.yml").read_text(
        encoding="utf-8"))["Lines"]
    assert [line["Name"] for line in lines] == ["Cable"]


@pytest.mark.parametrize("drop", sorted(BRIDGE))
def test_every_bridge_input_is_required(drop):
    bridge = copy.deepcopy(BRIDGE)
    del bridge[drop]
    with pytest.raises(ValueError, match="no value is defaulted"):
        cable_cases.to_modular_spec(_case(), bridge=bridge)


def test_bridge_gaps_are_named():
    gaps = " ".join(cable_cases.MODULAR_BRIDGE_GAPS)
    assert "bending stiffness" in gaps and "static equilibrium" in gaps and "mass in air" in gaps
