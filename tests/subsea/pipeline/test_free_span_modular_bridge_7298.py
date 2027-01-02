"""Free-span case spec to a modular-generator spec (#7298).

Comparators use ``math`` only: the steel ring area and second moment,
Archimedes' principle for the submerged weight the line type carries, the
first-order unstretched length ``L0 = L / (1 + S / EA)`` and the Euler load
``pi^2 EI / L^2`` of a pinned-pinned beam. Pipe sizes, densities, gaps,
currents and bridge inputs are synthetic, assumed values. No OrcaFlex licence
is used: the spec is validated by the schema and written to include files;
static equilibrium is not run.
"""

import copy
import math

import pytest
import yaml

from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec
from digitalmodel.subsea.pipeline.free_span import span_cases

G = 9.80665
OD, WT = 0.3239, 0.0159
BRIDGE = {
    "torsional_stiffness_kn_m2": 10.0, "poisson_ratio": 0.3, "drag_coefficient": 1.2,
    "added_mass_coefficient": 1.0, "segment_length_m": 1.0,
    "seabed_normal_stiffness_kn_m_m2": 100.0, "seabed_shear_stiffness_kn_m_m2": 100.0,
    "seabed_lateral_friction": 0.5, "seabed_axial_friction": 0.5,
}
PIPE = {"name": "p12", "od_m": OD, "wt_m": WT}
COATED = {**PIPE, "name": "p12c", "coatings": [
    {"name": "3LPP", "thickness_m": 0.003, "density_kgm3": 900.0},
    {"name": "concrete", "thickness_m": 0.05, "density_kgm3": 3040.0}]}


def _case(pipe=PIPE, span=40.0, gap=0.5, current=0.6, force=0.0, bc="pinned-pinned",
          depth=100.0, sea_states=None):
    return span_cases.expand_cases(
        pipes=[pipe], span_lengths_m=[span], gaps_m=[gap], current_velocities_ms=[current],
        water_depth_m=depth, effective_axial_force_n=force, boundary_condition=bc,
        sea_states=sea_states)[0]


def _ring(d_out, d_in):
    return math.pi / 4 * (d_out**2 - d_in**2)


def test_spec_is_valid_and_the_span_sits_between_pinned_anchors():
    data = span_cases.to_modular_spec(_case(), bridge=BRIDGE)
    spec = ProjectInputSpec(**data)
    line = spec.riser.lines[0]
    assert line.end_a.type.value == "anchor" and line.end_b.type.value == "anchor"
    # Centreline height above the seabed: gap + OD / 2.
    assert line.end_a.position == [0.0, 0.0, pytest.approx(0.5 + OD / 2, rel=1e-12)]
    assert line.end_b.position == [40.0, 0.0, pytest.approx(0.5 + OD / 2, rel=1e-12)]
    assert line.end_a.bending_stiffness == 0 and line.end_b.bending_stiffness == 0
    assert line.get_total_length() == pytest.approx(40.0, rel=1e-12)
    assert spec.environment.water.depth == 100.0
    assert spec.environment.water.density == pytest.approx(1.025)


def test_line_type_carries_steel_stiffness_and_the_case_submerged_weight():
    case = _case(pipe=COATED)
    lt = span_cases.to_modular_spec(case, bridge=BRIDGE)["riser"]["line_types"][0]
    d_in = OD - 2 * WT
    d1, d2 = OD + 0.006, OD + 0.006 + 0.1
    mass = (_ring(OD, d_in) * 7850 + math.pi / 4 * d_in**2 * 900
            + _ring(d1, OD) * 900 + _ring(d2, d1) * 3040)
    assert lt["outer_diameter"] == pytest.approx(d2, rel=1e-12) and lt["inner_diameter"] == 0
    assert lt["mass_per_length"] * 1000 == pytest.approx(mass, rel=1e-12)
    submerged = (lt["mass_per_length"] * 1000 - 1025 * math.pi / 4 * d2**2) * G
    assert submerged == pytest.approx(span_cases.submerged_weight_n_per_m(case), rel=1e-12)
    ei = 207e9 * math.pi / 64 * (OD**4 - d_in**4)
    assert lt["bending_stiffness"] == pytest.approx(ei / 1e3, rel=1e-12)
    assert lt["axial_stiffness"] == pytest.approx(207e9 * _ring(OD, d_in) / 1e3, rel=1e-12)


@pytest.mark.parametrize("force", [250e3, -150e3])
def test_unstretched_length_sets_the_axial_strain_force_to_the_case_force(force):
    line = span_cases.to_modular_spec(_case(force=force), bridge=BRIDGE)["riser"]["lines"][0]
    ea = 207e9 * _ring(OD, OD - 2 * WT)
    assert line["sections"][0]["length"] == pytest.approx(40.0 / (1 + force / ea), rel=1e-12)


def test_compression_at_or_past_the_euler_load_is_refused():
    ei = 207e9 * math.pi / 64 * (OD**4 - (OD - 2 * WT) ** 4)
    with pytest.raises(ValueError, match="Euler"):
        span_cases.to_modular_spec(_case(force=-1.001 * math.pi**2 * ei / 40.0**2),
                                   bridge=BRIDGE)


def test_current_is_cross_flow_and_a_sea_state_is_written_as_jonswap():
    data = span_cases.to_modular_spec(
        _case(sea_states=[{"hs_m": 4.0, "tp_s": 9.0}]), bridge=BRIDGE)
    env = data["environment"]
    assert env["current"] == {"speed": 0.6, "direction": 90.0}
    assert env["waves"]["type"] == "jonswap" and env["waves"]["height"] == 4.0
    assert env["waves"]["tp"] == 9.0 and env["waves"]["direction"] == 90.0
    phi = 9.0 / math.sqrt(4.0)
    assert env["raw_properties"]["WaveTrains"][0]["WaveGamma"] == pytest.approx(
        math.exp(5.75 - 1.15 * phi), rel=1e-12)
    ProjectInputSpec(**data)


def test_case_without_sea_state_writes_no_waves():
    assert "waves" not in span_cases.to_modular_spec(_case(), bridge=BRIDGE)["environment"]


@pytest.mark.parametrize("bc", ["fixed-fixed", "fixed-pinned"])
def test_other_boundary_conditions_are_not_established(bc):
    with pytest.raises(ValueError, match="not established"):
        span_cases.to_modular_spec(_case(bc=bc), bridge=BRIDGE)


def test_case_without_water_depth_is_refused():
    with pytest.raises(ValueError, match="water_depth_m"):
        span_cases.to_modular_spec(_case(depth=None), bridge=BRIDGE)


@pytest.mark.parametrize("drop", sorted(BRIDGE))
def test_every_bridge_input_is_required(drop):
    bridge = copy.deepcopy(BRIDGE)
    del bridge[drop]
    with pytest.raises(ValueError, match="no value is defaulted"):
        span_cases.to_modular_spec(_case(), bridge=bridge)


def test_generator_writes_the_span_line(tmp_path):
    data = span_cases.to_modular_spec(_case(), bridge=BRIDGE)
    ModularModelGenerator.from_spec(ProjectInputSpec(**data)).generate(tmp_path)
    lines = yaml.safe_load((tmp_path / "includes" / "07_riser_lines.yml").read_text(
        encoding="utf-8"))["Lines"]
    assert [line["Name"] for line in lines] == ["Span"]


def test_bridge_gaps_are_named():
    gaps = " ".join(span_cases.MODULAR_BRIDGE_GAPS)
    assert "static equilibrium" in gaps and "sag" in gaps and "soil" in gaps
    assert "external-pressure" in gaps


def test_impossible_poisson_ratio():
    with pytest.raises(ValueError, match="poisson_ratio"):
        span_cases.to_modular_spec(_case(), bridge=dict(BRIDGE, poisson_ratio=.6))
