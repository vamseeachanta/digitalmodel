"""On-bottom stability case spec to a modular-generator spec (#7297).

Comparators use ``math`` only: the steel ring area and second moment,
Archimedes' principle for the submerged weight the line type carries (F109
Sec. 1.5 gravity, 9.81 m/s2), and the JONSWAP gamma rule
``exp(5.75 - 1.15 Tp / sqrt(Hs))`` for ``3.6 < Tp / sqrt(Hs) < 5``. Pipe
sizes, densities, loads and bridge inputs are synthetic, assumed values. The
Gulf of Mexico set is the cited row of ``data/regional_metocean`` (API
Bulletin 2INT-MET, May 2007, Table 4.5.1-1A: Hs 13.1 m, Tp 15.1 s). No
OrcaFlex licence is used: the spec is validated by the schema and written to
include files; static equilibrium is not run.
"""

import copy
import math

import numpy as np
import pytest
import yaml

from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec
from digitalmodel.subsea.on_bottom_stability import stability_cases as sc

G_F109 = 9.81
OD, WT, COAT = 0.3239, 0.0127, 0.05
RHO_S, RHO_C, RHO_W = 7850.0, 3040.0, 1025.0
BRIDGE = {
    "steel_youngs_modulus_pa": 207e9, "torsional_stiffness_kn_m2": 10.0,
    "poisson_ratio": 0.3, "drag_coefficient": 1.2, "added_mass_coefficient": 1.0,
    "line_length_m": 100.0, "segment_length_m": 1.0,
    "seabed_normal_stiffness_kn_m_m2": 100.0, "seabed_shear_stiffness_kn_m_m2": 100.0,
    "seabed_axial_friction": 0.5,
}
LOADS = [{"name": "l1", "peak_horizontal_n_per_m": 500.0, "peak_lift_n_per_m": 200.0}]


def _case(soil="clay", content=0.0, depth=50.0, hydrodynamic_sets=None):
    return sc.expand_cases(
        pipes=[{"name": "p324", "od_m": OD, "wt_m": WT}], coating_thicknesses_m=[COAT],
        soils=[soil], peak_load_sets=LOADS, table="3-5", steel_density_kgm3=RHO_S,
        coating_density_kgm3=RHO_C, content_density_kgm3=content,
        water_density_kgm3=RHO_W, pipe_coating="concrete",
        water_depth_m=None if hydrodynamic_sets else depth,
        hydrodynamic_sets=hydrodynamic_sets)[0]


def _ring(d_out, d_in):
    return math.pi / 4 * (d_out**2 - d_in**2)


def test_spec_is_valid_and_the_pipe_rests_on_the_seabed():
    data = sc.to_modular_spec(_case(), bridge=BRIDGE)
    spec = ProjectInputSpec(**data)
    line = spec.riser.lines[0]
    d = OD + 2 * COAT
    assert line.end_a.type.value == "anchor" and line.end_b.type.value == "anchor"
    # Centreline at D/2 above the seabed: the coated pipe touches it.
    assert line.end_a.position == [0.0, 0.0, pytest.approx(d / 2, rel=1e-12)]
    assert line.end_b.position == [100.0, 0.0, pytest.approx(d / 2, rel=1e-12)]
    assert line.end_a.bending_stiffness == 0 and line.end_b.bending_stiffness == 0
    assert line.get_total_length() == pytest.approx(100.0, rel=1e-12)
    assert spec.environment.water.depth == 50.0
    assert spec.environment.water.density == pytest.approx(1.025)


@pytest.mark.parametrize("content", [0.0, 800.0])
def test_line_type_mass_gives_the_case_submerged_weight(content):
    case = _case(content=content)
    lt = sc.to_modular_spec(case, bridge=BRIDGE)["riser"]["line_types"][0]
    d_in, d = OD - 2 * WT, OD + 2 * COAT
    mass = _ring(OD, d_in) * RHO_S + _ring(d, OD) * RHO_C + math.pi / 4 * d_in**2 * content
    assert lt["outer_diameter"] == pytest.approx(d, rel=1e-12) and lt["inner_diameter"] == 0
    assert lt["mass_per_length"] * 1000 == pytest.approx(mass, rel=1e-12)
    submerged = (lt["mass_per_length"] * 1000 - RHO_W * math.pi / 4 * d**2) * G_F109
    assert submerged == pytest.approx(sc.evaluate_case(case)["submerged_weight_n_per_m"],
                                      rel=1e-12)


def test_line_type_carries_steel_stiffness():
    lt = sc.to_modular_spec(_case(), bridge=BRIDGE)["riser"]["line_types"][0]
    d_in = OD - 2 * WT
    assert lt["bending_stiffness"] == pytest.approx(
        207e9 * math.pi / 64 * (OD**4 - d_in**4) / 1e3, rel=1e-12)
    assert lt["axial_stiffness"] == pytest.approx(207e9 * _ring(OD, d_in) / 1e3, rel=1e-12)


@pytest.mark.parametrize(("soil", "mu"), [("clay", 0.2), ("sand_rock", 0.6)])
def test_seabed_lateral_friction_is_the_case_soil_friction(soil, mu):
    # F109 (2010) Sec. 3.4.6, concrete-coated pipe: clay 0.2, sand and rock 0.6.
    case = _case(soil=soil)
    assert case["soil"]["friction_coefficient"] == mu
    lt = sc.to_modular_spec(case, bridge=BRIDGE)["riser"]["line_types"][0]
    assert lt["seabed_lateral_friction"] == mu
    assert lt["seabed_axial_friction"] == 0.5


def test_case_without_a_set_writes_zero_current_and_no_waves():
    env = sc.to_modular_spec(_case(), bridge=BRIDGE)["environment"]
    assert env["current"]["speed"] == 0
    assert "waves" not in env and "raw_properties" not in env


def test_cited_gulf_set_is_written_as_a_cross_flow_jonswap_train():
    sets = sc.hydrodynamic_input_sets(["gom_west"], return_periods_years=[100],
                                      water_depths_m=[1500])
    data = sc.to_modular_spec(_case(hydrodynamic_sets=sets), bridge=BRIDGE)
    env = data["environment"]
    assert env["water"]["depth"] == 1500.0
    assert env["waves"] == {"type": "jonswap", "height": 13.1, "tp": 15.1, "direction": 90.0}
    phi = 15.1 / math.sqrt(13.1)  # 4.17, inside the 3.6 to 5 band
    assert 3.6 < phi < 5.0
    assert env["raw_properties"]["WaveTrains"][0]["WaveGamma"] == pytest.approx(
        math.exp(5.75 - 1.15 * phi), rel=1e-12)
    assert env["current"]["speed"] == 0  # the 2.0 m/s surface current is not written
    ProjectInputSpec(**data)


def test_set_without_hs_writes_no_waves():
    # Gulf waves are listed from 1000 m; at 200 m Hs and Tp are not established.
    sets = sc.hydrodynamic_input_sets(["gom_west"], return_periods_years=[100],
                                      water_depths_m=[200])
    assert sets[0]["hs_m"]["value"] == sc.NOT_ESTABLISHED
    env = sc.to_modular_spec(_case(hydrodynamic_sets=sets), bridge=BRIDGE)["environment"]
    assert "waves" not in env


def test_case_without_water_depth_is_refused():
    with pytest.raises(ValueError, match="water_depth_m"):
        sc.to_modular_spec(_case(depth=None), bridge=BRIDGE)


@pytest.mark.parametrize("drop", sorted(BRIDGE))
def test_every_bridge_input_is_required(drop):
    bridge = copy.deepcopy(BRIDGE)
    del bridge[drop]
    with pytest.raises(ValueError, match="no value is defaulted"):
        sc.to_modular_spec(_case(), bridge=bridge)


def test_unknown_bridge_input_is_refused():
    with pytest.raises(ValueError, match="unknown"):
        sc.to_modular_spec(_case(), bridge={**BRIDGE, "seabed_lateral_friction": 0.5})


@pytest.mark.parametrize("value", [True, np.bool_(True), float("nan"), float("inf"), -1.0,
                                   "1.0", None])
def test_bad_bridge_values_are_refused(value):
    with pytest.raises(ValueError):
        sc.to_modular_spec(_case(), bridge={**BRIDGE, "drag_coefficient": value})


@pytest.mark.parametrize("key", ["steel_youngs_modulus_pa", "line_length_m",
                                 "segment_length_m"])
def test_zero_modulus_or_length_is_refused(key):
    with pytest.raises(ValueError, match="positive"):
        sc.to_modular_spec(_case(), bridge={**BRIDGE, key: 0.0})


def test_poisson_ratio_above_half_is_refused():
    with pytest.raises(ValueError, match="poisson"):
        sc.to_modular_spec(_case(), bridge={**BRIDGE, "poisson_ratio": 0.6})


def test_segment_length_is_capped_at_the_line_length():
    line = sc.to_modular_spec(_case(), bridge={**BRIDGE, "line_length_m": 0.5})[
        "riser"]["lines"][0]
    assert line["sections"][0]["segment_length"] == 0.5


def test_inconsistent_assumed_weight_coat_is_refused_by_the_writer():
    case = sc.expand_cases(
        pipes=[{"name": "p324", "od_m": OD, "wt_m": WT}], soils=["clay"],
        peak_load_sets=LOADS, table="3-5", steel_density_kgm3=RHO_S,
        assumed_weight_coat_ids=["h2"], content_density_kgm3=0.0,
        water_density_kgm3=RHO_W, water_depth_m=50.0)[0]
    sc.to_modular_spec(case, bridge=BRIDGE)  # the consistent case writes
    case["material"]["coating_density_kgm3"] += 1.0
    with pytest.raises(ValueError, match="inconsistent"):
        sc.to_modular_spec(case, bridge=BRIDGE)


def test_generator_writes_the_pipe_line(tmp_path):
    data = sc.to_modular_spec(_case(), bridge=BRIDGE)
    ModularModelGenerator.from_spec(ProjectInputSpec(**data)).generate(tmp_path)
    lines = yaml.safe_load((tmp_path / "includes" / "07_riser_lines.yml").read_text(
        encoding="utf-8"))["Lines"]
    assert [line["Name"] for line in lines] == ["Pipe"]


def test_bridge_gaps_are_named():
    gaps = " ".join(sc.MODULAR_BRIDGE_GAPS)
    assert "static equilibrium" in gaps and "gravity" in gaps
    assert "near-bed current" in gaps and "passive soil resistance" in gaps


# Review thread r5072327292 on #9325: the spec must carry what is not
# established, so a model written without waves is not read as a calm case.


def test_spec_carries_the_case_gaps_and_the_bridge_gaps():
    case = _case()
    data = sc.to_modular_spec(case, bridge=BRIDGE)
    meta = data["metadata"]
    assert meta["status"] == "incomplete"
    for gap in sc.evaluate_case(case)["gaps"]:
        assert gap in meta["gaps"]
    for gap in sc.MODULAR_BRIDGE_GAPS:
        assert gap in meta["gaps"]
    ProjectInputSpec(**data)  # the added metadata keys do not break the schema


def test_set_without_hs_and_tp_names_the_missing_waves():
    sets = sc.hydrodynamic_input_sets(["gom_west"], return_periods_years=[100],
                                      water_depths_m=[200])
    data = sc.to_modular_spec(_case(hydrodynamic_sets=sets), bridge=BRIDGE)
    wave_gaps = [g for g in data["metadata"]["gaps"] if "no waves are written" in g]
    assert len(wave_gaps) == 1
    assert wave_gaps[0].startswith(sc.NOT_ESTABLISHED)
    assert "Hs" in wave_gaps[0] and "Tp" in wave_gaps[0]
    assert sets[0]["hs_m"]["reason"] in wave_gaps[0]


def test_case_without_a_set_names_the_missing_waves():
    gaps = sc.to_modular_spec(_case(), bridge=BRIDGE)["metadata"]["gaps"]
    wave_gaps = [g for g in gaps if "no waves are written" in g]
    assert len(wave_gaps) == 1 and "no hydrodynamic set" in wave_gaps[0]


def test_cited_set_names_no_missing_waves():
    sets = sc.hydrodynamic_input_sets(["gom_west"], return_periods_years=[100],
                                      water_depths_m=[1500])
    gaps = sc.to_modular_spec(_case(hydrodynamic_sets=sets), bridge=BRIDGE)["metadata"]["gaps"]
    assert not [g for g in gaps if "no waves are written" in g]


@pytest.mark.parametrize("key", ["hs_m", "tp_s"])
@pytest.mark.parametrize("component", [
    None, float("nan"), {"value": None, "reason": None}, {"value": None, "reason": "  "},
])
def test_missing_wave_component_without_reason(key, component):
    sets = sc.hydrodynamic_input_sets(["gom_west"], return_periods_years=[100],
                                      water_depths_m=[1500])
    sets[0][key] = component
    data = sc.to_modular_spec(_case(hydrodynamic_sets=sets), bridge=BRIDGE)
    assert "waves" not in data["environment"]
    assert data["metadata"]["status"] == "incomplete"
    gaps = [g for g in data["metadata"]["gaps"] if "no waves are written" in g]
    assert len(gaps) == 1 and "no number given" in gaps[0]


@pytest.mark.parametrize(("depth", "missing", "label"), [
    (1500, None, None),
    (1500, "hs_m", "Hs"),
    (1500, "tp_s", "Tp"),
    (200, None, "Hs and Tp"),
])
def test_gulf_catalogue_waves_in_generated_environment(tmp_path, depth, missing, label):
    sets = sc.hydrodynamic_input_sets(["gom_west"], return_periods_years=[100],
                                      water_depths_m=[depth])
    if missing:
        sets[0][missing] = None
    data = sc.to_modular_spec(_case(hydrodynamic_sets=sets), bridge=BRIDGE)
    gaps = [g for g in data["metadata"]["gaps"] if "no waves are written" in g]

    ModularModelGenerator.from_spec(ProjectInputSpec(**data)).generate(tmp_path)
    path = tmp_path / "includes" / "03_environment.yml"
    env = yaml.safe_load(path.read_text(encoding="utf-8"))["Environment"]
    assert env["SeabedOriginDepth"] == depth
    (train,) = env["WaveTrains"]
    if label:
        assert data["metadata"]["status"] == "incomplete"
        assert len(gaps) == 1
        assert gaps[0].startswith(f"{sc.NOT_ESTABLISHED}: {label} of set {sets[0]['set_id']}")
        assert "waves" not in data["environment"]
        # The generator represents absent waves with a zero-height Airy train.
        assert train["WaveType"] == "Airy"
        assert train["WaveHeight"] == 0
        assert "WaveHs" not in train and "WaveTp" not in train
    else:
        assert not gaps
        assert train["WaveType"] == "JONSWAP"
        assert train["WaveHs"] == 13.1
        assert train["WaveTp"] == 15.1
        assert train["WaveDirection"] == 90.0
        assert train["WaveGamma"] == pytest.approx(
            math.exp(5.75 - 1.15 * 15.1 / math.sqrt(13.1)), rel=1e-12)
