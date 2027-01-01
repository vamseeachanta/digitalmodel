"""Bridge from the solver-neutral case spec to modular_generator specs (#7287, slice 2).

The riser and mooring checks rebuild two checked-in modular specs from neutral
case specs that carry the same numbers. The bridge must give the same validated
ProjectInputSpec, so it neither drops nor changes a value. The one exception is
the wave stream order: the typed template drops its ``stream_order`` (WaveTrain
has no such field), so the bridge writes it to ``raw_properties`` instead, and
the riser check compares the built wave train (test_case_spec_stream_order_7379).
"""
import copy
from pathlib import Path

import pytest
import yaml

from digitalmodel.parametrics.case_spec import CaseSpecError, full_factorial
from digitalmodel.parametrics.case_spec_orcaflex import to_modular_spec
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec

ROOT = Path(__file__).resolve().parents[3]
RISER_TEMPLATE = ROOT / "docs/domains/orcaflex/library/templates/riser_catenary/spec.yml"
MOORING_EXAMPLE = ROOT / "docs/domains/orcaflex/examples/modular/typed/load_offset_spread/spec.yml"

BASIS = {"status": "synthetic", "statement": "generic template values, not a design"}

RISER = {
    "case_id": "riser-catenary",
    "basis": BASIS,
    "metadata": {"name": "riser_catenary_template",
                 "description": "Simple catenary riser connected to FPSO",
                 "operation": "production", "project": "OrcaFlex Templates", "version": "1.0"},
    "structure": {
        "type": "riser",
        "vessel": {"name": "FPSO", "type_name": "Vessel Type1", "length_m": 103,
                   "position_m": [-35, 0, 0], "orientation_deg": [0, 0, 0],
                   "primary_motion": "None", "superimposed_motion": "RAOs + harmonics",
                   "included_in_statics": "None"},
        "lines": [{
            "name": "Catenary Hose", "configuration": "catenary",
            "end_a": {"type": "vessel", "name": "FPSO", "position_m": [37, 0, -7.5],
                      "declination_deg": 171.5, "azimuth_deg": 0,
                      "bending_stiffness_kn_m_rad": 0},
            "end_b": {"type": "anchor", "position_m": [57, 0, 0.178], "declination_deg": 90,
                      "azimuth_deg": 0, "bending_stiffness_kn_m_rad": 0},
            "sections": [
                {"line_type": "10in_flexible", "length_m": 90, "segment_length_m": 3},
                {"line_type": "10in_flexible", "length_m": 20, "segment_length_m": 0.5},
                {"line_type": "10in_flexible", "length_m": 20, "segment_length_m": 3},
            ],
            "contents": {"density_te_m3": 1.0, "pressure_kpa": 0},
            "statics_method": "Catenary", "lay_azimuth_deg": 180,
        }],
    },
    "line_types": [{
        "name": "10in_flexible", "description": "10 inch flexible riser pipe",
        "outer_diameter_m": 0.3556, "inner_diameter_m": 0.254,
        "mass_per_length_te_m": 0.1842262, "bending_stiffness_kn_m2": 124.87,
        "axial_stiffness_kn": 711200, "torsional_stiffness_kn_m2": 10, "poisson_ratio": 0.5,
        "added_mass_coefficient": 1.0, "drag_coefficient": 1.2,
        "axial_drag_coefficient": 0.008, "allowable_tension_kn": 5000,
        "min_bend_radius_m": 3.675,
    }],
    "environment": {
        "water_depth_m": 100, "water_density_te_m3": 1.025,
        "seabed": {"normal_stiffness_kn_m_m2": 100, "shear_stiffness_kn_m_m2": 100},
        "wave": {"theory": "dean_stream", "height_m": 6, "period_s": 7, "heading_deg": 180,
                 "stream_order": 5},
        "current": {"surface_speed_m_s": 0.7, "heading_deg": 180,
                    "profile": [[0, 1.0], [70, 0.9], [100, 0.3]]},
        "wind": {"speed_m_s": 0, "heading_deg": 0},
    },
    "soil": {"type": "not established", "status": "seabed stiffness only"},
    "load_case": {"name": "template", "type": "dynamic"},
    "analysis": {"solver": "orcaflex", "time_step_s": 0.1},
}


def _leg(name, anchor, fairlead):
    return {"name": name,
            "segments": [{"type": "chain", "diameter_m": 0.076, "length_m": 900, "grade": "R4",
                          "segment_length_m": 10}],
            "anchor": {"type": "anchor", "position_m": anchor},
            "fairlead": {"type": "fairlead", "position_m": fairlead, "vessel": "FPSO"}}


MOORING = {
    "case_id": "load-offset-spread",
    "basis": BASIS,
    "metadata": {"name": "load_offset_spread",
                 "description": "Four-leg spread mooring held at a grid of offsets",
                 "operation": "inplace", "project": "OrcaFlex typed examples"},
    "structure": {
        "type": "mooring",
        "vessel": {"name": "FPSO", "type_name": "FPSO Type", "length_m": 100,
                   "position_m": [0, 0, 0], "orientation_deg": [0, 0, 0],
                   "primary_motion": "None", "superimposed_motion": "None",
                   "included_in_statics": "None"},
        "lines": [_leg("Leg1", [629.0, 599.0, -200], [40, 10, -10]),
                  _leg("Leg2", [-629.0, 599.0, -200], [-40, 10, -10]),
                  _leg("Leg3", [-629.0, -599.0, -200], [-40, -10, -10]),
                  _leg("Leg4", [629.0, -599.0, -200], [40, -10, -10])],
    },
    "line_types": [],
    "environment": {"water_depth_m": 200, "water_density_te_m3": 1.025,
                    "seabed": {"normal_stiffness_kn_m_m2": 100, "shear_stiffness_kn_m_m2": 100}},
    "soil": {"type": "not established", "status": "seabed stiffness only"},
    "load_case": {"name": "load-offset", "type": "static"},
    "analysis": {"solver": "orcaflex"},
}


def _reference(path):
    return ProjectInputSpec(**yaml.safe_load(path.read_text(encoding="utf-8")))


def test_riser_case_rebuilds_the_catenary_template():
    spec = to_modular_spec(RISER)
    reference = _reference(RISER_TEMPLATE)
    assert spec.riser.model_dump() == reference.riser.model_dump()
    env, ref_env = spec.environment.model_dump(), reference.environment.model_dump()
    assert env.pop("raw_properties") == {"WaveTrains": [
        {"Name": "Wave 1", "WaveOrigin": [0, 0], "WaveTimeOrigin": 0,
         "WaveStreamFunctionOrder": 5}]}
    assert ref_env.pop("raw_properties") == {}
    assert env == ref_env
    assert spec.simulation.model_dump() == reference.simulation.model_dump()
    assert spec.riser.line_types[0].mass_per_length == pytest.approx(0.1842262)
    assert spec.environment.waves.trains[0].period == 7
    assert spec.metadata.structure == "riser"


def test_mooring_case_rebuilds_the_load_offset_example():
    spec = to_modular_spec(MOORING)
    reference = _reference(MOORING_EXAMPLE)
    assert spec.mooring.model_dump() == reference.mooring.model_dump()
    assert spec.generic.model_dump() == reference.generic.model_dump()
    assert spec.environment.water.depth == 200
    assert spec.mooring.lines[2].anchor.position == [-629.0, -599.0, -200]


def test_expanded_matrix_bridges_case_by_case():
    cases = full_factorial(RISER, {"environment.wave.height_m": [4.0, 6.0, 8.0],
                                   "environment.water_depth_m": [100, 120]})
    specs = [to_modular_spec(case) for case in cases]
    assert len(specs) == 6
    assert [(s.environment.waves.trains[0].height, s.environment.water.depth)
            for s in specs] == [(4.0, 100), (4.0, 120), (6.0, 100), (6.0, 120),
                                (8.0, 100), (8.0, 120)]
    assert len({s.metadata.name for s in specs}) == 6


def test_spectral_wave_takes_tp():
    case = copy.deepcopy(RISER)
    case["environment"]["wave"] = {"theory": "jonswap", "hs_m": 3.5, "tp_s": 9.0,
                                   "heading_deg": 180, "gamma": 3.3}
    train = to_modular_spec(case).environment.waves.trains[0]
    assert (train.height, train.tp, train.tz, train.gamma) == (3.5, 9.0, None, 3.3)


@pytest.mark.parametrize("path, key, value, message", [
    (("line_types", 0), "mass_per_length_kg_m", 184.2262, "mass_per_length_kg_m"),
    (("environment",), "water_depth_ft", 328.0, "water_depth_ft"),
    (("structure", "lines", 0, "sections", 0), "length_ft", 295.0, "length_ft"),
    (("environment", "wave"), "hs_m", 6.0, "hs_m"),
])
def test_unknown_or_wrong_unit_key_is_refused(path, key, value, message):
    case = copy.deepcopy(RISER)
    node = case
    for part in path:
        node = node[part]
    node[key] = value
    with pytest.raises(CaseSpecError, match=message):
        to_modular_spec(case)


def test_non_orcaflex_or_unknown_structure_is_refused():
    case = copy.deepcopy(RISER)
    case["analysis"]["solver"] = "neutral"
    with pytest.raises(CaseSpecError, match="analysis.solver"):
        to_modular_spec(case)
    case = copy.deepcopy(RISER)
    case["structure"]["type"] = "jacket"
    with pytest.raises(CaseSpecError, match="structure.type"):
        to_modular_spec(case)


def test_missing_water_depth_is_refused_not_defaulted():
    case = copy.deepcopy(MOORING)
    del case["environment"]["water_depth_m"]
    with pytest.raises(CaseSpecError, match="water_depth_m"):
        to_modular_spec(case)


def test_duration_without_a_generator_field_is_refused():
    # Simulation has no total-duration field: pydantic would drop it silently.
    case = copy.deepcopy(RISER)
    case["analysis"]["duration_s"] = 42
    with pytest.raises(CaseSpecError, match="duration_s"):
        to_modular_spec(case)
    case["analysis"] = {"solver": "orcaflex", "stages_s": [8, 16]}
    assert to_modular_spec(case).simulation.stages == [8, 16]


def test_profile_starts_at_reference_speed():
    case = copy.deepcopy(RISER)
    case["environment"]["current"].update(surface_speed_m_s=2, profile=[[0, .5], [100, .25]])
    with pytest.raises(CaseSpecError, match="profile"):
        to_modular_spec(case)


def test_soil_normal_stiffness():
    case = copy.deepcopy(MOORING)
    del case["environment"]["seabed"]
    case["soil"]["seabed_stiffness_pa_m"] = 3e6
    assert to_modular_spec(case).environment.seabed.stiffness.normal == 3000  # N to kN


@pytest.mark.parametrize("path, value", [
    ("environment.wave.height_m", False), ("environment.wave.heading_deg", None),
    ("analysis.stages_s", [8, float("nan")]),
    ("environment.kinematic_viscosity_m2_s", 0),
    ("environment.kinematic_viscosity_m2_s", -1e-6),
])
def test_explicit_bad_numbers(path, value):
    case = copy.deepcopy(RISER)
    node = case
    *keys, field = path.split(".")
    for key in keys:
        node = node[key]
    node[field] = value
    with pytest.raises(CaseSpecError, match=field):
        to_modular_spec(case)
