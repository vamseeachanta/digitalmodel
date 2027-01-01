"""Shared soil writer: regional and pipe-soil cases into modular-generator seabeds (#7315).

Spot values come from the cited database rows already pinned in
test_regional_soil_profiles_7315.py: the Gulf of Mexico generic clay has
su = 80 psf at the mudline (S03 OTRC / MMS Project 362, Fig. 3), 3.8304 kPa.
The stiffness and friction values below are illustrative caller inputs for
the worked example, not design values: the writer never derives them.
"""

import pytest

from digitalmodel.geotechnical.pipe_soil_inputs import pipe_soil_case_matrix
from digitalmodel.geotechnical.regional_soil_profiles import expand_soil_cases
from digitalmodel.geotechnical.soil_seabed_writer import (
    PIPE_SOIL,
    REGIONAL,
    STIFFNESS_BASIS,
    SoilWriterError,
    apply_seabed_to_spec,
    case_kind,
    seabed_from_soil_case,
    soil_variation_from_record,
)
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec
from digitalmodel.solvers.orcaflex.modular_generator.schema.campaign import (
    CampaignMatrix,
    CampaignSpec,
)

SOURCE = "caller input for the worked example, not a design value"
STIFF = dict(normal_stiffness_kn_per_m_per_m2=100.0, shear_stiffness_kn_per_m_per_m2=50.0,
             stiffness_source=SOURCE)


def regional(profile="gom_generic_nc_clay", depths=(500.0,), estimates=("lower",)):
    return expand_soil_cases([profile], water_depths_m=list(depths), estimates=estimates)


def pipe_case():
    pipes = [{"id": "od324", "outer_diameter_m": 0.32385,
              "submerged_weight_n_per_m": {"empty": 500.0}}]
    return pipe_soil_case_matrix(pipes, seabed_ids=["gom_generic_nc_clay"], load_cases=("empty",))[0]


def base_spec(depth=10.0):
    return {
        "metadata": {"name": "soil_writer", "description": "Soil writer worked example",
                     "structure": "pipeline", "operation": "installation/floating",
                     "project": "TEST-001"},
        "environment": {
            "water": {"depth": depth, "density": 1.025},
            "seabed": {"slope": 0, "stiffness": {"normal": 1000, "shear": 100}},
            "waves": {"type": "airy", "height": 1.0, "period": 6, "direction": 180},
            "current": {"speed": 0.5, "direction": 270, "profile": [[0, 1.0], [10, 0.5]]},
            "wind": {"speed": 5, "direction": 270},
        },
        "pipeline": {
            "name": "Test Line", "material": "X65",
            "dimensions": {"outer_diameter": 0.762, "wall_thickness": 0.0254},
            "coatings": {"corrosion": {"thickness": 0.004, "density": 0.95},
                         "weight": [{"name": "CWC", "thickness": 0.1, "density": 3.0}]},
            "segments": [{"type": "X65+CWC", "length": 2000, "segment_length": 5}],
        },
        "equipment": {
            "tugs": {"count": 3, "spacing": 500, "first_position": [500, -20, 0],
                     "properties": {"mass": 30, "volume": 100}},
            "rollers": {"position": [5, 0, -2], "supports": 4},
            "buoyancy_modules": {"spacing": 4, "properties": {"volume": 5.0}},
        },
        "simulation": {"time_step": 0.1, "stages": [8, 16]},
    }


def test_both_case_kinds_are_recognised():
    assert case_kind(regional()[0]) == REGIONAL
    assert case_kind(pipe_case()) == PIPE_SOIL
    for bad in ({"case_id": "x"}, {"soil": {}}, None, []):
        with pytest.raises(SoilWriterError, match="expand_soil_cases or pipe_soil_case_matrix"):
            case_kind(bad)


def test_regional_case_writes_a_generator_seabed_with_its_soil_rows():
    out = seabed_from_soil_case(regional()[0], **STIFF)
    assert out["case_kind"] == REGIONAL
    assert out["case_id"] == "gom_generic_nc_clay-lower-wd500"
    assert out["seabed"] == {"slope": 0.0, "stiffness": {"normal": 100.0, "shear": 50.0},
                             "friction_coefficient": None}
    assert out["water_depth_m"] == 500.0
    su = out["provenance"]["soil"]["parameters"]["su_mudline_kpa"]
    # S03 Fig. 3: 80 psf = 80 x 0.047880259 kPa.
    assert su["value"] == pytest.approx(80 * 0.047880259, rel=1e-6)
    assert (su["row_id"], su["source_id"], su["locator"]) == ("P30", "S03", "Fig. 3")
    assert out["provenance"]["stiffness"]["source"] == SOURCE
    assert out["provenance"]["stiffness"]["basis"] == STIFFNESS_BASIS
    # The profile's own gaps and the missing friction travel with the record.
    assert out["status"] == "incomplete"
    assert out["gaps"] == ["lateral_friction", "soil:su_law_lower_limit",
                           "soil:total_unit_weight_kn_m3"]


def test_not_established_parameters_become_gaps():
    # Øysand: unit weight compound, critical-state angle qualified (S02 rows).
    out = seabed_from_soil_case(regional("ngts_oysand_sandy_silt_unit_ii")[0], **STIFF,
                                friction_coefficient=0.6, friction_source="caller input")
    assert "lateral_friction" not in out["gaps"]
    assert {"soil:total_unit_weight_kn_m3", "soil:critical_state_friction_angle_deg",
            "soil:relative_density_percent"} <= set(out["gaps"])
    assert "soil:peak_friction_angle_deg" not in out["gaps"]  # range: lower bound 37 deg kept
    peak = out["provenance"]["soil"]["parameters"]["peak_friction_angle_deg"]
    assert peak["value"] == pytest.approx(37.0)


def test_pipe_soil_case_goes_through_the_same_writer():
    out = seabed_from_soil_case(pipe_case(), **STIFF)
    assert out["case_kind"] == PIPE_SOIL
    assert out["water_depth_m"] is None
    assert out["seabed"]["stiffness"] == {"normal": 100.0, "shear": 50.0}
    assert out["provenance"]["soil"]["values"]["su_mudline_pa"]["value"] == pytest.approx(
        3830.42, rel=1e-5)
    assert {"lateral_friction", "touchdown_stiffness"} <= set(out["gaps"])
    assert out["provenance"]["stiffness"]["basis"] == STIFFNESS_BASIS


@pytest.mark.parametrize("kwargs, match", [
    ({"normal_stiffness_kn_per_m_per_m2": 0.0}, "normal_stiffness"),
    ({"normal_stiffness_kn_per_m_per_m2": float("inf")}, "normal_stiffness"),
    ({"shear_stiffness_kn_per_m_per_m2": -1.0}, "shear_stiffness"),
    ({"shear_stiffness_kn_per_m_per_m2": True}, "shear_stiffness"),
    ({"stiffness_source": "  "}, "stiffness_source"),
    ({"slope_deg": -91.0}, "slope_deg"),
    ({"friction_coefficient": 1.6, "friction_source": "x"}, "friction_coefficient"),
    ({"friction_coefficient": 0.3}, "friction_source"),
])
@pytest.mark.parametrize("make", [lambda: regional()[0], pipe_case])
def test_unusable_inputs_are_refused_for_both_kinds(make, kwargs, match):
    args = {**STIFF, **kwargs}
    with pytest.raises(SoilWriterError, match=match):
        seabed_from_soil_case(make(), **args)


def test_campaign_soil_variation_needs_friction_and_a_campaign_slope():
    rec = seabed_from_soil_case(regional()[0], **STIFF)
    with pytest.raises(SoilWriterError, match="friction_coefficient"):
        soil_variation_from_record(rec)
    rec = seabed_from_soil_case(regional()[0], **STIFF, slope_deg=50.0,
                                friction_coefficient=0.3, friction_source="caller input")
    with pytest.raises(SoilWriterError, match="45"):
        soil_variation_from_record(rec)
    rec = seabed_from_soil_case(regional()[0], **STIFF, slope_deg=2.0,
                                friction_coefficient=0.3, friction_source="caller input")
    assert soil_variation_from_record(rec) == {
        "name": "gom_generic_nc_clay-lower-wd500",
        "stiffness": {"normal": 100.0, "shear": 50.0},
        "friction_coefficient": 0.3, "slope": 2.0}
    with pytest.raises(SoilWriterError, match="seabed_from_soil_case"):
        soil_variation_from_record({"seabed": {}})


def test_record_goes_into_a_valid_generator_spec():
    rec = seabed_from_soil_case(regional(depths=(25.0,))[0], **STIFF)
    spec = base_spec()
    out = apply_seabed_to_spec(spec, rec)
    assert spec["environment"]["seabed"]["stiffness"]["normal"] == 1000  # input untouched
    parsed = ProjectInputSpec.model_validate(out)
    assert parsed.environment.seabed.stiffness.normal == 100.0
    assert parsed.environment.seabed.stiffness.shear == 50.0
    assert parsed.environment.water.depth == 25.0
    # A pipe-soil case states no water depth; the spec keeps its own.
    out = apply_seabed_to_spec(spec, seabed_from_soil_case(pipe_case(), **STIFF))
    assert out["environment"]["water"]["depth"] == 10.0
    with pytest.raises(SoilWriterError, match="environment"):
        apply_seabed_to_spec({"metadata": {}}, rec)


def test_worked_campaign_matrix_over_regional_soil_cases():
    # 2 profiles x 2 estimates x 1 water depth = 4 soil cases -> 4 soil variations,
    # crossed with 2 campaign water depths = 8 generated run specs.
    cases = expand_soil_cases(["gom_generic_nc_clay", "ngts_onsoy_soft_clay_unit_ii"],
                              water_depths_m=[10.0])
    assert len(cases) == 4
    soils = [soil_variation_from_record(seabed_from_soil_case(
        c, normal_stiffness_kn_per_m_per_m2=100.0 + 10 * i,
        shear_stiffness_kn_per_m_per_m2=30.0, stiffness_source=SOURCE,
        friction_coefficient=0.3, friction_source="caller input")) for i, c in enumerate(cases)]
    campaign = CampaignSpec(base=ProjectInputSpec.model_validate(base_spec()),
                            campaign=CampaignMatrix(water_depths=[10.0, 20.0], soils=soils),
                            output_naming="{base_name}_wd{water_depth}m_{soil}")
    runs = list(campaign.generate_run_specs())
    assert len(runs) == 8
    by_name = {name: spec for name, spec in runs}
    onsoy_upper = by_name["soil_writer_wd20.0m_ngts_onsoy_soft_clay_unit_ii-upper-wd10"]
    assert onsoy_upper.environment.seabed.stiffness.normal == 130.0
    assert onsoy_upper.environment.seabed.friction_coefficient == 0.3
    assert onsoy_upper.environment.water.depth == 20.0


@pytest.mark.parametrize("depth", [None, True, "500", float("nan"), float("inf"), 0, -1])
def test_regional_depth_cannot_fall_back_to_base(depth):
    case = regional()[0]
    case["environment"]["water_depth_m"] = depth
    with pytest.raises(SoilWriterError, match="water_depth_m"):
        seabed_from_soil_case(case, **STIFF)


@pytest.mark.parametrize("field,value", [
    ("normal", None), ("normal", 0), ("shear", False),
    ("friction_coefficient", True), ("slope", False),
])
def test_campaign_refuses_invalid_record_properties(field, value):
    record = seabed_from_soil_case(regional()[0], **STIFF, friction_coefficient=0.3,
                                   friction_source=SOURCE)
    seabed = record["seabed"]
    target = seabed["stiffness"] if field in ("normal", "shear") else seabed
    target[field] = value
    with pytest.raises(SoilWriterError, match=field):
        soil_variation_from_record(record)
