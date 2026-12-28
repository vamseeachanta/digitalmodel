"""Worked SCR histories, Randolph and Quiggin (2009), OMAE2009-79259, Fig. 1,
Eqs (1)-(15). Published checks via test_seabed_nonlinear_soil_7322.py.
"""

import json
import math
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.geotechnical.pipe_soil_inputs import (
    PipeSoilInputError,
    TouchdownHistory,
    load_pipe_soil_inputs,
    nonlinear_seabed_spec_from_case,
    pipe_soil_case_matrix,
    write_case_specs,
)
from digitalmodel.geotechnical.soil_seabed_writer import apply_seabed_to_spec
from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator
from digitalmodel.solvers.orcaflex.modular_generator.builders import (
    BuilderContext,
    EnvironmentBuilder,
)
from digitalmodel.solvers.orcaflex.modular_generator.extractor import (
    GeneratedModelExtractor,
    MonolithicExtractor,
)
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec, Seabed

ORCAFLEX_ROOT = Path(__file__).resolve().parents[2] / "docs/domains/orcaflex"
SCR_EXPORT = ORCAFLEX_ROOT / "risers/production/scr.yml"
HISTORY = dict(
    source="Assumed history, densities and f_b. Coefficients assumed from OMAE2009-79259 p. 6.",
    penetrations_m=[0, 0.00035, 0.00175, 0.007, 0.35, 0.30, 0.32],
    a=6, b=0.25, k_max=200, f_suc=0.6, lambda_suc=0.4, lambda_rep=0.2,
    f_b=1, soil_saturated_density_kg_m3=1525, seawater_density_kg_m3=1025,
)
BRIDGE = dict(shear_stiffness_kn_per_m_per_m2=250, shear_source="assumed for example")
INVALID = [None, True, np.bool_(True), "1", math.nan, math.inf, -math.inf, 1j]


@pytest.fixture(scope="module")
def inputs():
    return load_pipe_soil_inputs()


def pipe(d=0.35, **changes):
    return {"id": f"pipe{d}", "outer_diameter_m": d,
            "submerged_weight_n_per_m": {"empty": 500, "flooded": 1200},
            "touchdown": {**HISTORY, **changes}}


def case(inputs, d=0.35, **changes):
    return pipe_soil_case_matrix([pipe(d, **changes)], ["gom_generic_nc_clay"],
                                 ["empty"], inputs=inputs)[0]


def test_hand_and_published_checks(inputs):
    result = case(inputs)["pipe_soil"]["touchdown_response"]
    assert result["status"] == "computed"
    assert "OMAE2009-79259" in result["reference"]
    assert result["mode"] == ["not_in_contact"] + ["initial_penetration"] * 4 + [
        "uplift", "repenetration"]
    # MMS 362 (June 2006), Fig. 3. P30 = 80 psf, P31 = 10 psf/ft.
    psf_kpa = 4.4482216152605 / 0.3048**2 / 1000
    d = 0.35
    p = result["resistance_kn_per_m"]
    # At z=D, Nc=6 and zeta=200. Eqs (1), (3), (4).
    su = (80 + 10 * d / 0.3048) * psf_kpa
    assert p[4] == pytest.approx(6 * su * d * 200 / 201, rel=1e-10)
    # Eq (15), fully submerged circle, assumed density difference 500 kg/m3.
    assert result["extra_buoyancy_kn_per_m"][4] == pytest.approx(
        math.pi * d**2 / 4 * 500 * 9.80665 / 1000, rel=1e-12)
    # p. 5, normalised secant stiffness to the published integer precision.
    for i, (ratio, published) in enumerate([(0.001, 167), (0.005, 100), (0.02, 40)], 1):
        nc = 6 * 0.1**0.25 * math.sqrt(10 * ratio)
        su = (80 + 10 * d * ratio / 0.3048) * psf_kpa
        assert p[i] / (ratio * d) / (nc * su) == pytest.approx(published, abs=0.5)
    # Eqs (8)-(9), (14). At these reversals the two exponential bounds govern.
    onset = result["suction_start_penetration_m"]
    assert onset[:5] == ["not established"] * 5
    assert onset[5] == onset[6] == pytest.approx(0.345356498)
    for i, z, factor, offset in [(5, 0.30, -0.6, 0), (6, 0.32, 64 / 64.35, 0.2)]:
        pu = 6 * (z / d)**0.25 * (80 + 10 * z / 0.3048) * psf_kpa * d
        assert p[i] == pytest.approx(factor * pu * math.exp((z - onset[5]) / 0.14 - offset))


def test_matrix_and_gaps_are_yaml_safe(inputs, tmp_path):
    cases = pipe_soil_case_matrix([pipe(), pipe(0.5)], load_cases=["empty", "flooded"],
                                  inputs=inputs)
    assert len(cases) == 2 * 3 * 2
    paths = write_case_specs(cases, tmp_path)
    assert [yaml.safe_load(path.read_text()) for path in paths] == cases
    json.dumps(cases, allow_nan=False)
    for c in cases:
        result = c["pipe_soil"]["touchdown_response"]
        assert c["status"] == "incomplete" and "axial_friction" in c["gaps"]
        if c["soil"]["seabed_id"] == "gom_generic_nc_clay":
            assert result["status"] == "computed"
            assert result["contact_diameter_m"] == c["geometry"]["outer_diameter_m"]
        else:
            assert result["status"] == "not established"
            assert "resistance_kn_per_m" not in result
            if c["soil"]["soil_type"] == "clay":
                assert result["missing"] == ["su_mudline_pa", "su_gradient_pa_per_m"]
            with pytest.raises(PipeSoilInputError, match="not established"):
                nonlinear_seabed_spec_from_case(c, **BRIDGE)


def test_scr_export_preserves_zero_soil_buoyancy_factor():
    project = ProjectInputSpec.model_validate(MonolithicExtractor(SCR_EXPORT).extract())
    soil = project.environment.seabed.nonlinear_soil
    assert soil is not None
    assert soil.f_b == 0  # OrcaFlex 11.6b, line 163
    env = EnvironmentBuilder(project, BuilderContext()).build()["Environment"]
    assert env["SeabedModel"] == "Nonlinear soil model"
    assert "SeabedNormalStiffness" not in env
    for key, value in project.environment.raw_properties.items():
        if key.startswith("Soil") or key == "SeabedShearStiffness":
            assert env[key] == value


def test_generate_and_read_back_riser_seabed(inputs, tmp_path):
    path = ORCAFLEX_ROOT / "library/model_library/a01_lazy_wave_riser/spec.yml"
    spec = yaml.safe_load(path.read_text())
    c = case(inputs, 0.3556)
    record = nonlinear_seabed_spec_from_case(c, **BRIDGE)
    assert record["status"] == "incomplete"
    assert "solver_validation" in record["gaps"]
    assert record["provenance"]["soil"]["values"]["su_mudline_pa"]["row_id"] == "P30"
    updated = apply_seabed_to_spec(spec, record)
    updated["environment"]["raw_properties"] = {"SeabedNormalStiffness": 99, "SeabedModel": "Elastic"}
    project = ProjectInputSpec.model_validate(updated)
    ModularModelGenerator.from_spec(project).generate(tmp_path / "model")
    extractor = GeneratedModelExtractor(tmp_path / "model/master.yml")
    restored = ProjectInputSpec.model_validate(extractor.extract())
    assert restored.environment.seabed == project.environment.seabed
    env = restored.environment.raw_properties
    assert env["SeabedModel"] == "Nonlinear soil model"
    assert "SeabedNormalStiffness" not in env
    assert env["SeabedShearStiffness"] == 250
    # Key names and order from OrcaFlex 11.6b SI export, Environment lines 156-167.
    export = SCR_EXPORT.read_text(encoding="utf-8-sig")
    native_keys = [line.strip().split(":")[0] for line in export.splitlines()
                   if line.startswith(("  SeabedModel:", "  SeabedShearStiffness:", "  Soil"))]
    assert [key for key in env if key in native_keys] == native_keys
    assert {k: v for k, v in env.items() if k.startswith("Soil")} == pytest.approx({
        "SoilShearStrengthAtMudline": 3.830420718, "SoilShearStrengthGradient": 1.570874638,
        "SoilDensity": 1.525, "SoilPenetrationResistanceParama": 6,
        "SoilPenetrationResistanceParamb": 0.25, "SoilBuoyancyFactor": 1,
        "SoilNormalisedMaximumStiffness": 200, "SoilSuctionResistanceRatio": 0.6,
        "SoilNormalisedSuctionDecayDistance": 0.4, "SoilRepenetrationOffsetAfterUplift": 0.2,
    })
    spec["environment"]["water"]["density"] = 1.01
    with pytest.raises(ValueError, match="water density"):
        apply_seabed_to_spec(spec, record)


@pytest.mark.parametrize("bad", ["missing", *INVALID, 0, -1.025, np.timedelta64(1, "s"),
                                 np.ma.masked])
def test_nonlinear_record_needs_its_water_density(inputs, bad):
    path = ORCAFLEX_ROOT / "library/model_library/a01_lazy_wave_riser/spec.yml"
    spec = yaml.safe_load(path.read_text())
    record = nonlinear_seabed_spec_from_case(case(inputs), **BRIDGE)
    assert record["water_density_te_m3"] == 1.025
    spec["environment"]["water"]["density"] = 1.025
    apply_seabed_to_spec(spec, record)  # matching density accepted
    spec["environment"]["water"]["density"] = 1.0
    if bad == "missing":
        del record["water_density_te_m3"]
    else:
        record["water_density_te_m3"] = bad
    with pytest.raises(ValueError, match="water density"):
        apply_seabed_to_spec(spec, record)
    spec["environment"]["water"]["density"] = 1.025
    with pytest.raises(ValueError, match="water density"):
        apply_seabed_to_spec(spec, record)


@pytest.mark.parametrize("bad", INVALID)
def test_invalid_numbers_refused_even_without_contact(bad):
    for name in HISTORY.keys() - {"source", "penetrations_m"}:
        with pytest.raises(ValueError, match=name):
            TouchdownHistory.model_validate({**HISTORY, "penetrations_m": [-1], name: bad})
    with pytest.raises(ValueError, match="penetrations_m"):
        TouchdownHistory.model_validate({**HISTORY, "penetrations_m": [0.1, bad]})


@pytest.mark.parametrize("changes", [
    {"source": " "}, {"a": 0}, {"b": -1}, {"k_max": 0}, {"f_suc": 1.01},
    {"lambda_rep": -1}, {"lambda_suc": 0}, {"f_b": 0.99}, {"seawater_density_kg_m3": 0},
    {"soil_saturated_density_kg_m3": 1025}, {"penetrations_m": []},
    {"penetrations_m": [[1], [2]]}, {"penetrations_m": [0.35, 0.34999, 0.35]},
    {"penetrations_m": [1e308]},
])
def test_out_of_domain_or_unresolved_history_refused(inputs, changes):
    with pytest.raises(PipeSoilInputError):
        case(inputs, **changes)


@pytest.mark.parametrize("bad", INVALID + [-1])
def test_invalid_seabed_inputs_cannot_fall_back_to_elastic(inputs, bad):
    c = case(inputs)
    seabed = nonlinear_seabed_spec_from_case(c, **BRIDGE)["seabed"]
    for key in seabed["nonlinear_soil"]:
        with pytest.raises(ValueError, match=key):
            Seabed(**{**seabed, "nonlinear_soil": {**seabed["nonlinear_soil"], key: bad}})
    with pytest.raises(ValueError, match="shear"):
        Seabed(**{**seabed, "stiffness": {"shear": bad}})
    with pytest.raises(ValueError, match="shear"):
        nonlinear_seabed_spec_from_case(c, shear_stiffness_kn_per_m_per_m2=bad, shear_source="assumed")
    c["soil"]["values"]["su_mudline_pa"]["value"] = bad
    with pytest.raises(ValueError, match="su_mudline_pa"):
        nonlinear_seabed_spec_from_case(c, **BRIDGE)


def test_stale_or_ambiguous_inputs_refused(inputs):
    c = case(inputs)
    seabed = nonlinear_seabed_spec_from_case(c, **BRIDGE)["seabed"]
    with pytest.raises(ValueError, match="normal stiffness"):
        Seabed(**{**seabed, "stiffness": {"normal": 20, "shear": 20}})
    c["geometry"]["outer_diameter_m"] = 0.4
    with pytest.raises(ValueError, match="does not match"):
        nonlinear_seabed_spec_from_case(c, **BRIDGE)


def test_missing_nonlinear_parameters_never_default(inputs):
    c = case(inputs)
    seabed = nonlinear_seabed_spec_from_case(c, **BRIDGE)["seabed"]
    with pytest.raises(ValueError, match="shear_source"):
        nonlinear_seabed_spec_from_case(c, shear_stiffness_kn_per_m_per_m2=20, shear_source=" ")
    with pytest.raises(ValueError, match="shear"):
        Seabed(**{**seabed, "stiffness": {}})
    del seabed["nonlinear_soil"]["k_max"]
    with pytest.raises(ValueError, match="k_max"):
        Seabed(**seabed)


def test_elastic_seabed_dump_round_trips_without_nonlinear_key():
    # pydantic 2.7-2.11 dumps an unset optional field as None; that dump stays elastic.
    elastic = {"slope": 0, "stiffness": {"normal": 20, "shear": 20}}
    for given in (elastic, {**elastic, "nonlinear_soil": None}):
        seabed = Seabed(**given)
        assert seabed.nonlinear_soil is None
        dump = seabed.model_dump()
        assert "nonlinear_soil" not in dump
        assert "nonlinear_soil" not in seabed.model_dump(mode="json")
        assert Seabed.model_validate(dump) == seabed
    assert "nonlinear_soil" in Seabed.model_json_schema()["properties"]


def test_project_spec_with_elastic_seabed_round_trips():
    data = yaml.safe_load((ORCAFLEX_ROOT / "library/tier2_fast/a01_catenary_riser/spec.yml").read_text())
    project = ProjectInputSpec.model_validate(data)
    dump = project.model_dump()
    assert "nonlinear_soil" not in dump["environment"]["seabed"]
    dump["environment"]["seabed"]["nonlinear_soil"] = None  # the pydantic < 2.12 dump
    assert ProjectInputSpec.model_validate(dump).model_dump() == project.model_dump()


SI_USER = {"UnitsSystem": "User", "LengthUnits": "m", "MassUnits": "te", "ForceUnits": "kN"}


@pytest.mark.parametrize("units", [
    {**SI_USER, "ForceUnits": "N"}, {**SI_USER, "LengthUnits": "ft"}, {**SI_USER, "MassUnits": "kg"},
    {k: v for k, v in SI_USER.items() if k != "ForceUnits"}, {**SI_USER, "ForceUnits": None},
    {**SI_USER, "ForceUnits": 1}, {"UnitsSystem": "US"}, {"UnitsSystem": None},
])
def test_non_si_units_refused_before_generation_and_extraction(units, tmp_path):
    # kPa written into ForceUnits N would be read 1,000 times low (review round 2, point 1).
    project = ProjectInputSpec.model_validate(MonolithicExtractor(SCR_EXPORT).extract())
    project.generic.general_properties.update(units)
    with pytest.raises(ValueError, match="nonlinear_soil requires"):
        EnvironmentBuilder(project, BuilderContext()).build()
    data = yaml.safe_load(SCR_EXPORT.read_text(encoding="utf-8-sig"))
    data["General"].update(units)
    path = tmp_path / "scr_user.yml"
    path.write_text(yaml.safe_dump(data))
    with pytest.raises(ValueError, match="nonlinear_soil requires"):
        MonolithicExtractor(path).extract()


def test_si_equivalent_user_units_accepted(tmp_path):
    project = ProjectInputSpec.model_validate(MonolithicExtractor(SCR_EXPORT).extract())
    project.generic.general_properties.update(SI_USER)
    env = EnvironmentBuilder(project, BuilderContext()).build()["Environment"]
    assert env["SoilShearStrengthAtMudline"] == 8  # kPa, scr.yml line 158
    data = yaml.safe_load(SCR_EXPORT.read_text(encoding="utf-8-sig"))
    data["General"].update(SI_USER)
    path = tmp_path / "scr_user.yml"
    path.write_text(yaml.safe_dump(data))
    soil = ProjectInputSpec.model_validate(MonolithicExtractor(path).extract()).environment.seabed.nonlinear_soil
    assert soil.su_mudline_kpa == 8 and soil.su_gradient_kpa_per_m == 12 and soil.density_te_m3 == 1.2804
