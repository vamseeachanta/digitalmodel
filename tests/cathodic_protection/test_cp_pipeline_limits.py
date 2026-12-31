"""Pipeline voltage budget, survey boundaries and input preservation."""

import math
from pathlib import Path

import pytest
import yaml

from digitalmodel.cathodic_protection import (
    cp_survey as survey,
)
from digitalmodel.cathodic_protection import (
    design_spec,
    ecda_workflow,
)
from digitalmodel.cathodic_protection import (
    dnv_rp_b401 as b401,
)
from digitalmodel.cathodic_protection import (
    dnv_rp_f103 as f103,
)

EXAMPLES = Path(__file__).resolve().parents[2] / "examples/cathodic_protection"
INVALID = (TypeError, ValueError)


def _bracelets(length, **fields):
    data = f103.BraceletDesignInput(
        outer_diameter_m=0.1683,
        wall_thickness_m=0.0071,
        length_m=length,
        linepipe_coating=f103.LinepipeCoating.FBE,
        fluid_temperature_c=20,
        design_life_years=5,
        bracelet_net_mass_kg=40,
        bracelet_length_m=0.6,
        bracelet_thickness_m=0.04,
        **fields,
    )
    return f103.design_bracelet_cp(data, edition="2019")


def test_shared_voltage():
    result = _bracelets(1600)
    # Integrate the triangular longitudinal current over half the pitch.
    line = 2e-7 / (math.pi * 0.0071 * (0.1683 - 0.0071))

    def volts(n):
        return (
            result.final_current_demand_A
            / n
            * (result.anode_resistance_ohm + line * 1600 / (8 * n))
        )

    assert volts(1) == pytest.approx(0.26486, abs=1e-5)
    assert volts(2) == pytest.approx(0.12831, abs=1e-5)
    assert result.number_of_anodes == 2
    assert result.current_output_ok


def test_bare_joints():
    result = _bracelets(
        2000, field_joint_area_fraction=0.03, field_joint_coating="none"
    )
    assert result.f_cm_field_joint == 1.0
    assert result.total_net_mass_kg == pytest.approx(89.0512, abs=0.0001)
    assert result.number_of_anodes == 3
    infilled = _bracelets(
        2000,
        field_joint_area_fraction=0.03,
        field_joint_coating=f103.FieldJointCoating2019.NONE_4E1_PU,
    )
    # Assumed F103 (2019) Table A-2, per the 2019-09 CSV fixture.
    assert infilled.f_cm_field_joint == pytest.approx(0.30 + 0.030 * 5 / 2)
    assert infilled.total_net_mass_kg == pytest.approx(61.9125, abs=0.0001)
    assert infilled.number_of_anodes == 2


@pytest.mark.parametrize(
    "options", [dict(use_off_potential=None), dict(protection_criterion_V=False)]
)
def test_cis_options(options):
    point = survey.CISSurveyPoint(
        distance_m=100, on_potential_V=-0.95, off_potential_V=-0.70
    )
    with pytest.raises(INVALID):
        survey.analyze_cis_survey([point], **options)


def test_signed_shift():
    row = survey.classify_dcvg_indication(80, -100)
    assert row.ir_drop_percentage == 80
    assert row.severity == "very_severe"


@pytest.mark.parametrize("shift", [0, math.inf])
def test_invalid_shift(shift):
    with pytest.raises(INVALID):
        survey.classify_dcvg_indication(80, shift)


@pytest.mark.parametrize("factor", [0.3, math.nan])
def test_proximity(factor):
    with pytest.raises(INVALID):
        b401.anode_current_output(0.3, 1, 0.05, 0.25, factor, edition="2010")


@pytest.mark.parametrize("module", [b401, f103])
def test_protected_bore(module):
    with pytest.raises(ValueError):
        module.protected_length(0.15, 0.06, 0.1, 2e-7, 0.05, 0.05, edition="2010")


@pytest.mark.parametrize("wall", [0, 0.06])
def test_attenuation_bore(wall):
    with pytest.raises(ValueError):
        survey.attenuation_analysis(0.1, wall)


def test_pcm_equality():
    config = survey.PCMConfig(
        loss_unit="mA/m",
        loss_threshold=0.01,
        provenance=dict(kind="engineering", reference="Synthetic", confirmed=True),
    )
    points = [
        survey.PCMSurveyPoint(distance_m=d, signal_current_mA=i)
        for d, i in [(0, 10.1), (10, 10)]
    ]
    assert survey.analyze_pcm_survey(points, config)[0].flagged


def test_design_assignment():
    spec = design_spec.CPDesignSpec.from_yaml(str(EXAMPLES / "synthetic_design.yml"))
    with pytest.raises(ValueError):
        spec.coating_fraction = False
    assert design_spec.calculate_design(spec)[
        "required_anode_mass_kg"
    ] == pytest.approx(87.6)


def test_boolean_fraction():
    with pytest.raises(INVALID):
        b401.current_demand(120, 0.05, False, "2010")


@pytest.fixture
def observations():
    criteria = yaml.safe_load((EXAMPLES / "ecda_synthetic.yml").read_text())["inputs"][
        "ecda"
    ]["criteria"]
    criteria["alignment_tolerance_m"] = 0.1
    criteria["pcm"]["loss_unit"] = "mA/m"
    return dict(
        criteria=criteria,
        cis=[dict(distance_m=1000, on_potential_V=-0.95, off_potential_V=-0.75)],
        dcvg=[dict(distance_m=1000, voltage_gradient_mV=10, ir_drop_percentage=50)],
    )


def _priority(data, **kwargs):
    result = ecda_workflow.run_ecda(dict(inputs={"ecda": data}, **kwargs))
    rows = result["results"]["ecda"]["anomalies"]
    assert [row["classification"] for row in rows] == ["high priority"]


def test_alignment_boundary(observations):
    observations["dcvg"][0]["distance_m"] = 1000.1
    _priority(observations)


def test_pcm_corroboration(observations):
    del observations["dcvg"]
    observations["cis"][0]["distance_m"] = 0.5
    observations["pcm"] = [
        dict(distance_m=0, signal_current_mA=10.1),
        dict(distance_m=1, signal_current_mA=10),
    ]
    _priority(observations)


@pytest.mark.parametrize("criterion", [True, False])
def test_boolean_evidence(observations, criterion):
    if criterion:
        observations["criteria"]["cis_protection_criterion_V"] = False
    else:
        observations["dcvg"][0]["ir_drop_percentage"] = True
    with pytest.raises(ValueError):
        ecda_workflow.run_ecda({"inputs": {"ecda": observations}})


def test_null_analysis(observations):
    _priority(observations, Analysis=None)
