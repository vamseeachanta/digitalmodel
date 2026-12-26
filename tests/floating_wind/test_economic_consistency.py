"""Input coherence across the floating wind economics and qualification APIs."""

import numpy as np
import pytest

from digitalmodel.floating_wind.collaboration import JointIndustryProject
from digitalmodel.floating_wind.economics import base_case, compute_lcoe
from digitalmodel.floating_wind.economics_report import lcoe_data_sheet
from digitalmodel.floating_wind.qualification import ConceptMaturity, default_criteria, score_concept
from digitalmodel.floating_wind.reliability import ReliabilityScenario, apply_reliability
from digitalmodel.floating_wind.scaling import ComponentScaling, EconomiesOfScale
from digitalmodel.floating_wind.standardization import LearningCurve
from digitalmodel.floating_wind.sweep import DriverScenario, LeverChange, apply_change, run_sweep


@pytest.mark.parametrize("targets,uplift", [(["cable"], True), (["cable", "cable"], 0.1)])
def test_no_unearned_credit(targets, uplift):
    with pytest.raises(ValueError):
        JointIndustryProject(name="pilot", targets=targets, maturity_uplift=uplift)


@pytest.mark.parametrize("mistake", ["project", "percentage"])
def test_sensitivities_must_reconcile(mistake):
    project = base_case()
    other = project.model_copy(update={"capacity_factor": 0.4})
    scenario = DriverScenario(name="30 years", changes=[
        LeverChange(path="financial.design_life_years", value=30)])
    rows = run_sweep(other if mistake == "project" else project, [scenario])
    if mistake == "percentage":
        rows[0].pct_vs_base += 1
    with pytest.raises(ValueError, match="30 years"):
        lcoe_data_sheet(project, compute_lcoe(project), sweep_rows=rows)


def test_availability_cap_does_not_hide_nan():
    project = base_case().model_copy(update={"capacity_factor": float("nan")})
    with pytest.raises(ValueError, match="capacity_factor"):
        apply_reliability(project, ReliabilityScenario(failure_rate_reduction=0))


def test_edited_score_must_still_be_normalized():
    concept = ConceptMaturity(name="pilot", scores={"technology_readiness": 5/7})
    assert score_concept(concept, default_criteria()).score == pytest.approx(0.25)
    concept.scores["technology_readiness"] = 5
    with pytest.raises(ValueError, match="technology_readiness"):
        score_concept(concept, default_criteria())


@pytest.mark.parametrize("key", ["reference_turbine_mw", "reference_farm_mw", "per_unit", "per_farm"])
def test_boolean_scale_basis(key):
    with pytest.raises(ValueError, match=key):
        if key.startswith("reference"):
            bases = dict(reference_turbine_mw=15, reference_farm_mw=495)
            EconomiesOfScale(**{**bases, key: True})
        else:
            ComponentScaling(**{key: True})


def test_cannot_adjust_a_derived_total():
    with pytest.raises(ValueError, match="total_per_kw"):
        apply_change(base_case(), LeverChange(path="capex.total_per_kw", scale=0.75))


def test_learning_count_is_not_boolean():
    with pytest.raises(ValueError):
        LearningCurve().factor(np.bool_(True))


def test_lever_value_is_not_boolean():
    with pytest.raises(ValueError):
        LeverChange(path="capex.turbine", value=np.bool_(True))
