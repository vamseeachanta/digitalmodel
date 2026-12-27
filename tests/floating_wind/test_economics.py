"""Tests for the floating-wind LCOE/TOTEX core engine (issue #1221).

Closed-form / licence-free. The anchor is the public Wood/OREC base case
(~$184/MWh); the remaining tests pin structural relationships (component split
sums to LCOE, sensible monotonic responses) rather than magic numbers.
"""

import math

import numpy as np
import pytest
from pydantic import ValidationError

from digitalmodel.floating_wind.collaboration import JointIndustryProject
from digitalmodel.floating_wind.economics import (
    ProjectEconomics,
    annual_energy_production_mwh,
    base_case,
    compute_lcoe,
    opex_year_usd,
)
from digitalmodel.floating_wind.economics_report import lcoe_data_sheet
from digitalmodel.floating_wind.qualification import ConceptMaturity, default_criteria, score_concept
from digitalmodel.floating_wind.reliability import ReliabilityScenario, apply_reliability
from digitalmodel.floating_wind.scaling import ComponentScaling, EconomiesOfScale
from digitalmodel.floating_wind.standardization import LearningCurve
from digitalmodel.floating_wind.sweep import DriverScenario, LeverChange, apply_change, run_sweep

# Wood/OREC base case anchor, from the deck.
_WOOD_BASE_LCOE = 184.0
_TOL = 0.02  # +/- 2%


@pytest.fixture
def econ() -> ProjectEconomics:
    return base_case()


def test_base_case_reproduces_wood_184(econ):
    """The packaged base case must reproduce the deck's $184/MWh anchor."""
    lcoe = compute_lcoe(econ).lcoe_usd_per_mwh
    assert lcoe == pytest.approx(_WOOD_BASE_LCOE, rel=_TOL)


def test_base_case_farm_size(econ):
    """15 MW x 33 turbines -> 495 MW."""
    assert econ.farm_capacity_mw == pytest.approx(495.0)
    assert econ.farm_capacity_kw == pytest.approx(495_000.0)


def test_component_split_sums_to_lcoe(econ):
    """capex + opex + decomex per-MWh split must reconstitute the LCOE."""
    r = compute_lcoe(econ)
    total = r.capex_per_mwh + r.opex_per_mwh + r.decomex_per_mwh
    assert total == pytest.approx(r.lcoe_usd_per_mwh, rel=1e-9)
    # CAPEX dominates first-of-kind floating LCOE.
    assert r.capex_per_mwh > r.opex_per_mwh > r.decomex_per_mwh


def test_discounted_totex_over_energy_equals_lcoe(econ):
    r = compute_lcoe(econ)
    assert r.totex_discounted_usd / r.energy_discounted_mwh == pytest.approx(
        r.lcoe_usd_per_mwh, rel=1e-12
    )


def test_aep_matches_capacity_factor(econ):
    aep = annual_energy_production_mwh(econ)
    assert aep == pytest.approx(495.0 * 8760.0 * 0.5)


def test_higher_capacity_factor_lowers_lcoe(econ):
    base = compute_lcoe(econ).lcoe_usd_per_mwh
    better = compute_lcoe(econ.model_copy(update={"capacity_factor": 0.60}))
    assert better.lcoe_usd_per_mwh < base


def test_higher_opex_raises_lcoe(econ):
    base = compute_lcoe(econ).lcoe_usd_per_mwh
    worse = compute_lcoe(
        econ.model_copy(update={"opex_per_kw_year": econ.opex_per_kw_year * 1.5})
    )
    assert worse.lcoe_usd_per_mwh > base


def test_longer_design_life_lowers_lcoe(econ):
    """Deck slide 7: 25 -> 30 year design life drops LCOE (CAPEX spread wider)."""
    base = compute_lcoe(econ).lcoe_usd_per_mwh
    fin30 = econ.financial.model_copy(update={"design_life_years": 30})
    longer = compute_lcoe(econ.model_copy(update={"financial": fin30}))
    assert longer.lcoe_usd_per_mwh < base


def test_opex_escalates_with_inflation(econ):
    """OPEX escalates from the year-1 basis at the inflation rate."""
    y1 = opex_year_usd(econ, 1)
    y2 = opex_year_usd(econ, 2)
    assert y2 == pytest.approx(y1 * (1.0 + econ.financial.inflation_rate))
    with pytest.raises(ValueError):
        opex_year_usd(econ, 0)


def test_zero_inflation_is_constant_opex(econ):
    fin = econ.financial.model_copy(update={"inflation_rate": 0.0})
    flat = econ.model_copy(update={"financial": fin})
    assert opex_year_usd(flat, 1) == pytest.approx(opex_year_usd(flat, 10))


def test_from_mapping_roundtrip(econ):
    data = econ.model_dump()
    rebuilt = ProjectEconomics.from_mapping(data)
    assert compute_lcoe(rebuilt).lcoe_usd_per_mwh == pytest.approx(
        compute_lcoe(econ).lcoe_usd_per_mwh
    )


def test_invalid_discount_rate_rejected():
    with pytest.raises(ValidationError):
        ProjectEconomics(
            turbine_rating_mw=15.0,
            turbine_count=33,
            capacity_factor=0.5,
            financial={
                "discount_rate": 1.5,  # out of (0, 1)
                "design_life_years": 25,
            },
            capex={
                "turbine": 2356.0,
                "substructure": 2278.0,
                "mooring": 707.0,
                "array_cable": 393.0,
                "export_cable": 628.0,
                "installation": 1100.0,
                "development": 392.0,
            },
            opex_per_kw_year=140.0,
        )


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


def _one_cable_criterion():
    from digitalmodel.floating_wind.qualification import Criterion, QualificationCriteria
    return QualificationCriteria(criteria=[Criterion(key="cable", weight=1.0)])


def test_edited_jip_cannot_earn_credit():
    """One cable criterion at 0.55: a single 0.10 JIP gives 0.65, conditional."""
    from digitalmodel.floating_wind.collaboration import (
        CollaborationProgram, requalify_with_collaboration)
    concept = ConceptMaturity(name="pilot", scores={"cable": 0.55})
    jip = JointIndustryProject(name="pilot", targets=["cable"], maturity_uplift=0.10)
    program = CollaborationProgram(jips=[jip])
    _, after = requalify_with_collaboration(concept, program, _one_cable_criterion())
    assert after.score == pytest.approx(0.65)
    assert after.verdict == "conditional"
    jip.targets.append("cable")  # mutable list edited after construction
    with pytest.raises(ValueError, match="duplicate"):
        JointIndustryProject.model_validate(jip)
    # The program holds its own validated copy, so the edit does not reach it ...
    _, after = requalify_with_collaboration(concept, program, _one_cable_criterion())
    assert after.score == pytest.approx(0.65)
    # ... and an edit of the program's own project is refused before scoring.
    program.jips[0].targets.append("cable")
    with pytest.raises(ValueError, match="duplicate"):
        requalify_with_collaboration(concept, program, _one_cable_criterion())


@pytest.mark.parametrize("uplift", [True, np.True_, float("nan"), None, np.timedelta64(1, "D"),
                                    np.inf, 1.5, 0.0, -0.1, "0.1x", complex(0.1, 0)])
def test_edited_uplift_cannot_earn_credit(uplift):
    from digitalmodel.floating_wind.collaboration import (
        CollaborationProgram, requalify_with_collaboration)
    concept = ConceptMaturity(name="pilot", scores={"cable": 0.55})
    jip = JointIndustryProject(name="pilot", targets=["cable"], maturity_uplift=0.10)
    program = CollaborationProgram(jips=[jip])
    with pytest.raises(ValueError):
        program.jips[0].maturity_uplift = uplift  # assignment is validated
    object.__setattr__(program.jips[0], "maturity_uplift", uplift)  # bypass it
    with pytest.raises(ValueError):
        requalify_with_collaboration(concept, program, _one_cable_criterion())


def test_numpy_uplift_still_accepted():
    from digitalmodel.floating_wind.collaboration import CollaborationProgram
    jip = JointIndustryProject(name="p", targets=["cable"], maturity_uplift=np.float32(0.25))
    assert CollaborationProgram(jips=[jip]).total_uplift() == {"cable": pytest.approx(0.25)}
