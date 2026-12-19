"""Life and inspection decisions for digitalmodel audit 4276, item 49."""

import math
from types import SimpleNamespace

import pytest

from digitalmodel.asset_integrity.applicability import Applicability
from digitalmodel.asset_integrity.assessment.ffs_decision import FFSDecision, Verdict, decide
from digitalmodel.asset_integrity.inspection_planning import plan_inspection
from digitalmodel.asset_integrity.rbi_screening import RBIParameters, screen_ffs_result


def pressure_decision(rate):
    return FFSDecision.decide("ACCEPT", "ACCEPT", 1.0, 0.90, 0.500, 0.400, rate)


def component(life, measured=0.500):
    # #3279 A36: the RBI adapter requires an eligible source disposition.
    return SimpleNamespace(component_id="audit-49", t_measured_min_in=measured,
                           t_min_in=0.400, rsf=1.0, rsf_a=0.90, remaining_life_yr=life,
                           verdict="ACCEPT", sufficiency_status="SUFFICIENT",
                           applicability=Applicability())


def test_rbi_unknown_pressure_projection():
    life = pressure_decision(None)["remaining_life_yr"]
    assert math.isnan(life)
    with pytest.raises(ValueError, match="remaining_life_yr"):
        screen_ffs_result(component(life), "A")


@pytest.mark.parametrize("life", [None, -math.inf, 0.0, -1.0])
def test_rbi_unusable_life_above_minimum(life):
    with pytest.raises(ValueError, match="remaining_life_yr"):
        screen_ffs_result(component(life), "A")


@pytest.mark.parametrize("rate", [math.nan, math.inf, -math.inf])
def test_required_twenty_years_needs_finite_rate(rate):
    with pytest.raises(ValueError, match="corrosion_rate.*finite"):
        plan_inspection(10.0, 7.0, 10.0, rate, required_remaining_life_years=20.0)


@pytest.mark.parametrize("field", [
    "current_mm", "required_mm", "code_max_interval_years", "required_remaining_life_years",
])
def test_nonfinite_inspection_input(field):
    inputs = dict(current_mm=10.0, required_mm=7.0, code_max_interval_years=10.0,
                  required_remaining_life_years=20.0, corrosion_rate=0.0)
    inputs[field] = math.nan
    with pytest.raises(ValueError, match=field):
        plan_inspection(**inputs)


def test_infinite_measurement_period_cannot_establish_zero_rate():
    with pytest.raises(ValueError, match="years_between"):
        plan_inspection(10.0, 7.0, 10.0, previous_mm=11.0, years_between=math.inf)


def test_unrepresentable_inspection_life():
    with pytest.raises(ValueError, match="remaining.life"):
        plan_inspection(10.0, 7.0, 10.0, math.ulp(0.0))


@pytest.mark.parametrize("rate", [None, math.nan, math.inf])
def test_pressure_verdict_with_unknown_projection(rate):
    decision = pressure_decision(rate)
    assert math.isnan(decision["remaining_life_yr"])
    assert decision["verdict"] == "ESCALATE"


@pytest.mark.parametrize("life", [None, math.nan])
def test_life_based_ffs_decision(life):
    assert decide(1.0, 0.90, life, "pressure").verdict is Verdict.ESCALATE


def test_zero_rate_retains_unbounded_life_and_code_cap():
    decision = pressure_decision(0.0)
    assert decision["verdict"] == "ACCEPT"
    assert decision["remaining_life_yr"] == math.inf
    assessment = component(decision["remaining_life_yr"])
    assessment.decision = decision  # Preserve the explicit zero-rate evidence.
    params = RBIParameters(
        code_max_interval_yr=7.0,
        band_interval_cap_yr={"LOW": 9.0, "MEDIUM": 6.0, "MEDIUM-HIGH": 4.0, "HIGH": 2.0},
    )
    result = screen_ffs_result(assessment, "A", params=params)
    assert result.inputs["corrosion_rate_mm_yr"] == 0.0
    assert result.inspection_plan.remaining_life_years is None
    # Synthetic caps: min(unbounded half-life, 7-year code cap, 9-year band cap) = 7.
    assert (result.risk_band, result.recommended_interval_yr) == ("LOW", 7.0)


@pytest.mark.parametrize("record", [{}, None])
def test_unbounded_life_without_explicit_zero_issues_no_interval(record):
    # Literal review case: 0.500 - 0.400 in allowance, class A, infinite life.
    assessment = component(math.inf, measured=0.500)
    assessment.decision = record
    with pytest.raises(ValueError, match="remaining_life_yr"):
        screen_ffs_result(assessment, "A")


def test_recorded_rate_preserves_active_corrosion_boundary():
    rate = math.nextafter(0.25 / 25.4, math.inf)
    assessment = component((0.632 - 0.400) / rate, measured=0.632)
    assessment.decision = {"corrosion_rate_in_per_yr": rate}
    explicit = screen_ffs_result(assessment, "B", corrosion_rate_in_per_yr=rate)
    recorded = screen_ffs_result(assessment, "B")
    # Life is about 23.57 years: life PoF 2 + trend bump 1, CoF 2 => score 6.
    # MEDIUM cap 6 < half-life (~11.79) and code cap 10, so interval = 6 years.
    for result in (explicit, recorded):
        assert result.inputs["corrosion_rate_mm_yr"] == rate * 25.4
        assert (result.risk_score, result.risk_band, result.recommended_interval_yr) == (
            6, "MEDIUM", 6.0,
        )


def test_recorded_rate_rejects_stale_hundred_year_projection():
    assessment = component(100.0, measured=0.500)
    assessment.decision = {"corrosion_rate_in_per_yr": 0.100}
    # Review allowance/rate = 0.100 / 0.100 = 1 year, inconsistent with 100 years.
    with pytest.raises(ValueError, match="remaining_life_yr.*conflicts.*corrosion rate"):
        screen_ffs_result(assessment, "A")


def test_recorded_rate_with_consistent_one_year_projection():
    assessment = component(1.0, measured=0.500)
    assessment.decision = {"corrosion_rate_in_per_yr": 0.100}
    result = screen_ffs_result(assessment, "A")
    assert result.inputs["remaining_life_yr"] == pytest.approx(0.100 / 0.100)
    assert result.recommended_interval_yr == pytest.approx(0.100 / 0.100 / 2.0)


@pytest.mark.parametrize("rate", [-0.010, math.nan, math.inf, -math.inf, ""])
@pytest.mark.parametrize("life,measured", [(20.0, 0.500), (math.inf, 0.500), (0.0, 0.400)])
def test_invalid_recorded_rate_issues_no_interval(rate, life, measured):
    assessment = component(life, measured=measured)
    assessment.decision = {"corrosion_rate_in_per_yr": rate}
    with pytest.raises(ValueError, match="corrosion.rate"):
        screen_ffs_result(assessment, "A")


@pytest.mark.parametrize("rate", [None, 0.0])
def test_finite_life_rejects_explicit_unknown_or_zero_record(rate):
    assessment = component(20.0)
    assessment.decision = {"corrosion_rate_in_per_yr": rate}
    with pytest.raises(ValueError, match="corrosion rate"):
        screen_ffs_result(assessment, "A")


@pytest.mark.parametrize("rate", [-0.010, math.nan, math.inf, -math.inf, ""])
def test_invalid_rate_override_issues_no_interval(rate):
    with pytest.raises(ValueError, match="corrosion.rate"):
        screen_ffs_result(component(None), "A", corrosion_rate_in_per_yr=rate)


def test_explicit_rate_can_supply_missing_projection():
    result = screen_ffs_result(component(None), "A", corrosion_rate_in_per_yr=0.010)
    assert result.inputs["remaining_life_yr"] == pytest.approx(10.0)


def test_exhausted_wall_has_zero_interval_without_rate_estimate():
    result = screen_ffs_result(component(0.0, measured=0.400), "A")
    assert result.recommended_interval_yr == 0.0
    assert result.inspection_plan.screening_status == "fail"
    assert result.inspection_plan.corrosion_rate_mm_yr is None


def test_finite_rate_meets_required_life_at_equality():
    plan = plan_inspection(10.0, 7.0, 10.0, 0.15, required_remaining_life_years=20.0)
    assert (plan.screening_status, plan.remaining_life_years) == ("pass", 20.0)
    assert plan.next_inspection_interval_years == 10.0


def test_positive_rate_overflow_cannot_claim_unbounded_pressure_life():
    decision = pressure_decision(math.ulp(0.0))
    assert math.isnan(decision["remaining_life_yr"])
    assert decision["verdict"] == "ESCALATE"


def test_invalid_projection_at_exhausted_wall():
    with pytest.raises(ValueError, match="remaining_life_yr"):
        screen_ffs_result(component(math.nan, measured=0.400), "A")


def test_register_row_with_missing_rate_cannot_be_ranked():
    import pandas as pd
    from digitalmodel.asset_integrity.rbi_screening import rbi_rank_register

    register = pd.DataFrame([dict(joint_id="audit-49", measured_avg_wt_mm=10.0,
                                  min_required_wt_mm=7.0, corrosion_rate_mm_per_year=math.nan)])
    with pytest.raises(ValueError, match="corrosion_rate.*finite"):
        rbi_rank_register(register, default_cof="C")


@pytest.mark.parametrize("record", [None, {"corrosion_rate_in_per_yr": 0.010}])
def test_exhausted_wall_echoes_only_recorded_rate(record):
    assessment = component(0.0, measured=0.400)
    assessment.decision = record
    result = screen_ffs_result(assessment, "A")
    rate = result.inspection_plan.corrosion_rate_mm_yr
    if record is None:
        assert rate is None
    else:
        assert rate == pytest.approx(0.010 * 25.4)
    assert result.recommended_interval_yr == 0.0


@pytest.mark.parametrize("recorded_rate", [math.nan, None, 0.010])
def test_unbounded_life_requires_consistent_rate_record(recorded_rate):
    assessment = component(math.inf)
    assessment.decision = {"corrosion_rate_in_per_yr": recorded_rate}
    with pytest.raises(ValueError, match="remaining_life_yr"):
        screen_ffs_result(assessment, "A")


def test_explicit_zero_override_allows_code_cap():
    result = screen_ffs_result(component(None), "A", corrosion_rate_in_per_yr=0.0)
    assert (result.risk_band, result.recommended_interval_yr) == ("LOW", 10.0)


def test_rate_derived_from_two_readings():
    plan = plan_inspection(8.5, 6.0, 10.0, previous_mm=11.0, years_between=5.0)
    assert (plan.corrosion_rate_mm_yr, plan.remaining_life_years) == (0.5, 5.0)
    assert plan.next_inspection_interval_years == 2.5


@pytest.mark.parametrize("previous,years,cap", [(7.0, 5.0, 10.0), (11.0, 0.0, 10.0),
                                                (11.0, 5.0, 0.0)])
def test_invalid_derived_plan(previous, years, cap):
    with pytest.raises(ValueError):
        plan_inspection(10.0, 7.0, cap, previous_mm=previous, years_between=years)


@pytest.mark.parametrize("recorded_rate", [math.nan, math.inf, 0.0])
def test_finite_projection_with_unusable_recorded_rate(recorded_rate):
    assessment = component(20.0)
    assessment.decision = {"corrosion_rate_in_per_yr": recorded_rate}
    with pytest.raises(ValueError, match="corrosion rate"):
        screen_ffs_result(assessment, "A")
