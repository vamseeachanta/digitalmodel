"""Residual fail-open variants of #3279 in asset_integrity/assessment.

Each test reproduces the probe that returned a pass (or an affirmative
recommendation) for a missing or impossible input, and pins the fail-closed
outcome.
"""

import math

import numpy as np
import pandas as pd
import pytest

from digitalmodel.asset_integrity import pipeline_defect_screen as pds
from digitalmodel.asset_integrity.assessment import (
    FFSComponent,
    FFSReport,
    MeasurementSufficiency,
    assess_component,
    assess_pitting,
    decide,
)


# --- A14: zero / impossible remaining life with an explicit screening pass ----
@pytest.mark.parametrize("life, expected", [
    (0.0, "REPAIR"),          # exhausted life: repair-life branch
    (-math.inf, "ESCALATE"),  # impossible life: not evaluated
])
def test_a14_explicit_pass_does_not_accept_zero_or_impossible_life(life, expected):
    d = decide(1, .9, life, "pressure", screening_pass=True)
    assert d.verdict.value == expected
    assert d.verdict.value not in ("ACCEPT", "MONITOR")


def test_a14_negative_finite_life_is_rejected():
    with pytest.raises(ValueError, match="remaining_life_yr"):
        decide(1, .9, -5.0, "pressure", screening_pass=True)


# --- A15: an unflagged numeric failure survives other methods' flags ----------
def _pds_reference():
    return dict(
        component_id="PIPE", nominal_od_in=30.0, nominal_wt_in=0.375,
        smys_psi=52000.0, smts_psi=66700.0, design_pressure_psi=800.0,
        axial_stress_psi=10000.0, safety_factor=1.39, usage_factor=0.72,
        length_confirmed=True, axial_design_factor=0.72,
        axial_positions_in=[0.0, 4.0, 8.0], circumferential_width_in=4.0,
        grid=[[0.225, 0.3], [0.225, 0.275], [0.225, 0.3]],
    )


def test_a15_depth_flag_keeps_unflagged_axial_failure():
    inputs = _pds_reference()
    inputs["axial_stress_psi"] = 1e9
    inputs["grid"][1][0] = 0.03  # depth applicability flag on pressure methods
    result = pds.assess(inputs)
    decision = result["decision"]
    rows = {row["method"]: row for row in result["methods"]}
    circ = rows["Circumferential net-section"]
    assert circ["applicability"]["ok"] is True
    assert circ["allowable_axial_stress_psi"] == pytest.approx(35959.6, abs=0.1)
    assert result["applicability"]["ok"] is False
    # Was ESCALATE with demand_limits_psi=None and no mention of the axial row.
    assert decision["verdict"] == "DERATE"
    assert decision["action"] == "REDUCE AXIAL STRESS"
    assert result["governing_method"] == "Circumferential net-section"
    assert decision["margin"] == pytest.approx(circ["margin"])
    assert decision["demand_limits_psi"] == {
        "pressure": None,
        "axial_membrane_stress": pytest.approx(circ["allowable_axial_stress_psi"]),
    }
    criterion = decision["governing_criterion"]
    assert "Circumferential net-section" in criterion
    assert "allowable=35959.612 psi" in criterion
    assert "not established" in criterion
    assert decision["derated"] is None


def test_a15_depth_flag_without_unflagged_failure_still_escalates():
    inputs = _pds_reference()
    inputs["grid"][1][0] = 0.03
    decision = pds.assess(inputs)["decision"]
    assert decision["verdict"] == "ESCALATE"
    assert decision["demand_limits_psi"] is None


# --- A17: measurement sufficiency validates nominal wall and margin sign -------
_GRID25 = pd.DataFrame(np.full((5, 5), .5))


def test_a17_nan_nominal_wall_is_rejected():
    with pytest.raises(ValueError, match="nominal_wt_in"):
        MeasurementSufficiency().evaluate(
            _GRID25, nominal_wt_in=math.nan, assessment_type="LML",
            level1_result={"verdict": "ACCEPT", "margin_in": .2},
            level2_result={"rsf": 1, "rsf_a": .9},
        )


def test_a17_level1_accept_with_negative_margin_is_rejected():
    with pytest.raises(ValueError, match="margin_in"):
        MeasurementSufficiency().evaluate(
            _GRID25, nominal_wt_in=.5, assessment_type="GML",
            level1_result={"verdict": "ACCEPT", "margin_in": -.1},
            level2_result={"rsf": 1, "rsf_a": .9},
        )


# --- A20: assumed axial pitch withholds the equivalent-LTA ACCEPT -------------
def test_a20_assumed_row_spacing_withholds_level2_accept():
    grid = pd.DataFrame([[.17, .5, .17, .5]])
    level2 = assess_pitting(grid, nominal_od_in=12, nominal_wt_in=.5, t_min_in=.2)["level2"]
    assert "pitting.row_spacing_assumed" in level2["applicability"].flags
    assert level2["rsf"] == pytest.approx(0.9765, abs=1e-4)
    assert level2["equivalent_lta_verdict"] == "ACCEPT"
    assert level2["verdict"] == "NOT_EVALUATED"


def test_a20_physical_row_spacing_fails_level2():
    grid = pd.DataFrame([[.17, .5, .17, .5]])
    level2 = assess_pitting(
        grid, nominal_od_in=12, nominal_wt_in=.5, t_min_in=.2, row_spacing_in=10,
    )["level2"]
    assert level2["verdict"] == "FAIL_LEVEL_2"


# --- A24: report badges ---------------------------------------------------------
def _summary_section(page):
    start = page.index("1. Executive Summary")
    return page[start:page.index("</div>", start)]


def test_a24_summary_withholds_accept_when_applicability_not_ok():
    decision = {
        "verdict": "ACCEPT", "rsf": 1, "rsf_a": .9,
        "applicability": {"ok": False, "flags": ["scope"], "notes": ["unsupported"]},
    }
    page = FFSReport.generate_html(
        pd.DataFrame([[.5, .4], [.5, .5]]), decision, "C1", 12, .5, .2, "B31.8", 1000,
    )
    summary = _summary_section(page)
    assert ">ACCEPT<" not in summary
    assert "#2e7d32" not in summary  # ACCEPT green
    assert "NOT EVALUATED" in summary
    assert "[scope]" in summary


def test_a24_level1_section_absent_verdict_is_not_evaluated():
    section = FFSReport._section_level1(.4, .2, "B31.8")
    assert "NOT EVALUATED" in section
    assert "ACCEPT" not in section
    accepted = FFSReport._section_level1(.4, .2, "B31.8", level1_verdict="ACCEPT")
    assert "<strong>ACCEPT</strong>" in accepted


def test_a24_level2_section_absent_verdict_is_not_accept():
    # Same pattern as the Level 1 section: RSF 0.95 >= RSFa 0.90 numerically, but
    # a decision with no Level 2 verdict has not accepted at Level 2.
    section = FFSReport._section_level2(.95, .90, .45, .40, {})
    assert "NOT_EVALUATED" in section
    assert "<strong>ACCEPT</strong>" not in section
    accepted = FFSReport._section_level2(.95, .90, .45, .40, {"level2_verdict": "ACCEPT"})
    assert "<strong>ACCEPT</strong>" in accepted


# --- A32: coordinator repair context is never defaulted -------------------------
def _pipe():
    return FFSComponent(
        component_id="LINE-001", design_code="B31.8", nominal_od_in=12.75,
        nominal_wt_in=0.500, design_pressure_psi=1000.0, smys_psi=52_000.0,
        corrosion_rate_in_per_yr=0.005, rsf_a=0.90,
    )


def _repair_grid():
    g = np.full((6, 6), 0.50)
    g[2, 3] = 0.12
    return g


# #5415 (PRO-121): with t_c from the wall outside the pit, a 1 in long pit at
# 0.12 in gives RSF 0.68 (RE_RATE). A 0.25 in pitch keeps lambda <= 0.354, so
# M_t = 1, RSF = 1 and the zero remaining life gives the REPAIR verdict these
# repair-context tests need.
_PIT_PITCH_IN = 0.25


@pytest.mark.parametrize("context", [None, {}, {"pressure_psi": 500}])
def test_a32_incomplete_repair_context_is_not_evaluated(context):
    result = assess_component(_pipe(), _repair_grid(), repair_context=context,
                              row_spacing_in=_PIT_PITCH_IN)
    assert result.verdict == "REPAIR"
    rec = result.to_dict()["repair_recommendation"]
    # Was candidate classes C/D with a 10-yr re-inspection interval.
    assert rec["status"] == "NOT_EVALUATED"
    assert rec["candidate_classes"] == []
    assert rec["reinspection_interval_yr"] is None
    expected_missing = {
        "active_leak", "through_wall_now", "through_wall_within_repair_life",
        "service", "pressure_psi", "repair_life_yr", "axial_load", "temperature_f",
    } - set(context or {})
    assert set(rec["missing_fields"]) == expected_missing


def test_a32_complete_repair_context_is_screened():
    context = {
        "active_leak": False, "through_wall_now": False,
        "through_wall_within_repair_life": False, "service": "oil",
        "pressure_psi": 500.0, "temperature_f": 120.0, "repair_life_yr": 20.0,
        "axial_load": False,
    }
    rec = assess_component(_pipe(), _repair_grid(), repair_context=context,
                           row_spacing_in=_PIT_PITCH_IN).repair_recommendation
    assert "status" not in rec
    assert rec["candidate_classes"] == ["C", "D"]
    assert rec["reinspection_interval_yr"] == 10.0
