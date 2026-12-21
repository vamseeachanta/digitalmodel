# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Fail-closed regressions for issue #3279, assessment/ HIGH findings.

Each test reproduces the probe recorded in the audit comment for its finding
(synthetic inputs only) and asserts that invalid or missing input now raises
or is flagged instead of returning a pass.  Units: inches, psi, MPa, mm.
"""

import math

import numpy as np
import pandas as pd
import pytest

from digitalmodel.asset_integrity.applicability import Applicability
from digitalmodel.asset_integrity.assessment.crack_fad import (
    assess_crack_like_flaw,
    critical_flaw_depth_mm,
)
from digitalmodel.asset_integrity.assessment.ffs_coordinator import (
    FFSComponent,
    assess_component,
)
from digitalmodel.asset_integrity.assessment.ffs_decision import (
    DecisionBands,
    FFSDecision,
    Verdict,
    decide,
    remaining_life,
)
from digitalmodel.asset_integrity.assessment.ffs_report import FFSReport
from digitalmodel.asset_integrity.assessment.grid_parser import GridParser
from digitalmodel.asset_integrity.assessment.level1_screener import Level1Screener
from digitalmodel.asset_integrity.assessment.level2_engine import Level2Engine
from digitalmodel.asset_integrity.assessment.level3_escalation import (
    escalate_to_level3,
    should_escalate_to_level3,
)
from digitalmodel.asset_integrity.assessment.measurement_sufficiency import (
    MeasurementSufficiency,
)
from digitalmodel.asset_integrity.assessment.pitting import assess_pitting
from digitalmodel.units import Q_

NAN, INF = math.nan, math.inf


def _component(**overrides):
    """Audit probe component: 12 in OD, 0.5 in wall, 1000 psi, 52 ksi SMYS."""
    kwargs = dict(component_id="component", design_code="B31.8",
                  nominal_od_in=12.0, nominal_wt_in=0.5,
                  design_pressure_psi=1000.0, smys_psi=52000.0,
                  corrosion_rate_in_per_yr=0.0)
    kwargs.update(overrides)
    return FFSComponent(**kwargs)


# --- A01 / A02: Level1Screener ---------------------------------------------

@pytest.mark.parametrize("kwargs, tmm", [
    (dict(design_pressure_psi=0.0, smys_psi=52000.0), 0.01),      # zero demand
    (dict(design_pressure_psi=1000.0, smys_psi=INF), 0.01),       # infinite SMYS
    (dict(design_pressure_psi=1000.0, smys_psi=NAN), 0.01),
    (dict(design_pressure_psi=-1000.0, smys_psi=52000.0), 0.5),
    (dict(design_pressure_psi=1000.0, smys_psi=52000.0), INF),    # infinite wall
    (dict(design_pressure_psi=1000.0, smys_psi=52000.0), NAN),
    (dict(design_pressure_psi=1000.0, smys_psi=52000.0, b31_design_factor=0.0), 0.5),
    (dict(design_pressure_psi=1000.0, smys_psi=52000.0, b31_design_factor=1.5), 0.5),
])
def test_a01_level1_rejects_zero_demand_and_nonfinite_inputs(kwargs, tmm):
    with pytest.raises(ValueError):
        Level1Screener("B31.8", 12.0, **kwargs).evaluate(tmm)


@pytest.mark.parametrize("od", [0.0, -12.0, NAN, INF])
def test_a01_level1_rejects_nonphysical_diameter(od):
    with pytest.raises(ValueError, match="nominal_od_in"):
        Level1Screener("B31.8", od, 1000.0, smys_psi=52000.0)


def test_a02_asme_viii_requires_an_explicit_allowable_stress():
    with pytest.raises(ValueError, match="allowable_stress_psi"):
        Level1Screener("ASME_VIII_DIV1", 12.0, 1000.0, smys_psi=52000.0).evaluate(0.5)
    supplied = Level1Screener("ASME_VIII_DIV1", 12.0, 1000.0, smys_psi=52000.0,
                              allowable_stress_psi=10000.0).evaluate(0.5)
    assert supplied["verdict"] == "FAIL_LEVEL_1"


def test_a02_coordinator_forwards_the_allowable_stress():
    with pytest.raises(ValueError, match="allowable_stress_psi"):
        assess_component(_component(design_code="ASME_VIII_DIV1"), np.full((5, 5), 0.5))
    result = assess_component(
        _component(design_code="ASME_VIII_DIV1", allowable_stress_psi=10000.0),
        np.full((5, 5), 0.5))
    assert result.level1["verdict"] == "FAIL_LEVEL_1"


# --- A03: grid readings and unmeasured cells --------------------------------

@pytest.mark.parametrize("bad", [INF, -INF, -0.1])
def test_a03_parser_rejects_infinite_and_negative_readings(bad):
    with pytest.raises(ValueError, match="grid readings"):
        GridParser.from_numpy(np.array([[0.4, bad], [0.4, 0.4]]))


def test_a03_partial_grid_is_not_cleared_by_the_coordinator():
    result = assess_component(_component(), np.array([[0.4, NAN], [NAN, NAN]]))
    assert not result.passes
    assert result.verdict not in ("ACCEPT", "MONITOR")
    assert "ffs.unmeasured_cells" in result.applicability.flags


def test_a03_engine_withholds_accept_for_unmeasured_cells():
    result = Level2Engine("GML", 12.0, 0.5, 0.2).evaluate(pd.DataFrame([[0.3, NAN]]))
    assert result["verdict"] == "NOT_EVALUATED"
    assert result["unmeasured_cells"] == 1
    assert "ffs.unmeasured_cells" in result["applicability"].flags


def test_a03_engine_rejects_an_infinite_reading():
    with pytest.raises(ValueError, match="finite"):
        Level2Engine("GML", 12.0, 0.5, 0.2).evaluate(pd.DataFrame([[0.3, INF]]))


# --- A05 / A06 / A07 / A08: Level2Engine ------------------------------------

@pytest.mark.parametrize("atype", ["GML", "LML"])
@pytest.mark.parametrize("t_min", [0.0, -0.2, NAN, INF])
def test_a05_reference_wall_must_be_finite_and_positive(atype, t_min):
    with pytest.raises(ValueError, match="t_min_in"):
        Level2Engine(atype, 12.0, 0.5, t_min).evaluate(pd.DataFrame([[0.01]]))


@pytest.mark.parametrize("od", [0.1, 0.4, 1.0])
def test_a06_nonphysical_inside_diameter_is_rejected(od):
    with pytest.raises(ValueError, match="inside diameter"):
        Level2Engine("LML", od, 0.5, 0.2)


def test_a06_folias_helpers_reject_degenerate_geometry():
    with pytest.raises(ValueError):
        Level2Engine._folias_factor(1.0, -0.3, 0.2)
    with pytest.raises(ValueError):
        Level2Engine._shell_parameter(1.0, 10.0, 0.0)


@pytest.mark.parametrize("index", [
    pd.Index(["a", "b"]), pd.Index([0.0]), pd.Index([1.0, 1.0]),
    pd.Index([2.0, 1.0]), pd.Index([0.0, 1.0, 100.0]), pd.Index([0.0, NAN]),
])
def test_a07_axial_pitch_is_not_substituted(index):
    with pytest.raises(ValueError, match="row_spacing_in"):
        Level2Engine._infer_spacing(index)


def test_a07_irregular_grid_is_refused_and_full_extent_is_used():
    thin = pd.DataFrame([[0.1], [0.1], [0.1]], index=[0, 1, 100])
    with pytest.raises(ValueError, match="irregularly spaced"):
        Level2Engine("LML", 12.0, 0.5, 0.2).evaluate(thin)
    # Flawed rows at 0 and 3 in (pitch 1 in) span 4 in, not 2 flawed rows.
    split = pd.DataFrame([[0.15], [0.5], [0.5], [0.15]], index=[0.0, 1.0, 2.0, 3.0])
    result = Level2Engine("LML", 12.0, 0.5, 0.2).evaluate(split)
    assert result["flaw_length_in"] == pytest.approx(4.0)


def test_a07_single_row_without_pitch_is_flagged():
    result = Level2Engine("LML", 12.0, 0.5, 0.2).evaluate(pd.DataFrame([[0.17, 0.5]]))
    assert "ffs.row_spacing_assumed" in result["applicability"].flags
    assert result["verdict"] != "ACCEPT"


@pytest.mark.parametrize("columns", [[0, 1], [0, 100]])
def test_a08_circumferential_extent_is_returned_as_not_evaluated(columns):
    grid = pd.DataFrame([[0.5, 0.5], [0.15, 0.15], [0.5, 0.5]], columns=columns)
    result = Level2Engine("LML", 12.0, 0.5, 0.2).evaluate(grid)
    assert "circumferential_extent" in result["not_evaluated"]


def test_a08_circumferential_gap_withholds_coordinator_clearance():
    grid = np.full((5, 5), 0.5)
    grid[2, 2] = 0.12
    result = assess_component(_component(), grid, force_type="LML")
    assert any("Circumferential extent" in note
               for note in result.details["clearance_withheld"])
    assert not result.passes


# --- A09 / A10 / A11: coordinator --------------------------------------------

def test_a09_fca_reaches_the_gml_strength_check():
    grid = np.full((5, 5), 0.4)
    baseline = assess_component(_component(fca_in=0.0), grid)
    consumed = assess_component(_component(fca_in=0.49), grid)
    assert baseline.verdict == "ACCEPT"
    assert consumed.verdict not in ("ACCEPT", "MONITOR")
    assert "ffs.consumed_ligament" in consumed.applicability.flags
    partial = assess_component(_component(fca_in=0.3), grid)
    assert partial.level1["t_mm_in"] == pytest.approx(0.1)
    assert partial.level2["t_mm_in"] == pytest.approx(0.1)
    assert partial.verdict not in ("ACCEPT", "MONITOR")


@pytest.mark.parametrize("fca", [-0.1, NAN, INF])
def test_a09_invalid_fca_is_rejected(fca):
    with pytest.raises(ValueError, match="fca_in"):
        assess_component(_component(fca_in=fca), np.full((5, 5), 0.4))


def test_a10_unsupported_component_type_is_rejected():
    assert assess_component(_component(component_type="pipe"),
                            np.full((5, 5), 0.4)).verdict == "ACCEPT"
    with pytest.raises(ValueError, match="component_type"):
        assess_component(_component(component_type="unsupported"), np.full((5, 5), 0.4))


def test_a11_insufficient_measurements_withhold_clearance():
    # Nine sound readings are below the 15-reading minimum: TAKE_MORE.
    result = assess_component(_component(), np.full((3, 3), 0.5))
    assert result.verdict == "ACCEPT"
    assert result.sufficiency_status == "TAKE_MORE"
    assert not result.passes
    assert result.to_dict()["passes"] is False
    assert result.details["clearance_withheld"]


# --- A13 / A14 / A15: decision ------------------------------------------------

def test_a13_screening_flag_cannot_override_a_failed_margin():
    assert decide(0.1, 0.9, 0, "pressure", screening_pass=True).verdict == Verdict.REPLACE
    assert decide(0.7, 0.9, 5, "pressure", screening_pass=True).verdict == Verdict.DERATE


@pytest.mark.parametrize("allowable", [NAN, INF, 0.0, -0.9])
def test_a14_allowable_margin_must_be_finite_and_positive(allowable):
    with pytest.raises(ValueError, match="margin_allowable"):
        decide(1.0, allowable, 5, "pressure", screening_pass=True)


@pytest.mark.parametrize("bands", [
    DecisionBands(monitor_band=NAN), DecisionBands(derate_floor=-0.1),
    DecisionBands(derate_floor=0.95), DecisionBands(repair_life_yr=INF),
])
def test_a14_decision_bands_are_validated(bands):
    with pytest.raises(ValueError, match="DecisionBands"):
        decide(1.0, 0.9, 5, "pressure", bands=bands)


def test_a14_negative_life_is_rejected_and_unknown_life_stays_unknown():
    with pytest.raises(ValueError, match="remaining_life_yr"):
        decide(1.0, 0.9, -5.0, "pressure")
    assert decide(1.0, 0.9, INF, "pressure").verdict == Verdict.ACCEPT


@pytest.mark.parametrize("args", [
    (0.5, 0.2, -0.01), (0.5, 0.2, NAN), (0.5, 0.2, INF), (NAN, 0.2, 0.01), (0.5, -0.2, 0.01),
])
def test_a14_remaining_life_rejects_invalid_rate_and_thickness(args):
    t_mm, t_min, rate = args
    with pytest.raises(ValueError):
        remaining_life(Q_(t_mm, "inch"), Q_(t_min, "inch"), Q_(rate, "inch/year"))


def test_a14_legacy_wrapper_escalates_a_nan_rate():
    decision = FFSDecision.decide("ACCEPT", "ACCEPT", 1.0, 0.9, 0.4, 0.2, NAN)
    assert decision["verdict"] == "ESCALATE"


def test_a15_applicability_flag_retains_a_known_rejection():
    flag = Applicability(False, ["scope"], ["different check unavailable"])
    decision = decide(0.1, 0.9, 0, "pressure", applicability=flag)
    assert decision.verdict == Verdict.REPLACE
    assert "scope" in decision.governing_criterion
    assert decision.derated is None
    # A passing margin with a raised flag is still not evaluated.
    assert decide(0.95, 0.9, 10, "pressure", applicability=flag).verdict == Verdict.ESCALATE


# --- A17: measurement sufficiency --------------------------------------------

def _sufficiency(**config):
    return MeasurementSufficiency(**config)


def test_a17_missing_margin_cannot_produce_a_sufficient_verdict():
    grid = pd.DataFrame(np.full((5, 5), 0.5))
    with pytest.raises(ValueError, match="margin_in"):
        _sufficiency().evaluate(grid, nominal_wt_in=0.5, assessment_type="GML",
                                level1_result={"verdict": "ACCEPT"},
                                level2_result={"rsf": 1.0, "rsf_a": 0.9})


@pytest.mark.parametrize("config", [
    dict(ut_tolerance_in=NAN), dict(ut_tolerance_in=0.0), dict(max_cov_gml=INF),
    dict(min_readings=0), dict(min_lml_profile_cells=2.5),
])
def test_a17_configuration_thresholds_are_validated(config):
    with pytest.raises(ValueError):
        _sufficiency(**config)


def test_a17_infinite_readings_and_invalid_rsfa_are_rejected():
    grid = pd.DataFrame(np.full((5, 5), 0.5))
    level1 = {"verdict": "ACCEPT", "margin_in": 0.2}
    bad = grid.copy()
    bad.iloc[0, 0] = INF
    with pytest.raises(ValueError, match="finite"):
        _sufficiency().evaluate(bad, nominal_wt_in=0.5, assessment_type="GML",
                                level1_result=level1, level2_result={"rsf": 1.0, "rsf_a": 0.9})
    with pytest.raises(ValueError, match="rsf_a"):
        _sufficiency().evaluate(grid, nominal_wt_in=0.5, assessment_type="GML",
                                level1_result=level1, level2_result={"rsf": 1.0, "rsf_a": NAN})


def test_a17_unevaluated_strength_escalates():
    grid = pd.DataFrame(np.full((5, 5), 0.5))
    result = _sufficiency().evaluate(
        grid, nominal_wt_in=0.5, assessment_type="GML",
        level1_result={"verdict": "ACCEPT", "margin_in": 0.2},
        level2_result={"rsf": NAN, "rsf_a": 0.9})
    assert result.status == "ESCALATE"


# --- A19: pitting equivalent LTA ---------------------------------------------

def test_a19_deep_pit_is_not_replaced_by_the_mean_pit_wall():
    result = assess_pitting(pd.DataFrame([[0.01, 0.4, 0.4, 0.4, 0.4]]),
                            nominal_od_in=12.0, nominal_wt_in=0.5, t_min_in=0.2)
    assert result["level1"]["verdict"] == "FAIL_LEVEL_1"
    level2 = result["level2"]
    assert level2["verdict"] != "ACCEPT"
    assert {"pitting.deep_ligament", "pitting.nonuniform_depth"} <= set(
        level2["applicability"].flags)


def test_a19_coordinator_escalates_the_same_pit_field():
    result = assess_component(_component(), np.array([[0.01, 0.4, 0.4, 0.4, 0.4]]),
                              force_type="PITTING", row_spacing_in=1.0)
    assert result.verdict not in ("ACCEPT", "MONITOR")
    assert "pitting.deep_ligament" in result.applicability.flags


# --- A21: Level 3 escalation -------------------------------------------------

@pytest.mark.parametrize("level1, level2", [
    ({"verdict": "FAIL_LEVEL_1"}, {"verdict": "FAIL_LEVEL_2", "rsf": NAN, "rsf_a": 0.9}),
    ({"verdict": "FAIL_LEVEL_1"}, {"verdict": "FAIL_LEVEL_2", "rsf": 0.7}),
    ({"verdict": "ACCEPT"}, {"rsf": 0.95}),
    ({"verdict": "ACCEPT"}, {"rsf": 0.95, "rsf_a": 0.0}),
    ({"verdict": "ACCEPT"}, {"verdict": "NOT_EVALUATED", "rsf": 0.95, "rsf_a": 0.9}),
    ({"verdict": "UNKNOWN"}, {"verdict": "ACCEPT", "rsf": 0.95, "rsf_a": 0.9}),
    ({"verdict": "ACCEPT"}, {"verdict": "ACCEPT", "rsf": 0.95, "rsf_a": 0.9,
                             "applicability": Applicability(False, ["scope"], ["x"])}),
    ({"verdict": "ACCEPT"}, {"verdict": "ACCEPT", "rsf": 0.95, "rsf_a": 0.9,
                             "applicability": {"ok": False, "flags": ["scope"]}}),
])
def test_a21_unknown_failed_or_flagged_results_escalate(level1, level2):
    triggered, reasons = should_escalate_to_level3(level1, level2)
    assert triggered and reasons
    handoff = escalate_to_level3({}, {}, {}, level1, level2)
    assert handoff.triggered
    assert "closed-form result stands" not in handoff.notes


def test_a21_passing_case_still_does_not_escalate():
    assert should_escalate_to_level3(
        {"verdict": "FAIL_LEVEL_1"}, {"verdict": "ACCEPT", "rsf": 0.95, "rsf_a": 0.9},
    ) == (False, [])


# --- A23 / A24: report -------------------------------------------------------

def _report(decision, **kwargs):
    return FFSReport.generate_html(pd.DataFrame(np.full((3, 3), 0.45)), decision,
                                   "X", 12.0, 0.5, 0.2, "B31.8", 1000.0, **kwargs)


def test_a23_action_cannot_relabel_a_worse_verdict():
    with pytest.raises(ValueError, match="conflicts"):
        _report({"verdict": "REPLACE", "action": "ACCEPT", "rsf": 0.1})
    with pytest.raises(ValueError, match="conflicts"):
        _report({"verdict": "REPLACE", "action": "CONTINUE", "asset_class": "mooring_chain",
                 "rsf": 0.1})
    html = _report({"verdict": "REPLACE", "action": "REPLACE LINE",
                    "asset_class": "mooring_chain", "rsf": 0.1})
    assert "REPLACE LINE" in html


def test_a24_embedded_applicability_withholds_the_level2_badge():
    html = _report({"verdict": "ESCALATE", "rsf": 1.0, "rsf_a": 0.9,
                    "applicability": {"ok": False, "flags": ["scope"],
                                      "notes": ["unsupported"]}})
    assert "applicability-flags" in html
    level2 = html.split("4. Level 2 Assessment")[1].split("</table>")[0]
    assert "<strong>ACCEPT</strong>" not in level2
    assert "NOT_EVALUATED" in level2


def test_a24_failed_mechanism_level1_is_not_shown_as_accept():
    html = _report({"verdict": "REPAIR", "rsf": 0.95, "rsf_a": 0.9,
                    "level1_verdict": "FAIL_LEVEL_1", "level2_verdict": "ACCEPT"})
    level1 = html.split("3. Level 1 Assessment")[1].split("</table>")[0]
    assert "<strong>FAIL</strong>" in level1


# --- A26: crack FAD ----------------------------------------------------------

_FLAW = dict(a_mm=2.0, c_mm=5.0, t_mm=10.0, sigma_m_mpa=100.0,
             sigma_y_mpa=350.0, sigma_u_mpa=500.0)


@pytest.mark.parametrize("k_mat", [INF, -1.0, 0.0, NAN])
def test_a26_nonfinite_or_nonpositive_toughness_is_rejected(k_mat):
    with pytest.raises(ValueError, match="k_mat"):
        assess_crack_like_flaw(**_FLAW, k_mat=k_mat)


@pytest.mark.parametrize("override", [
    dict(sigma_y_mpa=NAN), dict(sigma_u_mpa=300.0), dict(sigma_u_mpa=350.0),
    dict(e_mpa=0.0), dict(width_mm=INF), dict(sigma_m_mpa=NAN), dict(sigma_b_mpa=INF),
    dict(sigma_m_mpa=-100.0),
])
def test_a26_material_geometry_and_load_domain_is_checked(override):
    with pytest.raises(ValueError):
        assess_crack_like_flaw(**{**_FLAW, **override}, k_mat=100.0)


def test_a26_critical_depth_inherits_the_guards():
    with pytest.raises(ValueError, match="k_mat"):
        critical_flaw_depth_mm(length_mm=10.0, t_mm=10.0, sigma_m_mpa=100.0,
                               sigma_y_mpa=350.0, sigma_u_mpa=500.0, k_mat=INF)
    with pytest.raises(ValueError, match="max_depth_fraction"):
        critical_flaw_depth_mm(length_mm=10.0, t_mm=10.0, sigma_m_mpa=100.0,
                               sigma_y_mpa=350.0, sigma_u_mpa=500.0, k_mat=100.0,
                               max_depth_fraction=NAN)


def test_a26_valid_flaw_still_assessed():
    result = assess_crack_like_flaw(**_FLAW, k_mat=100.0)
    assert math.isfinite(result.margin) and result.margin > 0


@pytest.mark.parametrize("supplied, embedded", [
    (Applicability(ok=False), None),
    (Applicability(ok=False, flags=["scope"]), None),
    (None, {"ok": False, "flags": ["unsupported"]}),
    (None, {"ok": False}),
])
def test_a24_raised_record_without_notes_is_not_dropped(supplied, embedded):
    decision = {"verdict": "ESCALATE", "rsf": 1.0, "rsf_a": 0.9}
    if embedded is not None:
        decision["applicability"] = embedded
    html = _report(decision, applicability=supplied)
    assert "applicability-flags" in html
    level2 = html.split("4. Level 2 Assessment")[1].split("</table>")[0]
    assert "<strong>ACCEPT</strong>" not in level2
