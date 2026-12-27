"""Synthetic wall readings in inches. Hand checks use the router and report contracts."""

import math

import numpy as np
import pandas as pd
import pytest

from digitalmodel.asset_integrity.assessment.ffs_decision import FFSDecision
from digitalmodel.asset_integrity.assessment.ffs_report import FFSReport
from digitalmodel.asset_integrity.assessment.ffs_router import FFSRouter
from digitalmodel.asset_integrity.assessment.ffs_workflow import FFSWorkflow


def _workflow(grid, nominal=0.5, **options):
    component = dict(component_id="X", design_code="B31.8", nominal_od_in=12.75,
                     nominal_wt_in=nominal, design_pressure_psi=1000, smys_psi=52000,
                     corrosion_rate_in_per_yr=0.005)
    block = dict(component=component, grid=grid, row_spacing_in=1.0, **options)
    return FFSWorkflow().router({"basename": "ffs", "ffs_assessment": block})["ffs"]


def _report(grid, decision, pressure=1000):
    return FFSReport.generate_html(pd.DataFrame(grid), decision, "X", 12.75, 0.5,
                                   0.3, "B31.8", pressure)


def test_exact_ten_percent_is_neither_degraded_nor_a_pit():
    # 0.360 / 0.400 = 90%. Only losses strictly greater than 10% count.
    grid = pd.DataFrame(np.full((10, 10), 0.4))
    grid.iloc[::2, 3] = 0.36
    route = FFSRouter.classify(grid, 12, 0.4)
    assert route["pitting"]["pit_count"] == 0
    assert route["assessment_type"] == "LML"
    grid.iloc[:, :] = 0.36
    assert FFSRouter.classify(grid, 12, 0.4)["degraded_fraction"] == 0
    grid.iloc[:5, :5] = 0.359
    route = FFSRouter.classify(grid, 12, 0.4)
    assert route["degraded_fraction"] == 25 / 100
    assert route["assessment_type"] == "GML"


@pytest.mark.parametrize("force", [None, "LML"])
def test_remote_wall_at_ten_percent_still_governs_strength(force):
    grid = np.full((8, 8), 0.360)
    grid[2:5, 3] = 0.250
    result = _workflow(grid, nominal=0.400, force_type=force)
    # B31.8 wall = PD/(2SF). Three one-inch rows, 61 remote readings.
    wall = 1000 * 12.75 / (2 * 52000 * 0.72)
    lam = 1.285 * 3 / math.sqrt((12.75 - 2 * wall) * wall)
    mt = math.sqrt(1 + 0.48 * lam**2)
    rt = 0.250 / 0.360
    rsf = rt / (1 - (1 - rt) / mt)
    assert result["rsf"] == pytest.approx(rsf)
    assert result["rerated_pressure_psi"] == pytest.approx(1000 * rsf / 0.9)
    assert result["verdict"] == "RE_RATE"
    assert not result["passes"]
    # Only 3 cells resolve the flaw. The default LML minimum is 5.
    assert result["sufficiency_status"] == "TAKE_MORE"


@pytest.mark.parametrize("od, wt", [(12, math.nan), (12, 0), (12, -1), (12, True),
                                    (12, None), (1, 0.5), (math.inf, 0.5)])
@pytest.mark.parametrize("force", [None, "GML"])
def test_routing_needs_a_physical_reference_wall(od, wt, force):
    with pytest.raises((TypeError, ValueError), match="nominal_"):
        FFSRouter.classify(pd.DataFrame([[0.4]]), od, wt, force_type=force)


@pytest.mark.parametrize("grid", [None, pd.DataFrame(), pd.DataFrame([[math.nan]]),
                                  pd.DataFrame([[-1]]), pd.DataFrame([[math.inf]]),
                                  pd.DataFrame([[True]])])
def test_no_fraction_without_measured_wall(grid):
    with pytest.raises(ValueError, match="grid"):
        FFSRouter.classify(grid, 12, 0.5)


def test_forced_route_without_readings_has_no_degraded_fraction():
    route = FFSRouter.classify(pd.DataFrame([[math.nan]]), 12, 0.5, force_type="PITTING")
    assert math.isnan(route["degraded_fraction"])


@pytest.mark.parametrize("bad", [True, np.bool_(True), "0.500"])
def test_workflow_refuses_non_measurements_before_float_cast(bad):
    grid = [[0.5] * 8 for _ in range(8)]
    grid[0][0] = bad
    with pytest.raises(ValueError, match="grid"):
        _workflow(grid)


@pytest.mark.parametrize("bad", [True, math.inf, -1, "0.4"])
def test_no_level_one_margin_from_invalid_reading(bad):
    with pytest.raises(ValueError, match="grid"):
        _report([[bad]], {"level1_verdict": "ACCEPT"})


def test_non_string_override_is_a_named_input_error():
    with pytest.raises(ValueError, match="force_type"):
        _workflow([[0.5]], force_type=True)


@pytest.mark.parametrize("fields", [
    {"rsf": True}, {"rsf_a": 0}, {"rsf_a": True}, {"rsf": 1.2},
    {"remaining_life_yr": True}, {"remaining_life_yr": math.inf, "corrosion_rate_in_per_yr": False},
    {"verdict": "RE_RATE", "rerated_mawp_psi": True},
    {"verdict": "RE_RATE", "rerated_mawp_psi": math.nan},
])
def test_report_refuses_invalid_decision_numbers(fields):
    decision = dict(rsf=0.96, rsf_a=0.9, level2_verdict="ACCEPT")
    decision.update(fields)
    with pytest.raises((TypeError, ValueError), match="|".join(fields)):
        _report([[0.4]], decision)


@pytest.mark.parametrize("ok", ["false", math.nan, 1])
def test_truthy_non_boolean_does_not_qualify_a_method(ok):
    page = _report([[0.4]], dict(verdict="ACCEPT", level2_verdict="ACCEPT",
                                 rsf=0.96, rsf_a=0.9, applicability={"ok": ok}))
    assert "Assessment Verdict</td><td><strong>NOT EVALUATED" in page
    assert "applicability-flags" in page


@pytest.mark.parametrize("wall, rate, life, rate_text", [
    (0.3032, 0.02, "0.16", "0.0200"),  # (0.3032 - 0.3000) / 0.02
    (0.3100, 0.00004, "250.0", "0.00004"),  # 0.010 / 0.00004
])
def test_report_preserves_short_life_and_small_rate(wall, rate, life, rate_text):
    decision = FFSDecision.decide("ACCEPT", "ACCEPT", 0.96, 0.9, wall, 0.3, rate)
    page = _report([[wall]], decision)
    assert f">{life} yr<" in page
    assert page.count(f">{rate_text} in/yr<") == 2


def test_rerating_never_rounds_up_in_the_report_table():
    decision = dict(verdict="RE_RATE", rsf=0.8, rsf_a=0.9, rerated_mawp_psi=160 / 9)
    page = _report([[0.4]], decision, pressure=20)
    # 20 x 0.8 / 0.9 = 160/9 psi. 18 psi exceeds that limit by 1.25%.
    assert "18 psi" not in page
    assert f">{160 / 9} psi<" in page


def test_report_does_not_relax_the_given_strength_criterion():
    decision = FFSDecision.decide("ACCEPT", "FAIL_LEVEL_2", 0.902, 0.904, 0.4, 0.3,
                                  0.01, design_pressure_psi=1000)
    page = _report([[0.4]], decision)
    assert page.count("Allowable RSF (RSFa)</td><td>0.904<") == 2
    assert "[0.50, 0.904)" in page


def test_forced_pitting_report_without_observations_withholds_wall_numbers(tmp_path):
    # Review round 2, point 1: the explicit route stays unevaluated and still reports.
    result = _workflow(np.full((8, 8), np.nan), force_type="PITTING",
                       output_dir=str(tmp_path), report_date="2026-12-26")
    assert result["verdict"] == "ESCALATE"
    html = next(tmp_path.rglob("*.html")).read_text(encoding="utf-8")
    # The appendix lists raw cells, where an unmeasured cell is blank data.
    assessed = html.split("<h2>1.")[1].split("<h2>6.")[0]
    assert "nan" not in assessed.lower()
    assert "inf" not in assessed.lower().replace("info", "")
    level1 = html.split("<h2>3.")[1].split("<h2>4.")[0]
    level2 = html.split("<h2>4.")[1].split("<h2>5.")[0]
    assert "ACCEPT" not in level1
    assert "Area-Averaged Thickness (t_am)</td><td>Not evaluated" in level2
    assert "Minimum Measured Thickness (t_mm)</td><td>Not evaluated" in level2
    life = html.split("<h2>5.")[1].split("<h2>6.")[0]
    assert "Current Minimum Thickness (t_mm)</td><td>Not evaluated</td>" in life
    assert "Estimated Remaining Life</td><td><strong>Not evaluated" in life
    assert "RSF=Not evaluated" in html


def test_report_level1_without_measured_wall_is_not_evaluated():
    html = FFSReport._section_level1(math.nan, 0.3, "B31.8", level1_verdict="FAIL_LEVEL_1")
    assert "NOT EVALUATED" in html
    assert ">FAIL<" not in html


def test_one_call_pitting_without_observations_keeps_level2_result():
    # Review round 2, point 2: no observations give no route, not an exception.
    from digitalmodel.asset_integrity.assessment.pitting import assess_pitting

    out = assess_pitting(pd.DataFrame(np.full((8, 8), np.nan)), nominal_od_in=12.75,
                         nominal_wt_in=0.5, t_min_in=0.3)
    assert out["level2"]["verdict"] == "NOT_EVALUATED"
    assert out["routing"]["rule"] == "NO_MEASUREMENTS"
    assert out["routing"]["part"] is None
    with pytest.raises(ValueError, match="no measured cell"):
        FFSRouter.classify(pd.DataFrame(np.full((8, 8), np.nan)), 12.75, 0.5)


def test_unavailable_route_reads_without_a_part():
    basis = {"rule": "NO_MEASUREMENTS", "part": None,
             "reason": "Routing unavailable: the grid has no measured cell.", "reference": None}
    html = FFSReport._section_actions([], basis)
    assert "<p>Routing unavailable: the grid has no measured cell.</p>" in html
    assert "None" not in html


@pytest.mark.parametrize("wt", [math.nan, True, 0, None])
def test_unavailable_route_still_checks_the_reference_wall(wt):
    from digitalmodel.asset_integrity.assessment.ffs_router import routing_basis_or_unavailable

    with pytest.raises((TypeError, ValueError), match="nominal_wt_in"):
        routing_basis_or_unavailable(pd.DataFrame([[math.nan]]), 12.75, wt)
