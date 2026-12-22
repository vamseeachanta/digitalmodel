"""Design limits, overall status and input checks of the catenary riser modules."""

from __future__ import annotations

from types import SimpleNamespace

import pytest

from digitalmodel.subsea.catenary_riser import models, report
from digitalmodel.subsea.catenary_riser.planning import PlanningLimits
from digitalmodel.subsea.catenary_riser.simple_catenary import SimpleCatenaryAnalyzer

RESULT = SimpleNamespace(top_tension=1000.0, touchdown_angle=5.0, max_curvature=0.002)


def _check(**limits):
    return SimpleCatenaryAnalyzer().check_design_limits(RESULT, **limits)


def test_each_limit_is_checked_and_a_value_at_the_limit_passes():
    assert _check(max_top_tension=1000.0, min_touchdown_angle=5.0, max_curvature=0.002) == {
        "top_tension_ok": True, "touchdown_angle_ok": True, "curvature_ok": True, "all_pass": True}
    assert _check(max_top_tension=999.0, max_curvature=0.002) == {
        "top_tension_ok": False, "curvature_ok": True, "all_pass": False}
    assert _check(min_touchdown_angle=5.1)["all_pass"] is False


def test_no_limit_is_not_a_pass():
    """#2756: all([]) is True, so an empty limit set used to report all_pass for an unchecked riser."""
    with pytest.raises(ValueError, match="at least one limit"):
        _check()
    with pytest.raises(ValueError, match="at least one limit"):
        _check(max_top_tension=None, min_touchdown_angle=None, max_curvature=None)


def test_a_limit_of_zero_is_a_limit():
    """Zero allowable tension or curvature must fail a loaded riser, not skip the check."""
    assert _check(max_top_tension=0.0) == {"top_tension_ok": False, "all_pass": False}
    assert _check(max_curvature=0.0) == {"curvature_ok": False, "all_pass": False}
    assert _check(min_touchdown_angle=0.0) == {"touchdown_angle_ok": True, "all_pass": True}


@pytest.mark.parametrize("strength, fatigue, codes, gaps, expected", [
    (["PASS"], ["PASS"], ["PASS"], [], "PASS"),
    (["PASS"], ["MARGINAL"], ["PASS"], [], "MARGINAL"),
    (["MARGINAL"], ["N/A"], [], [], "N/A"),
    (["N/A"], [], ["FAIL"], ["no source"], "FAIL"),
    (["PASS"], [], [], ["no source"], "N/A"),
    ([], [], [], [], "N/A"),
])
def test_overall_status_is_the_worst_case(strength, fatigue, codes, gaps, expected):
    rows = [[SimpleNamespace(status=s) for s in group] for group in (strength, fatigue, codes)]
    data = SimpleNamespace(strength_results=rows[0], fatigue_results=rows[1], code_checks=rows[2], evidence_issues=gaps)
    assert report.RiserReportData.overall_status.fget(data) == expected


def test_report_data_must_be_a_report_or_a_mapping():
    with pytest.raises(TypeError):
        report._coerce(["not", "a", "report"])


def test_materials_and_fluids_by_name():
    assert models.get_material("API5L X65") is models.STEEL_API_5L_X65
    assert models.get_fluid("Seawater") is models.SEAWATER and models.get_fluid("empty") is models.AIR
    with pytest.raises(ValueError, match="Unknown material: X52"):
        models.get_material("X52")
    with pytest.raises(ValueError, match="Unknown fluid: brine"):
        models.get_fluid("brine")


LIMITS = dict(min_depth=100.0, max_depth=2000.0, max_top_tension=1e6, min_bottom_tension=0.0, max_curvature=0.01,
              max_span=500.0, max_suspended_length=3000.0, max_hang_off_angle=20.0)


@pytest.mark.parametrize("change, message", [({"max_span": -1.0}, "max_span"), ({"max_curvature": float("nan")}, "max_curvature"),
                                             ({"min_depth": 3000.0}, "min_depth"), ({"max_hang_off_angle": 91.0}, "90 degrees")])
def test_planning_limits_are_checked(change, message):
    PlanningLimits(**LIMITS)
    with pytest.raises(ValueError, match=message):
        PlanningLimits(**{**LIMITS, **change})


def test_the_geometry_solver_needs_a_line_longer_than_the_depth():
    with pytest.raises(ValueError, match="length > depth"):
        SimpleCatenaryAnalyzer()._solve_H_from_geometry(z=100.0, x=50.0, L=100.0, w=10.0)
    with pytest.raises(ValueError, match="horizontal_tension"):
        SimpleCatenaryAnalyzer()._solve_catenary_from_H(None, H=0.0, z=100.0, w=10.0)
