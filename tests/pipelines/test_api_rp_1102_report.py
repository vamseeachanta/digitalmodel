"""Tests for the API RP 1102 calc-report builder (#4670, part).

Hand check of the numbers the report shows: with F = 0.72, SMYS = 52,000 psi,
S_FG = 12,000 psi and S_FL = 21,000 psi, F * SMYS = 37,440 psi,
F * S_FG = 8,640 psi and F * S_FL = 15,120 psi.
"""

import numpy as np
import pytest

from digitalmodel.pipelines.api_rp_1102 import crossing_stress_check, weld_fatigue_check
from digitalmodel.pipelines.api_rp_1102_report import crossing_report
from digitalmodel.reporting import Confidence, DataRow, DesignDataGroup

STRESS = crossing_stress_check(
    outside_diameter=12.75, wall_thickness=0.375, pressure=1000.0,
    earth_load_stress=2000.0, cyclic_hoop_stress=7560.0,
    cyclic_longitudinal_stress=4320.0, smys=52000.0, design_factor=0.72)
FATIGUE = weld_fatigue_check(
    cyclic_hoop_stress=7560.0, cyclic_longitudinal_stress=4320.0,
    girth_weld_endurance_limit=12000.0, longitudinal_weld_endurance_limit=21000.0,
    design_factor=0.72)
DATA = [DesignDataGroup(caption="Pipe", rows=[DataRow(label="D", value=12.75, unit="in")])]


def _report(**kw):
    args = dict(report_id="AE-1102-001", stress=STRESS, fatigue=FATIGUE, design_data=DATA)
    return crossing_report(**{**args, **kw})


def _rows(report):
    return {r.label: r.value for b in report.results for g in b.groups for r in g.rows}


def test_report_is_complete_and_shows_hand_checked_allowables():
    report = _report()
    assert report.completeness().complete
    rows = _rows(report)
    assert rows["F x SMYS"] == "37,440.0"
    assert rows["F x S_FG"] == "8,640.0"
    assert rows["F x S_FL"] == "15,120.0"
    assert rows["Girth weld dS_L / (F x S_FG)"] == "0.500"
    html = report.render_html()
    assert "Girth and longitudinal weld fatigue" in html and "37,440.0" in html


def test_results_are_analytical_and_examples_pending():
    report = _report()
    assert {b.confidence for b in report.results} == {Confidence.ANALYTICAL}
    assert any(v.confidence is Confidence.PENDING and "B.1" in v.claim
               for v in report.validation)


def test_verdict_needs_both_checks():
    over = weld_fatigue_check(
        cyclic_hoop_stress=7560.0, cyclic_longitudinal_stress=8640.1,
        girth_weld_endurance_limit=12000.0, longitudinal_weld_endurance_limit=21000.0,
        design_factor=0.72)
    assert _rows(_report())["Verdict"] == "PASS"
    assert _rows(_report(fatigue=over))["Verdict"] == "FAIL"


def test_exactly_on_limit_passes():
    on = weld_fatigue_check(
        cyclic_hoop_stress=0.72 * 21000, cyclic_longitudinal_stress=12000 * 0.72,
        girth_weld_endurance_limit=12000.0, longitudinal_weld_endurance_limit=21000.0,
        design_factor=0.72)
    assert _rows(_report(fatigue=on))["Verdict"] == "PASS"


def test_unit_is_shown_and_mpa_accepted():
    report = _report(stress_unit="MPa")
    assert {r.unit for b in report.results for g in b.groups for r in g.rows
            if r.label.startswith("F x")} == {"MPa"}


@pytest.mark.parametrize("kw", [
    {"stress": None}, {"stress": FATIGUE}, {"fatigue": STRESS}, {"fatigue": 1.0},
    {"report_id": ""}, {"report_id": " "}, {"report_id": "<b>x</b>"},
    {"report_id": None}, {"report_id": True}, {"report_id": np.int32(1)},
    {"report_id": "a\nb"}, {"stress_unit": "furlong"}, {"stress_unit": None},
    {"stress_unit": True}, {"design_data": []}, {"design_data": None},
    {"design_data": [1.0]}, {"design_data": "Pipe"},
])
def test_refuses_bad_input(kw):
    with pytest.raises((TypeError, ValueError)):
        _report(**kw)


@pytest.mark.parametrize("unit,scale", [("psi", 1), ("ksi", 1000)])
def test_low_pressure_report_preserves_stress_and_utilisation(unit, scale):
    stress = crossing_stress_check(
        outside_diameter=12.75, wall_thickness=0.375, pressure=38 / scale,
        earth_load_stress=2000 / scale, cyclic_hoop_stress=7560 / scale,
        cyclic_longitudinal_stress=4320 / scale, smys=52000 / scale, design_factor=0.72)
    fatigue = weld_fatigue_check(
        cyclic_hoop_stress=7560 / scale, cyclic_longitudinal_stress=4320 / scale,
        girth_weld_endurance_limit=12000 / scale, longitudinal_weld_endurance_limit=21000 / scale,
        design_factor=0.72)
    rows = _rows(_report(stress=stress, fatigue=fatigue, stress_unit=unit))
    # 38 psi × 12.75 / (2 × 0.375) = 646 psi against 0.72 × 52,000 psi.
    assert float(rows["S_Hb"]) * scale == pytest.approx(646)
    assert float(rows["S3"]) * scale == pytest.approx(-38)
    assert float(rows["S_Hb / (F x E x T x SMYS)"]) == pytest.approx(646 / 37440, rel=0.001)
    assert rows["Verdict"] == "PASS"
