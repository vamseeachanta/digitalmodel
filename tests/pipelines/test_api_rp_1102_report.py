"""Tests for the API RP 1102 calc-report builder (#4670, part).

Hand check of the numbers the report shows: with F = 0.72, SMYS = 52,000 psi,
S_FG = 12,000 psi and S_FL = 21,000 psi, F * SMYS = 37,440 psi,
F * S_FG = 8,640 psi and F * S_FL = 15,120 psi.
"""

from dataclasses import replace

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


def test_reusing_scalar_buffers_cannot_change_a_frozen_report_verdict():
    # Girth demand 4,320 psi / (0.72 * 4,800 psi) = 1.25, a failure.
    ratio = np.array(1.25)
    principal = np.array(STRESS.s1)
    stress = replace(STRESS, s1=principal)
    fatigue = replace(FATIGUE, girth_weld_allowable_stress=3456,
                      girth_weld_utilisation=ratio)
    ratio[...] = 0
    principal[...] = np.nan
    rows = _rows(_report(stress=stress, fatigue=fatigue))
    assert rows["Verdict"] == "FAIL"
    assert stress.s1 == 26060
    assert fatigue.girth_weld_utilisation == 1.25


@pytest.mark.parametrize("changes,field", [
    # Principal differences 40,130, 10,870 and -51,000 give 46,527.27 psi
    # effective > 37,440 psi, despite the stored 23,585.13 psi.
    (dict(s1=50000), "effective_stress"),
    # At p = 1,000 psi the radial stress is -p and Barlow is
    # 16,500 + p/2 = 17,000 psi > 14,976 psi (joint factor 0.4).
    (dict(s3=1000), "s3"),
    (dict(barlow_hoop_stress=0, hoop_allowable_stress=14976, hoop_utilisation=0),
     "barlow_hoop_stress"),
    # 23,585.13 / 37,440 = 0.629945 and 17,000 / 37,440 = 0.454060.
    (dict(effective_utilisation=0), "effective_utilisation"),
    (dict(hoop_utilisation=0), "hoop_utilisation"),
])
def test_inconsistent_stress_record_cannot_report_pass(changes, field):
    with pytest.raises(ValueError, match=field):
        _report(stress=replace(STRESS, **changes))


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
