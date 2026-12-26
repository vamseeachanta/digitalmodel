"""code_sensitivity for the allowable operating pressure of a pipe with one blunt corrosion defect.

Hand values: 508 mm x 12.7 mm pipe (D/t = 40), API 5L L360 (X52): SMYS 360 MPa, SMTS 460 MPa. Defect 5.08 mm deep
(d/t = 0.40) and 254 mm long, so z = L^2/(D t) = 254^2/(508 x 12.7) = 10. Design factor F = 0.72; MAOP 11.45 MPa.

ASME B31G (2012), original: flow 1.1 x 360 = 396 MPa; defect-free 2 x 396 x 12.7/508 = 19.8 MPa; M = sqrt(1 + 0.8 x 10)
  = 3; A/A0 = 2/3 x 0.40 = 0.26667; P_f = 19.8 x 0.73333/(1 - 0.26667/3) = 15.93659 MPa; safe 0.72 P_f = 11.47434 MPa.
ASME B31G (2012), modified: flow 360 + 68.94757 (10 ksi) = 428.94757 MPa; defect-free 21.44738 MPa;
  M = sqrt(1 + 0.6275 x 10 - 0.003375 x 100) = 2.63391; A/A0 = 0.85 x 0.40 = 0.34;
  P_f = 21.44738 x 0.66/(1 - 0.34/2.63391) = 16.25334 MPa; safe 0.72 P_f = 11.70240 MPa.
DNV-RP-F101 (October 2010) Part B, Sec. 8.2: Q = sqrt(1 + 0.31 x 10) = 2.02485; defect-free 2 x 12.7 x 460/(508 - 12.7)
  = 23.58974 MPa; P_cap = 23.58974 x 0.6/(1 - 0.4/2.02485) = 17.63820 MPa; safe 0.9 x 0.72 x P_cap = 11.42955 MPa.
At 11.45 MPa both B31G methods pass and DNV-RP-F101 fails; the spread is 11.70240/11.42955 = 1.02387.
"""
from __future__ import annotations

import math

import pytest

from digitalmodel.code_sensitivity import REGISTRY, code_sensitivity
from digitalmodel.code_sensitivity.report import input_assessments, render_report

ORIG, MOD, F101 = "ASME B31G (2012), original", "ASME B31G (2012), modified (0.85 dL)", "DNV-RP-F101 (2010), Part B"
CASE = dict(outside_diameter_mm=508.0, wall_thickness_mm=12.7, defect_depth_mm=5.08, defect_length_mm=254.0,
            smys_mpa=360.0, smts_mpa=460.0, maop_mpa=11.45)


def row(res, code):
    return next(r for r in res["codes"] if r["code"] == code)


def run(chosen=ORIG, **over):
    return code_sensitivity("corroded_pipe_pressure", {**CASE, **over}, chosen)


def test_registered_with_three_methods_and_the_others_named():
    entry = REGISTRY["corroded_pipe_pressure"]
    assert [c.code for c in entry.codes] == [ORIG, MOD, F101]
    others = {o.code.split(" (")[0] for o in entry.other_codes}
    assert {"RSTRENG effective area", "DNV-RP-F101 Part A", "API 579-1/ASME FFS-1 Part 5"} == others


def test_same_defect_by_hand():
    res = run()
    o, m, d = row(res, ORIG), row(res, MOD), row(res, F101)
    assert o["value"] == pytest.approx(0.72 * 19.8 * (1 - 0.4 * 2 / 3) / (1 - 0.4 * 2 / 9), rel=1e-12)
    assert o["value"] == pytest.approx(11.47434, abs=1e-5)
    assert m["value"] == pytest.approx(11.70240, abs=1e-5)
    assert d["value"] == pytest.approx(11.42955, abs=1e-5)
    assert o["steps"]["failure pressure"]["value"] == pytest.approx(15.93659, abs=1e-5)
    assert m["steps"]["bulging factor"]["value"] == pytest.approx(math.sqrt(6.9375))
    assert m["steps"]["flow stress"]["value"] == pytest.approx(428.94757, abs=1e-5)
    assert d["steps"]["bulging factor"]["value"] == pytest.approx(math.sqrt(4.1))
    assert d["steps"]["failure pressure"]["value"] == pytest.approx(17.63820, abs=1e-5)
    assert d["steps"]["modelling factor"]["value"] == 0.9


def test_the_verdict_changes_with_the_method():
    res = run()
    assert [row(res, c)["verdict"] for c in (ORIG, MOD, F101)] == [True, True, False]
    assert res["verdict_changes"] and res["codes_with_another_verdict"] == [F101]
    assert res["most_onerous_code"] == F101 and res["lowest"]["code"] == F101 and res["highest"]["code"] == MOD
    assert res["spread_ratio"] == pytest.approx(11.70240 / 11.42955, rel=1e-5)


def test_the_cause_is_the_strength_basis_not_the_design_factor():
    d = row(run(), F101)
    steps = {x["step"] for x in d["differences"]}
    assert {"flow stress", "bulging factor", "metal-loss area ratio", "modelling factor"} <= steps
    assert "design factor" not in steps
    assert d["main_cause"] == "metal-loss area ratio" and d["main_cause_kind"] == "resistance formula"


def test_design_factor_is_one_shared_input():
    low = run(design_factor=0.5, maop_mpa=None)
    base = run(maop_mpa=None)
    for code in (ORIG, MOD, F101):
        assert row(low, code)["value"] == pytest.approx(row(base, code)["value"] * 0.5 / 0.72)
        assert row(low, code)["verdict"] is None
    assert row(low, F101)["basis"] == "DNV-RP-F101 (October 2010) Sec. 8.2: F = F1 F2, F1 = 0.9"


def test_outside_b31g_depth_limit_a_pass_is_not_established():
    deep = run(chosen=F101, defect_depth_mm=0.82 * 12.7, maop_mpa=1.0)
    o, d = row(deep, ORIG), row(deep, F101)
    assert o["verdict"] is None and any("0.80" in n for n in o["notes"])
    assert d["verdict"] is True  # d/t 0.82 is inside the DNV-RP-F101 limit of 0.85


@pytest.mark.parametrize("bad", [dict(defect_depth_mm=12.7), dict(design_factor=1.2), dict(smts_mpa=300.0),
                                 dict(defect_length_mm=0.0), dict(maop_mpa=float("nan"))])
def test_bad_inputs_are_refused(bad):
    with pytest.raises(ValueError):
        run(**bad)


def test_report_renders_with_tested_inputs():
    res = run()
    assert not any(a["unusual"] for a in input_assessments(res))
    html = render_report(res)
    assert "Sign-off" in html and "Appendix" in html and "RSTRENG" in html


def test_tensile_ceiling_reverses_both_verdicts():
    # PRCI PR-244-18702-R01 section 4.2.1, same geometry as the hand case.
    res = run(smys_mpa=450, smts_mpa=480, maop_mpa=14.1)
    for method, area, factor in [(ORIG, .4 * 2 / 3, 3), (MOD, .34, math.sqrt(6.9375))]:
        result = row(res, method)
        expected = .72 * 2 * 480 / 40 * (1 - area) / (1 - area / factor)
        assert result["value"] == pytest.approx(expected)
        assert result["verdict"] is False


def test_long_defect_comparison_keeps_pressure():
    result = row(run(defect_length_mm=508), ORIG)
    assert result["value"] == pytest.approx(.72 * 19.8 * .6)
    assert "bulging factor" not in result["steps"]


def test_original_at_z_twenty_after_unit_conversion():
    # 508² / (1016 * 12.7) = 20, so M = sqrt(17).
    result = row(run(outside_diameter_mm=1016, defect_length_mm=508), ORIG)
    area = .4 * 2 / 3
    assert result["value"] == pytest.approx(.72 * 9.9 * (1 - area) / (1 - area / math.sqrt(17)))
