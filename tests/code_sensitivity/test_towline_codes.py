"""code_sensitivity for the required towline breaking load: DNV 2020 and 2010 ship rules and ABS 2014.

Hand values (bollard pull 60 t, dynamic factor 1.0, selected line 140 t; g = 9.80665 m/s2):
DNVGL-RU-SHIP Pt.5 Ch.10 Sec.11 [3.6.3] (2020): Tb = 60 x 9.80665 = 588.399 kN, between 200 and 1000 kN,
  K = 2.625 - 588.399/1600 = 2.257251; required MBL 60 x 2.257251 = 135.435 t; 140 t line PASS.
DNV ship rules Pt.5 Ch.7 Sec.2 D104 Table D1 (2010): 40 t <= 60 t <= 90 t, factor 3.64 - 0.8 x 60/50 = 2.68;
  required MBL 160.8 t; 140 t line FAIL.
ABS Steel Vessels Under 90 m (2014) 5-11-1/9.3: reference load 2 BP; required MBL 120.0 t; 140 t line PASS.
Spread 160.8/120.0 = 1.34.
"""
from __future__ import annotations

import pytest

from digitalmodel.code_sensitivity import REGISTRY, code_sensitivity
from digitalmodel.code_sensitivity.report import input_assessments, render_report
from digitalmodel.code_sensitivity.towline import ABS, DNV_2010, DNV_2020

CASE = dict(bollard_pull_t=60.0, selected_mbl_t=140.0)


def row(res, code):
    return next(r for r in res["codes"] if r["code"] == code)


def run(chosen=DNV_2020, **over):
    return code_sensitivity("towline_mbl", {**CASE, **over}, chosen)


def test_registered_with_three_rules():
    assert [c.code for c in REGISTRY["towline_mbl"].codes] == [DNV_2020, DNV_2010, ABS]


def test_same_bollard_pull_by_hand():
    res = run()
    k2020 = 2.625 - 60 * 9.80665 / 1600
    assert row(res, DNV_2020)["value"] == pytest.approx(60 * k2020, rel=1e-12)
    assert row(res, DNV_2010)["value"] == pytest.approx(60 * (3.64 - 0.8 * 60 / 50), rel=1e-12)
    assert row(res, ABS)["value"] == pytest.approx(120.0, rel=1e-12)
    assert [round(r["value"], 3) for r in res["codes"]] == [135.435, 160.8, 120.0]
    assert [r["verdict"] for r in res["codes"]] == [True, False, True]
    assert res["codes_with_another_verdict"] == [DNV_2010] and res["most_onerous_code"] == DNV_2010
    assert res["spread_ratio"] == pytest.approx(1.34, rel=1e-12)


def test_the_cause_is_the_class_factor():
    res = run()
    for code in (DNV_2010, ABS):
        assert row(res, code)["main_cause"] == "class factor on the design load"
    assert "[3.6.3]" in row(res, DNV_2020)["basis"] and "Table D1" in row(res, DNV_2010)["basis"]
    assert "5-11-1/9.3" in row(res, ABS)["basis"]


@pytest.mark.parametrize("bp, expected", [
    (20.0, (50.0, 60.0, 40.0)),  # 196.1 kN is under 200 kN: K = 2.5; below 40 t: 3.0
    (100.0, (100 * (2.625 - 100 * 9.80665 / 1600), 220.0, 200.0)),  # above 90 t: 2.2
])
def test_the_branches_of_each_rule(bp, expected):
    res = run(bollard_pull_t=bp, selected_mbl_t=None)
    assert [r["value"] for r in res["codes"]] == pytest.approx(expected, rel=1e-12)
    assert [r["verdict"] for r in res["codes"]] == [None, None, None]
    assert not res["verdict_changes"]


def test_dynamic_factor_is_shared_and_the_factor_is_read_at_the_bollard_pull():
    res = run(dynamic_factor=1.5)
    base = run()
    for r in res["codes"]:
        assert r["value"] == pytest.approx(1.5 * row(base, r["code"])["value"], rel=1e-12)
        assert r["steps"]["towline design load"]["value"] == pytest.approx(90.0)
    assert res["spread_ratio"] == pytest.approx(base["spread_ratio"], rel=1e-12)


@pytest.mark.parametrize("bad", [dict(bollard_pull_t=0.0), dict(dynamic_factor=0.9), dict(selected_mbl_t=-1.0),
                                 dict(bollard_pull_t=float("nan")), dict(society="LR")])
def test_bad_inputs_are_refused(bad):
    with pytest.raises(ValueError):
        run(**bad)


def test_report_renders_with_tested_inputs():
    res = run()
    assert not any(a["unusual"] for a in input_assessments(res))
    html = render_report(res)
    assert "Sign-off" in html and "Appendix" in html and "Lloyd" in html


def test_near_equal_class_factors_do_not_imply_an_unexplained_difference():
    # Immediately below 1000 kN, K approaches the ABS factor of 2.
    res = run(bollard_pull_t=(1000 - 1e-10) / 9.80665)
    other = row(res, ABS)
    assert other["ratio_to_chosen"] == pytest.approx(1.0, rel=1e-12)
    assert not other["differences"]
    assert not other["cause_not_separable"]
