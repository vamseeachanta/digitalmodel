"""code_sensitivity for a lift-point member in axial tension: N001, DNV 2.7-3 and API RP 2A-WSD.

Hand values (40 t lift, one lift point, offshore, class R60; net section 4000 mm2, yield 355 MPa; g = 9.81):
static load 40 x 9.81 = 392.4 kN.
DNVGL-ST-N001 (2016-06): dynamic 1 + 0.25 sqrt(100/40) = 1.39528 (Table 16-1), skew 1.0, consequence 1.30
  (Table 16-5), load 1.30 (16.8.2.4): factor 2.35803, design tension 925.291 kN, stress 231.323 MPa;
  limit 355/1.15 = 308.696 MPa (5.9.8.4); utilisation 0.74936, PASS.
DNV 2.7-3 (2011-05): design factor 1.4 + 0.8 sqrt(50/40) = 2.29443 (Table 3-4, R60), single lift point 1.4 (3.5.4):
  factor 3.21220, design tension 1260.467 kN, stress 315.117 MPa; limit 0.85 x 355 = 301.75 MPa (3.4.3);
  utilisation 1.04430, FAIL.
API RP 2A-WSD (21st edition): lift point offshore 2.0 (2.4.2.c), design tension 784.8 kN, stress 196.2 MPa;
  basic allowable 0.6 x 355 = 213.0 MPa (2.4.2.d, 3.2.1); utilisation 0.92113, PASS.
Spread 1.04430/0.74936 = 1.39359.
"""
from __future__ import annotations

import math

import pytest

from digitalmodel.code_sensitivity import REGISTRY, code_sensitivity
from digitalmodel.code_sensitivity.lift_point import API, D273, N001
from digitalmodel.code_sensitivity.report import input_assessments, render_report

CASE = dict(gross_mass_t=40.0, net_area_mm2=4000.0, yield_strength_mpa=355.0)
STATIC_MPA = 40 * 9.81 * 1000 / 4000


def row(res, code):
    return next(r for r in res["codes"] if r["code"] == code)


def run(chosen=N001, **over):
    return code_sensitivity("lift_point_tension", {**CASE, **over}, chosen)


def test_registered_with_three_codes():
    assert [c.code for c in REGISTRY["lift_point_tension"].codes] == [N001, D273, API]


def test_same_lift_by_hand():
    res = run()
    n, d, a = row(res, N001), row(res, D273), row(res, API)
    n001 = (1 + 0.25 * math.sqrt(100 / 40)) * 1.3 * 1.3
    d273 = (1.4 + 0.8 * math.sqrt(50 / 40)) * 1.4
    assert n["value"] == pytest.approx(STATIC_MPA * n001 / (355 / 1.15), rel=1e-12)
    assert d["value"] == pytest.approx(STATIC_MPA * d273 / (0.85 * 355), rel=1e-12)
    assert a["value"] == pytest.approx(STATIC_MPA * 2.0 / (0.6 * 355), rel=1e-12)
    assert (n["value"], d["value"], a["value"]) == pytest.approx((0.74936, 1.04430, 0.92113), abs=1e-5)
    assert n["steps"]["design tension"]["value"] == pytest.approx(925.291, abs=1e-3)
    assert d["steps"]["design tension"]["value"] == pytest.approx(1260.467, abs=1e-3)
    assert [r["verdict"] for r in res["codes"]] == [True, False, True]
    assert res["codes_with_another_verdict"] == [D273] and res["most_onerous_code"] == D273
    assert res["spread_ratio"] == pytest.approx(1.04430 / 0.74936, rel=1e-5)


def test_the_causes_are_named():
    res = run()
    assert row(res, D273)["main_cause"] == "total load factor on the static load"
    assert row(res, API)["main_cause"] == "stress limit over yield"
    assert "Table 3-4" in row(res, D273)["basis"] and "2.4.2.c" in row(res, API)["basis"]


def test_onshore_lift_lowers_n001_and_api_only():
    res = run(location="onshore")
    assert row(res, N001)["steps"]["total load factor on the static load"]["value"] == pytest.approx(1.1 * 1.69)
    assert row(res, API)["steps"]["total load factor on the static load"]["value"] == 1.0
    assert row(res, D273)["value"] == pytest.approx(row(run(), D273)["value"])


def test_heavier_lift_uses_the_upper_rows():
    res = run(gross_mass_t=300.0, net_area_mm2=25_000.0)
    assert row(res, N001)["steps"]["total load factor on the static load"]["value"] == pytest.approx(1.25 * 1.69)
    assert row(res, D273)["steps"]["total load factor on the static load"]["value"] == pytest.approx(2.2 * 1.4)
    assert res["codes_with_another_verdict"] == [D273, API]


@pytest.mark.parametrize("bad", [dict(location="harbour"), dict(operational_class="R90"), dict(net_area_mm2=0.0),
                                 dict(gross_mass_t=float("nan"))])
def test_bad_inputs_are_refused(bad):
    with pytest.raises(ValueError):
        run(**bad)


def test_multi_sling_inputs_are_not_taken():
    with pytest.raises(ValueError, match="unknown inputs"):
        run(num_slings=4)


def test_report_renders_with_tested_inputs():
    res = run()
    assert not any(a["unusual"] for a in input_assessments(res))
    html = render_report(res)
    assert "Sign-off" in html and "Appendix" in html and "ASME BTH-1" in html
