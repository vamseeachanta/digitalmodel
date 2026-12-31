"""code_sensitivity for the fender energy a berth needs, by the methods of hydrodynamics.fender_design.

Hand values: bulk carrier, displacement 50,000 t, 40,000 DWT, LBP 175 m, beam 30 m, draught 11 m; water depth 13.2 m
(keel clearance 2.2 m = 0.2 D); open berth; first contact at the quarter point, 43.75 m from the bow, berthing angle 0;
Brolsma curve b; condition moderate; tug assisted; 100 berthings a year; consequence class B.

Cb = 50,000/(1.025 x 175 x 30 x 11) = 0.84469; K = (0.19 Cb + 0.11) x 175 = 47.336 m (PIANC 2002, 4.2.4).
R = sqrt(43.75^2 + 15^2) = 46.250 m; with angle 0, R cos(phi) = 15 m; Ce = (K^2 + 15^2)/(K^2 + R^2) = 0.56297.
PIANC WG33 (2002): v = 0.119 m/s (curve b at 40,000 DWT, a printed row); Cm = 1.8 - 0.3 (0.2 - 0.1)/0.4 = 1.725
  (4.2.5); Cs = Cc = 1.0; E = 0.5 x 50,000 x 0.119^2 x 1.725 x 0.56297 = 343.804 kNm; abnormal factor 1.75
  (Table 4.2.5, bulk, smallest ships): 601.656 kNm.
BS 6349-4:2014: v = 0.110 m/s (curve b at 50,000 t displacement, a printed row); Cm = 1 + 2 x 11/30 = 1.73333 (Vasco
  Costa); E = 295.185 kNm; factor 1.75: 516.575 kNm.
PIANC WG211 (2024): v = 0.15 m/s (moderate, R24B default); gamma_Eref = 1.82 (R24A Table 8, moderate, cov low, B,
  single contact); gamma_n = 0.0605 ln 100 + 0.7207 = 0.99932 (Table 9); E = 546.260 kNm; x 1.81876 = 993.509 kNm;
  fender rated energy needed 1.1 x 993.509 = 1092.860 kNm (gamma_m 1.10).
Spread: EAU 2012 1150.449 kNm over BS 6349-4 516.575 kNm = 2.2271. With a 700 kNm fender PIANC 2002 and BS 6349-4 pass,
the other four fail.
"""
from __future__ import annotations

import math

import pytest

from digitalmodel.code_sensitivity import REGISTRY, code_sensitivity
from digitalmodel.code_sensitivity.berthing import (BS6349, EAU, IS4651, PIANC2002, ROM, UEDA, UFC, WG211)
from digitalmodel.code_sensitivity.report import input_assessments, render_report

CASE = dict(displacement_t=50_000.0, lbp_m=175.0, beam_m=30.0, draft_m=11.0, dwt_t=40_000.0, water_depth_m=13.2,
            contact_x_from_bow_m=43.75, fender_rated_energy_knm=700.0)
CB = 50_000 / (1.025 * 175 * 30 * 11)
K = (0.19 * CB + 0.11) * 175
CE = (K**2 + 15**2) / (K**2 + 43.75**2 + 15**2)


def row(res, code):
    return next(r for r in res["codes"] if r["code"] == code)


def run(chosen=PIANC2002, **over):
    return code_sensitivity("berthing_energy", {**CASE, **over}, chosen)


def test_registered_with_six_codes_and_two_shown_only():
    entry = REGISTRY["berthing_energy"]
    assert [c.code for c in entry.codes] == [PIANC2002, WG211, BS6349, EAU, ROM, UFC, UEDA, IS4651]
    res = run()
    assert {r["code"] for r in res["codes"] if not r["comparable"]} == {UEDA, IS4651}
    assert "withdrawn" in row(res, IS4651)["reason"] and "variant" in row(res, UEDA)["reason"]


def test_pianc_2002_and_bs_6349_by_hand():
    res = run()
    p, b = row(res, PIANC2002), row(res, BS6349)
    assert CE == pytest.approx(0.56297, abs=1e-5)
    assert p["steps"]["eccentricity factor"]["value"] == pytest.approx(CE, rel=1e-12)
    assert p["steps"]["added mass factor"]["value"] == pytest.approx(1.725)
    assert p["steps"]["normal berthing energy"]["value"] == pytest.approx(0.5 * 50_000 * 0.119**2 * 1.725 * CE)
    assert p["value"] == pytest.approx(601.656, abs=1e-3)
    assert b["steps"]["added mass factor"]["value"] == pytest.approx(1 + 2 * 11 / 30)
    assert b["value"] == pytest.approx(0.5 * 50_000 * 0.110**2 * (1 + 2 * 11 / 30) * CE * 1.75)
    assert b["value"] == pytest.approx(516.575, abs=1e-3)


def test_wg211_partial_factor_and_divisor_by_hand():
    w = row(run(), WG211)
    gamma = 1.82 * (0.0605 * math.log(100) + 0.7207)
    assert w["steps"]["abnormal or partial energy factor"]["value"] == pytest.approx(gamma)
    assert w["steps"]["fender capacity divisor"]["value"] == 1.1
    assert w["steps"]["design berthing energy"]["value"] == pytest.approx(0.5 * 50_000 * 0.15**2 * 1.725 * CE * gamma)
    assert w["value"] == pytest.approx(1092.860, abs=1e-3)


def test_every_value_is_the_product_of_its_coefficients():
    for r in run()["codes"]:
        s = {k: v["value"] for k, v in r["steps"].items()}
        normal = (0.5 * 50_000 * s["berthing velocity"] ** 2 * s["added mass factor"] * s["eccentricity factor"]
                  * s["softness factor"] * s["berth configuration factor"] * s["other energy coefficients"])
        assert s["normal berthing energy"] == pytest.approx(normal), r["code"]
        assert r["value"] == pytest.approx(normal * s["abnormal or partial energy factor"]
                                           * s["fender capacity divisor"]), r["code"]


def test_spread_and_verdicts_at_one_fender():
    res = run()
    assert res["lowest"]["code"] == BS6349 and res["highest"]["code"] == EAU
    assert res["spread_ratio"] == pytest.approx(1150.449 / 516.575, rel=1e-5)
    assert res["most_onerous_code"] == EAU
    assert [row(res, c)["verdict"] for c in (PIANC2002, BS6349)] == [True, True]
    assert res["codes_with_another_verdict"] == [WG211, EAU, ROM, UFC]
    assert row(res, BS6349)["main_cause"] == "berthing velocity"
    assert row(res, UFC)["main_cause"] == "added mass factor"


def test_no_fender_gives_no_verdict():
    res = run(fender_rated_energy_knm=None)
    assert all(r["verdict"] is None for r in res["codes"]) and not res["verdict_changes"]


@pytest.mark.parametrize("bad", [dict(navigation="f"), dict(condition="calm"), dict(factor_position="middle"),
                                 dict(fender_rated_energy_knm=-1.0), dict(contact_x_from_bow_m=200.0),
                                 dict(tugs="no")])
def test_bad_inputs_are_refused(bad):
    with pytest.raises(ValueError):
        run(**bad)


def test_report_renders_with_tested_inputs():
    res = run()
    assert not any(a["unusual"] for a in input_assessments(res))
    html = render_report(res)
    assert "Sign-off" in html and "Appendix" in html and "IS 4651-3:1974" in html


def test_small_ship_retains_pianc_when_eau_unavailable():
    case = dict(displacement_t=6000, dwt_t=4000, lbp_m=100, beam_m=16, draft_m=5,
                water_depth_m=7, contact_x_from_bow_m=25)
    result = code_sensitivity("berthing_energy", case, PIANC2002)
    assert not row(result, EAU)["available"]
    expected = .5 * 6000 * .25**2 * 1.575 * .522584 * 1.75
    assert row(result, PIANC2002)["value"] == pytest.approx(expected, abs=.001)


# A 2,400 DWT coaster, 3,000 t displacement, 80 x 13 x 4.5 m, 6.0 m water depth, contact 20 m from the bow (#7108 F7).
# EAU 2012 velocities are held from 5,000 DWT only (fender_design.EAU_VELOCITY), so that one method cannot run
# the case; the other methods can, and the comparison must list EAU with its reason instead of refusing.
SMALL = dict(displacement_t=3_000.0, lbp_m=80.0, beam_m=13.0, draft_m=4.5, dwt_t=2_400.0, water_depth_m=6.0,
             contact_x_from_bow_m=20.0, fender_rated_energy_knm=None)


def test_method_outside_its_table_is_listed_not_refused():
    res = code_sensitivity("berthing_energy", SMALL, PIANC2002)
    eau = row(res, EAU)
    assert eau["available"] is False and eau["value"] is None
    assert "5,000 DWT" in eau["reason"]
    assert {r["code"] for r in res["codes"] if r["available"]} == {PIANC2002, WG211, BS6349, ROM, UFC, UEDA, IS4651}
    assert any(n["code"] == EAU and "5,000 DWT" in n["reason"] for n in res["not_comparable"])


def test_chosen_method_outside_its_table_still_refuses():
    with pytest.raises(ValueError, match="chosen code EAU 2012 cannot run this case.*5,000 DWT"):
        code_sensitivity("berthing_energy", SMALL, EAU)


@pytest.mark.parametrize("bad, text", [(dict(water_depth_m=11.0), "no keel clearance"),
                                       (dict(contact_x_from_bow_m=200.0), "not on the ship")])
def test_case_errors_are_refused_before_any_method_runs(bad, text):
    with pytest.raises(ValueError, match=text):
        run(**bad)
