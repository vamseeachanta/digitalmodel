"""code_sensitivity for an unstiffened plate in longitudinal compression: DNV CN 30.1 (as recorded) and DNV-RP-C201.

Hand values (b 800 mm, t 15 mm, f_y 355 MPa, E 210 000 MPa, nu 0.3, simply supported, 200 MPa applied,
material factor 1.15 on both):
CN 30.1: sigma_E = 4 pi^2 x 210 000 / (12 x 0.91) x (15/800)^2 = 266.906 MPa; lambda = sqrt(355/266.906) = 1.153280;
  lambda > 1: f_k = 355 / (sqrt(2) x 1.153280) = 217.660 MPa; f_d = 189.270 MPa; utilisation 1.05669, FAIL.
DNV-RP-C201 6.2: lambda_p = 0.525 x 53.333 x sqrt(355/210 000) = 1.151231 > 0.673;
  C_x = (1.151231 - 0.22) / 1.151231^2 = 0.702639; f_k = 249.437 MPa; f_d = 216.902 MPa; utilisation 0.92208, PASS.
Spread 1.05669/0.92208 = 1.146.
Stocky plate b 450 mm, 300 MPa: C201 lambda_p 0.647567 <= 0.673, C_x 1, utilisation 300/(355/1.15) = 0.97183;
  CN 30.1 sigma_E 843.556 MPa, lambda 0.648720 < 1, f_k = 355/sqrt(1 + lambda^4) = 327.206 MPa, utilisation 1.05438.
"""
from __future__ import annotations

import math

import pytest

from digitalmodel.code_sensitivity import REGISTRY, code_sensitivity
from digitalmodel.code_sensitivity.plate_buckling import C201, CN301
from digitalmodel.code_sensitivity.report import input_assessments, render_report

CASE = dict(breadth_mm=800.0, thickness_mm=15.0, yield_strength_mpa=355.0, applied_stress_mpa=200.0)


def sigma_e(b, t=15.0):
    return 4 * math.pi ** 2 * 210_000 / (12 * (1 - 0.3 ** 2)) * (t / b) ** 2


def row(res, code):
    return next(r for r in res["codes"] if r["code"] == code)


def run(chosen=C201, **over):
    return code_sensitivity("plate_longitudinal_buckling", {**CASE, **over}, chosen)


def test_registered_with_two_methods():
    assert [c.code for c in REGISTRY["plate_longitudinal_buckling"].codes] == [CN301, C201]


def test_same_plate_by_hand():
    res = run()
    cn, c2 = row(res, CN301), row(res, C201)
    lam = math.sqrt(355 / sigma_e(800))
    lam_p = 0.525 * 800 / 15 * math.sqrt(355 / 210_000)
    assert cn["steps"]["elastic buckling stress"]["value"] == pytest.approx(266.906, abs=1e-3)
    assert cn["value"] == pytest.approx(200 / (355 / (math.sqrt(2) * lam) / 1.15), rel=1e-9)
    assert c2["value"] == pytest.approx(200 / ((lam_p - 0.22) / lam_p ** 2 * 355 / 1.15), rel=1e-9)
    assert (round(cn["value"], 5), round(c2["value"], 5)) == (1.05669, 0.92208)
    assert c2["steps"]["characteristic resistance"]["value"] == pytest.approx(249.437, abs=1e-3)
    assert cn["steps"]["characteristic resistance"]["value"] == pytest.approx(217.660, abs=1e-3)
    assert [r["verdict"] for r in res["codes"]] == [False, True]
    assert res["codes_with_another_verdict"] == [CN301] and res["most_onerous_code"] == CN301
    assert res["spread_ratio"] == pytest.approx(1.05669 / 0.92208, rel=1e-4)


def test_the_cause_is_the_reduction_formula():
    res = run()
    cn = row(res, CN301)
    assert cn["main_cause"] == "characteristic resistance over yield"
    assert "material factor" not in {d["step"] for d in cn["differences"]}
    # The two slenderness definitions agree to the rounding of 0.525.
    assert cn["steps"]["reduced slenderness"]["value"] == pytest.approx(
        row(res, C201)["steps"]["reduced slenderness"]["value"], rel=2e-3)
    assert "not verified" in cn["basis"] and "Sec. 6.2" in row(res, C201)["basis"]


def test_stocky_plate_uses_the_lower_branches():
    res = run(breadth_mm=450.0, applied_stress_mpa=300.0)
    lam = math.sqrt(355 / sigma_e(450))
    assert row(res, C201)["value"] == pytest.approx(300 / (355 / 1.15), rel=1e-12)
    assert row(res, CN301)["value"] == pytest.approx(300 / (355 / math.sqrt(1 + lam ** 4) / 1.15), rel=1e-9)
    assert (round(row(res, CN301)["value"], 5), round(row(res, C201)["value"], 5)) == (1.05438, 0.97183)
    assert "sqrt(1 + lambda^4)" in row(res, CN301)["basis"] and "C_x = 1" in row(res, C201)["basis"]


def test_material_factor_is_shared():
    one, base = run(material_factor=1.0), run()
    for code in (CN301, C201):
        assert row(base, code)["value"] == pytest.approx(1.15 * row(one, code)["value"], rel=1e-12)
    assert one["spread_ratio"] == pytest.approx(base["spread_ratio"], rel=1e-12)


@pytest.mark.parametrize("bad", [dict(thickness_mm=0.0), dict(thickness_mm=900.0), dict(poissons_ratio=0.5),
                                 dict(material_factor=0.9), dict(applied_stress_mpa=-10.0),
                                 dict(yield_strength_mpa=float("nan"))])
def test_bad_inputs_are_refused(bad):
    with pytest.raises(ValueError):
        run(**bad)


def test_report_renders_with_tested_inputs():
    res = run()
    assert not any(a["unusual"] for a in input_assessments(res))
    html = render_report(res)
    assert "Sign-off" in html and "Appendix" in html and "EN 1993-1-5" in html


def test_poisson_ratio_changes_only_one_slenderness():
    result = run(poissons_ratio=.35)
    assert row(result, CN301)["steps"]["reduced slenderness"]["value"] == pytest.approx(1.132498)
    assert row(result, C201)["steps"]["reduced slenderness"]["value"] == pytest.approx(1.151231)
    assert "Poisson" in result["note"] and "formula alone" not in result["note"]
