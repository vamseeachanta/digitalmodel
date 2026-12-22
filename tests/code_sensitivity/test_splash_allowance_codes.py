"""code_sensitivity for the splash-zone corrosion allowance of a carbon-steel structure: NORSOK M-001 and DNV-OS-J101.

Hand values (design life 25 years, thin coating, no J101 coating credit, provided allowance 10 mm):
NORSOK M-001 Rev. 4 (2004) 4.3.4: 25 > 17.5 years, so (25 - 5) x 0.4 = 8.0 mm, above the 5 mm thin-coating
  minimum; 10 mm provided PASS.
DNV-OS-J101 (2007) Sec. 11 B200, lower bound: 0.3 x 25 = 7.5 mm; PASS.
DNV-OS-J101 (2007) Sec. 11 B200, upper bound: 0.5 x 25 = 12.5 mm; FAIL.
Spread 12.5/7.5 = 1.667.
Thick coating: (25 - 10) x 0.4 = 6.0 mm. Life 15 years, thin: 15 <= 17.5, so the 5 mm minimum; J101 4.5 and 7.5 mm.
"""
from __future__ import annotations

import pytest

from digitalmodel.code_sensitivity import REGISTRY, code_sensitivity
from digitalmodel.code_sensitivity.report import input_assessments, render_report
from digitalmodel.code_sensitivity.splash_allowance import J101_HIGH, J101_LOW, NORSOK

CASE = dict(design_life_yr=25.0, provided_allowance_mm=10.0)


def row(res, code):
    return next(r for r in res["codes"] if r["code"] == code)


def run(chosen=NORSOK, **over):
    return code_sensitivity("splash_corrosion_allowance", {**CASE, **over}, chosen)


def test_registered_with_two_codes_in_three_rows():
    assert [c.code for c in REGISTRY["splash_corrosion_allowance"].codes] == [NORSOK, J101_LOW, J101_HIGH]


def test_same_structure_by_hand():
    res = run()
    assert [r["value"] for r in res["codes"]] == pytest.approx([(25 - 5) * 0.4, 0.3 * 25, 0.5 * 25], rel=1e-12)
    assert [r["verdict"] for r in res["codes"]] == [True, True, False]
    assert res["codes_with_another_verdict"] == [J101_HIGH] and res["most_onerous_code"] == J101_HIGH
    assert res["spread_ratio"] == pytest.approx(12.5 / 7.5, rel=1e-12)
    assert "4.3.4" in row(res, NORSOK)["basis"] and "Sec. 11 B200" in row(res, J101_LOW)["basis"]
    assert "clause status: confirmed" in row(res, NORSOK)["notes"]


def test_the_causes_are_the_rate_and_the_coating_credit():
    res = run()
    for code, rate in ((J101_LOW, 0.3), (J101_HIGH, 0.5)):
        assert row(res, code)["main_cause"] == "splash-zone corrosion rate"
        assert row(res, code)["steps"]["splash-zone corrosion rate"]["value"] == rate
        assert {d["step"] for d in row(res, code)["differences"]} >= {"splash-zone corrosion rate", "coating credit"}


def test_thick_coating_changes_norsok_only():
    res = run(coating="thick")
    assert row(res, NORSOK)["value"] == pytest.approx((25 - 10) * 0.4)
    assert row(res, J101_LOW)["value"] == pytest.approx(7.5)


def test_short_life_takes_the_norsok_minimum():
    res = run(design_life_yr=15.0)
    assert [r["value"] for r in res["codes"]] == pytest.approx([5.0, 4.5, 7.5])
    assert "governed by the code minimum" in row(res, NORSOK)["notes"]


def test_short_life_thick_coating_has_no_norsok_value():
    with pytest.raises(ValueError, match="cannot run this case"):
        run(design_life_yr=15.0, coating="thick")
    res = run(J101_LOW, design_life_yr=15.0, coating="thick")
    assert row(res, NORSOK)["available"] is False and "not held" in row(res, NORSOK)["reason"]


def test_j101_coating_credit_is_an_input_norsok_ignores():
    res = run(coating_credit_yr=5.0)
    assert row(res, J101_LOW)["value"] == pytest.approx(0.3 * 20) and row(res, J101_HIGH)["value"] == pytest.approx(10.0)
    assert row(res, NORSOK)["value"] == pytest.approx(8.0)
    assert res["verdict_changes"] is False


@pytest.mark.parametrize("bad", [dict(coating="none"), dict(design_life_yr=0.0), dict(coating_credit_yr=30.0),
                                 dict(provided_allowance_mm=0.0), dict(design_life_yr=float("inf"))])
def test_bad_inputs_are_refused(bad):
    with pytest.raises(ValueError):
        run(**bad)


def test_report_renders_with_tested_inputs():
    res = run()
    assert not any(a["unusual"] for a in input_assessments(res))
    html = render_report(res)
    assert "Sign-off" in html and "Appendix" in html and "thick-coating minimum" in html
