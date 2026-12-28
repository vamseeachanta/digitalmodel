"""code_sensitivity for propagating buckle and required wall thickness.

Hand values. Pipe 508 mm outside diameter, 25.4 mm nominal wall, corrosion allowance 1.0 mm,
mill tolerance 12.5 %, seamless, SMYS 448 MPa, SMTS 531 MPa (X65), safety class medium.

Propagating buckle, external pressure 6 MPa (the quantity is the utilisation of the check):
  DNV-OS-F101 (Oct 2013) D501, Eq. 5.15-5.16, on the corroded wall t2 = 24.4 mm:
    p_pr = 35 x 0.96 x 448 x (24.4/508)^2.5 = 7.6108 MPa; divided by 1.14 x 1.15 x 1.0 = 5.8054 MPa;
    utilisation 6/5.8054 = 1.0335.
  API RP 1111 (5th ed.), ASME B31.4 and B31.8: p_pr = 24 x 448 x (25.4/508)^2.4 = 8.1099 MPa on the
    nominal wall; x 0.80 = 6.4879 MPa; utilisation 0.9248.
  ISO 13623 and PD 8010-2: the same formula on t2: 24 x 448 x (24.4/508)^2.4 = 7.3646 MPa;
    x 0.80 = 5.8917 MPa; utilisation 1.0184.

Required nominal wall for containment, internal pressure 20 MPa, external 0 (mm):
  DNV: f_cb = min(0.96 x 448, 0.96 x 531/1.15) = 430.08 MPa; p_req = 20 x 1.138 x 1.15 = 26.174 MPa;
    t1 = 26.174 x 508/(4/sqrt3 x 430.08 + 26.174) = 13.0433 mm; t = (13.0433 + 1.0)/(1 - 0.125) = 16.0495 mm.
  API RP 1111: p = 0.72 x 0.90 x (448 + 531) t2/(508 - t2) gives t2 = 20 x 508/(0.648 x 979 + 20) = 15.5259 mm;
    t = 16.5259 mm.
  ASME B31.4, B31.8 and PD 8010-2 (F = 0.72): t2 = 20 x 508/(2 x 448 x 0.72) = 15.7490 mm; t = 16.7490 mm.
  ISO 13623 (1.39): t2 = 20 x 508 x 1.39/(2 x 448) = 15.7616 mm; t = 16.7616 mm.
"""
from __future__ import annotations

import pytest

from digitalmodel.code_sensitivity import REGISTRY, code_sensitivity

F101 = "DNV-ST-F101 (factors of DNV-OS-F101, 2013)"
F101_2005 = "DNV-OS-F101 (January 2000, amended October 2005)"
API = "API RP 1111"
B314, B318, ISO, PD = "ASME B31.4", "ASME B31.8", "ISO 13623", "PD 8010-2"

REQ = dict(outside_diameter_m=0.508, corrosion_allowance_m=0.001, smys_mpa=448.0, smts_mpa=531.0)
PIPE = {**REQ, "wall_thickness_m": 0.0254}


def row(res, code):
    return next(r for r in res["codes"] if r["code"] == code)


def test_both_modules_are_registered():
    assert {"propagating_buckle", "required_wall_thickness"} <= set(REGISTRY)


def test_propagating_buckle_by_hand():
    res = code_sensitivity("propagating_buckle", {**PIPE, "external_pressure_mpa": 6.0}, F101)
    assert row(res, F101)["value"] == pytest.approx(1.0335, abs=5e-4)
    for code in (API, B314, B318):
        assert row(res, code)["value"] == pytest.approx(0.9248, abs=5e-4)
    for code in (ISO, PD):
        assert row(res, code)["value"] == pytest.approx(1.0184, abs=5e-4)
    assert row(res, F101)["steps"]["propagation pressure"]["value"] == pytest.approx(7.6108, abs=5e-4)
    assert row(res, API)["steps"]["propagation pressure"]["value"] == pytest.approx(8.1099, abs=5e-4)
    assert row(res, ISO)["steps"]["propagation pressure"]["value"] == pytest.approx(7.3646, abs=5e-4)
    assert row(res, F101)["steps"]["design resistance"]["value"] == pytest.approx(5.8054, abs=5e-4)
    assert row(res, API)["steps"]["design resistance"]["value"] == pytest.approx(6.4879, abs=5e-4)
    assert row(res, F101)["steps"]["wall used"]["value"] == pytest.approx(24.4, abs=1e-6)
    assert row(res, API)["steps"]["wall used"]["value"] == pytest.approx(25.4, abs=1e-6)
    assert row(res, API)["verdict"] is True and row(res, F101)["verdict"] is False
    assert res["verdict_changes"] and set(res["codes_with_another_verdict"]) == {API, B314, B318}
    assert res["most_onerous_code"] == F101 and res["lowest"]["value"] == pytest.approx(0.9248, abs=5e-4)
    assert row(res, F101)["ratio_to_chosen"] == pytest.approx(1.0335 / 1.0335)
    assert res["spread_ratio"] == pytest.approx(1.0335 / 0.9248, rel=1e-3)


def test_propagating_buckle_cause_is_the_wall_basis_or_the_formula():
    res = code_sensitivity("propagating_buckle", {**PIPE, "external_pressure_mpa": 6.0}, API)
    # B31.4 and B31.8 are the API formula on the same wall: no step differs.
    assert row(res, B314)["differences"] == [] and row(res, B314)["ratio_to_chosen"] == pytest.approx(1.0)
    assert row(res, F101)["main_cause"] is not None
    # With no corrosion allowance the ISO wall equals the nominal wall and ISO equals API.
    flat = code_sensitivity("propagating_buckle", {**PIPE, "corrosion_allowance_m": 0.0, "external_pressure_mpa": 6.0}, API)
    assert row(flat, ISO)["value"] == pytest.approx(row(flat, API)["value"])


def test_propagating_buckle_leaves_riser_codes_out_and_refuses_bad_input():
    res = code_sensitivity("propagating_buckle", {**PIPE, "external_pressure_mpa": 6.0}, API)
    assert {c["code"] for c in res["codes"]} == {F101, F101_2005, API, B314, B318, ISO, PD}
    reasons = {n["code"]: n["reason"] for n in res["not_comparable"]}
    assert "DNV-ST-F201" in reasons and "API RP 2RD" in reasons
    with pytest.raises(ValueError, match="missing"):
        code_sensitivity("propagating_buckle", PIPE, API)


def test_required_wall_by_hand():
    res = code_sensitivity("required_wall_thickness", {**REQ, "internal_pressure_mpa": 20.0}, F101)
    assert row(res, F101)["value"] == pytest.approx(16.0495, abs=1e-3)
    assert row(res, API)["value"] == pytest.approx(16.5259, abs=1e-3)
    for code in (B314, B318, PD):
        assert row(res, code)["value"] == pytest.approx(16.7490, abs=1e-3)
    assert row(res, ISO)["value"] == pytest.approx(16.7616, abs=1e-3)
    assert res["most_onerous_code"] == ISO and res["lowest"]["code"] == F101
    assert res["spread_ratio"] == pytest.approx(16.7616 / 16.0495, rel=1e-4)
    assert row(res, API)["ratio_to_chosen"] == pytest.approx(16.5259 / 16.0495, rel=1e-4)
    assert row(res, F101)["steps"]["overall resistance factor"]["value"] == pytest.approx(1 / (1.138 * 1.15))
    assert row(res, B318)["steps"]["overall resistance factor"]["value"] == pytest.approx(0.72)
    assert row(res, ISO)["steps"]["overall resistance factor"]["value"] == pytest.approx(1 / 1.39)
    assert all(row(res, c)["verdict"] is None for c in (F101, API, B318))


def test_required_wall_passes_the_forward_check_at_the_solved_wall():
    res = code_sensitivity("required_wall_thickness", {**REQ, "internal_pressure_mpa": 20.0}, API)
    for code in (F101, API, B318):
        solved = {**REQ, "wall_thickness_m": row(res, code)["value"] / 1000.0, "internal_pressure_mpa": 20.0}
        fwd = code_sensitivity("pressure_containment", solved, code)
        assert row(fwd, code)["value"] == pytest.approx(1.0, abs=1e-4)


def test_required_wall_scope_and_input_errors():
    res = code_sensitivity("required_wall_thickness", {**REQ, "internal_pressure_mpa": 20.0}, API)
    assert {n["code"] for n in res["not_comparable"] if "riser code" in n["reason"]} >= {"DNV-ST-F201", "API RP 2RD"}
    with pytest.raises(ValueError, match="zone"):
        code_sensitivity("required_wall_thickness", {**REQ, "internal_pressure_mpa": 20.0, "zone": "moon"}, API)
    with pytest.raises(ValueError, match="exceed"):
        code_sensitivity("required_wall_thickness", {**REQ, "internal_pressure_mpa": 0.0}, API)


# DNV-OS-F101 (January 2000, amended October 2005), #5704. Public copy at
# rules.dnv.com/docs/pdf/DNVPM/codes/docs/2005-10/OS-F101.pdf, read from the page images.
F101_CASE = dict(outside_diameter_m=0.3239, wall_thickness_m=0.0159, corrosion_allowance_m=0.003,
                 fabrication_tolerance=0.125, smys_mpa=450.0, smts_mpa=535.0, internal_pressure_mpa=20.0,
                 external_pressure_mpa=15.0)


def test_f101_2005_collapse_takes_t2_and_the_extra_divisor():
    """Sec. 5 D504, Eq. 5.22 (p. 38): p_e <= p_c(t2) / (1.1 gamma_m gamma_SC); t2 = t - t_corr (Eq. 5.8, p. 35).

    t2 = 15.9 - 3.0 = 12.900 mm; gamma_SC (other, normal) 1.14 and gamma_m 1.15 (Tables 5-5, 5-4, p. 37).
    The 2013 row takes p_c on t1 = 15.9 x 0.875 - 3.0 = 10.913 mm without the 1.1.
    """
    res = code_sensitivity("collapse", F101_CASE, F101)
    new, old = row(res, F101_2005), row(res, F101)
    assert new["steps"]["wall used"]["value"] == pytest.approx(12.9, abs=1e-9)
    assert old["steps"]["wall used"]["value"] == pytest.approx(10.9125, abs=1e-9)
    assert new["steps"]["system collapse divisor"]["value"] == 1.1
    p_c = new["steps"]["characteristic collapse resistance"]["value"]
    assert new["steps"]["design resistance"]["value"] == pytest.approx(p_c / (1.1 * 1.14 * 1.15), rel=1e-12)
    assert new["value"] == pytest.approx(15.0 / (p_c / (1.1 * 1.14 * 1.15)), rel=1e-12)


@pytest.mark.parametrize("module", ["pressure_containment", "propagating_buckle", "required_wall_thickness"])
def test_f101_2005_matches_2013_where_the_criteria_have_the_same_form(module):
    """Containment Eqs. 5.14-5.17 (p. 38) and propagation D510 (p. 39) have the 2013 form and factors."""
    drop = {"propagating_buckle": "internal_pressure_mpa", "required_wall_thickness": "wall_thickness_m"}.get(module)
    res = code_sensitivity(module, {k: v for k, v in F101_CASE.items() if k != drop}, F101)
    assert row(res, F101_2005)["value"] == pytest.approx(row(res, F101)["value"], rel=1e-12)
    assert "DNV-OS-F101 (2005)" in row(res, F101_2005)["basis"]


@pytest.mark.parametrize("module, inputs, pressure", [
    ("propagating_buckle", PIPE, "external_pressure_mpa"),
    ("required_wall_thickness", REQ, "internal_pressure_mpa"),
    ("pressure_containment", PIPE, "internal_pressure_mpa"),
    ("collapse", PIPE, "external_pressure_mpa"),
])
@pytest.mark.parametrize("bad", [True, None, "1", float("nan")])
def test_pipe_wall_refuses_non_numeric_pressure(module, inputs, pressure, bad):
    with pytest.raises(ValueError, match=pressure):
        code_sensitivity(module, {**inputs, pressure: bad}, API)


def test_required_wall_rejects_no_remaining_wall():
    with pytest.raises(ValueError, match="fabrication_tolerance"):
        code_sensitivity("required_wall_thickness", dict(REQ, internal_pressure_mpa=20, fabrication_tolerance=1), PD)


def test_pd_differential_is_demand():
    case = dict(outside_diameter_m=.3239, wall_thickness_m=.015, corrosion_allowance_m=.003,
                smys_mpa=450, smts_mpa=535, internal_pressure_mpa=45, external_pressure_mpa=15)
    steps = row(code_sensitivity("pressure_containment", case, PD), PD)["steps"]
    assert steps["design resistance"]["value"] == pytest.approx(2 * .72 * 450 * 12 / 323.9)
    assert steps["applied differential pressure"]["value"] == 30


def test_required_wall_brackets_unity_on_each_codes_wall():
    case = dict(outside_diameter_m=.3239, corrosion_allowance_m=.003, smys_mpa=450, smts_mpa=535,
                internal_pressure_mpa=15.5, external_pressure_mpa=15, fabrication_tolerance=.125)
    result = code_sensitivity("required_wall_thickness", case, PD)
    assert row(result, PD)["value"] == pytest.approx(3 + .5 * 323.9 / (2 * .72 * 450))
    for code in (PD, B314, B318, ISO, API, F101):
        trial = dict(case, wall_thickness_m=row(result, code)["value"] / 1000)
        assert row(code_sensitivity("pressure_containment", trial, code), code)["value"] == pytest.approx(1, abs=1e-6)
