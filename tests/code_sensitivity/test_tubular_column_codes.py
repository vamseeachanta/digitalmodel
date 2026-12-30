"""code_sensitivity for a tubular column in axial compression: API RP 2A-WSD against EN 1993-1-1.

Hand values: tube 508 x 12.7 mm (D/t = 40), effective length KL = 15 m, fy = 345 MPa, E = 210 000 MPa,
unfactored axial force 2500 kN. A = pi/4 (508^2 - 482.6^2) = 19 761.6 mm2; r = sqrt(508^2 + 482.6^2)/4 = 175.17 mm;
KL/r = 85.630; fa = 2 500 000 / 19 761.6 = 126.508 MPa.

API RP 2A-WSD (21st edition) Sec. 3.2.2: D/t <= 60, so Fy is used; Cc = pi sqrt(2 E / Fy) = 109.61;
  Eq. 3.2.2-1 with lambda = KL/r / Cc = 0.78121: strength 1 - lambda^2/2 = 0.69485, safety factor
  5/3 + 3 lambda/8 - lambda^3/8 = 1.90002, Fa = 345 x 0.69485 / 1.90002 = 126.172 MPa; UC = 126.508/126.172 = 1.00267,
  FAIL.
EN 1993-1-1 (2005) 6.3.1.2: lambda_1 = pi sqrt(E/fy) = 77.511; lambda_bar = 1.10474; curve a, alpha = 0.21;
  phi = 0.5 (1 + 0.21 (lambda_bar - 0.2) + lambda_bar^2) = 1.20522; chi = 1/(phi + sqrt(phi^2 - lambda_bar^2)) = 0.59274;
  gamma_M1 = 1.0; load factor 1.35: UC = 1.35 x 126.508 / (0.59274 x 345) = 0.83516, PASS.
Spread 1.00267/0.83516 = 1.20057. The largest differing step is the safety factor (1.900 against 1.0); the load factor
1.35 takes back part of it, and chi is below the API strength term.
"""
from __future__ import annotations

from datetime import datetime, timedelta
import math

import numpy as np
import pytest

from digitalmodel.code_sensitivity import REGISTRY, code_sensitivity
from digitalmodel.code_sensitivity.report import input_assessments, render_report
from digitalmodel.code_sensitivity.tubular_column import API, EC3, INPUTS, en_1993_1_1

CASE = dict(outside_diameter_mm=508.0, wall_thickness_mm=12.7, effective_length_m=15.0, yield_strength_mpa=345.0,
            axial_force_kn=2500.0)
S460_CASE = dict(outside_diameter_mm=508, wall_thickness_mm=25, effective_length_m=12,
                 yield_strength_mpa=440, axial_force_kn=8500)
AREA = math.pi / 4 * (508.0**2 - 482.6**2)
SL = 15_000 / (math.hypot(508.0, 482.6) / 4)
FA = 2_500_000 / AREA


def row(res, code):
    return next(r for r in res["codes"] if r["code"] == code)


def run(chosen=API, **over):
    return code_sensitivity("tubular_column_compression", {**CASE, **over}, chosen)


def api_hand():
    cc = math.pi * math.sqrt(2 * 210_000 / 345)
    lam = SL / cc
    return FA / (345 * (1 - lam**2 / 2) / (5 / 3 + 3 * lam / 8 - lam**3 / 8))


def ec3_hand(curve_alpha=0.21, gamma_f=1.35, gamma_m=1.0):
    lb = SL / (math.pi * math.sqrt(210_000 / 345))
    phi = 0.5 * (1 + curve_alpha * (lb - 0.2) + lb**2)
    chi = 1 / (phi + math.sqrt(phi**2 - lb**2))
    return gamma_f * FA / (chi * 345 / gamma_m)


def test_registered_with_two_codes_and_the_others_named():
    entry = REGISTRY["tubular_column_compression"]
    assert [c.code for c in entry.codes] == [API, EC3]
    assert {o.code.split(" (")[0] for o in entry.other_codes} >= {"ISO 19902", "NORSOK N-004", "AISC 360"}


def test_same_column_by_hand():
    res = run()
    a, e = row(res, API), row(res, EC3)
    assert SL == pytest.approx(85.630, abs=1e-3) and FA == pytest.approx(126.508, abs=1e-3)
    assert a["value"] == pytest.approx(api_hand(), rel=1e-9)
    assert a["value"] == pytest.approx(1.00267, abs=1e-5)
    assert a["steps"]["safety or partial resistance factor"]["value"] == pytest.approx(1.90002, abs=1e-5)
    assert a["steps"]["allowable or design axial stress"]["value"] == pytest.approx(126.172, abs=1e-3)
    assert e["value"] == pytest.approx(ec3_hand(), rel=1e-9)
    assert e["value"] == pytest.approx(0.83516, abs=1e-5)
    assert e["steps"]["column strength over yield"]["value"] == pytest.approx(0.59274, abs=1e-5)
    assert a["verdict"] is False and e["verdict"] is True
    assert res["verdict_changes"] and res["codes_with_another_verdict"] == [EC3]
    assert res["spread_ratio"] == pytest.approx(1.00267 / 0.83516, rel=1e-5)
    assert res["most_onerous_code"] == API


def test_the_cause_is_the_safety_format():
    e = row(run(), EC3)
    assert e["main_cause"] == "safety or partial resistance factor"
    steps = [d["step"] for d in e["differences"] if d["kind"] != "intermediate result"]
    assert steps[:3] == ["safety or partial resistance factor", "load factor", "column strength over yield"]


def test_ec3_inputs_move_only_the_ec3_row():
    base, cold = run(), run(manufacturing_route="cold_formed", ec3_buckling_curve="c", ec3_load_factor=1.5, ec3_gamma_m1=1.1)
    assert row(cold, API)["value"] == row(base, API)["value"]
    assert row(cold, EC3)["value"] == pytest.approx(ec3_hand(0.49, 1.5, 1.1), rel=1e-9)


def test_elastic_range_uses_eq_3_2_2_2():
    a = row(run(effective_length_m=30.0), API)
    assert a["steps"]["safety or partial resistance factor"]["value"] == pytest.approx(23 / 12)
    assert any("3.2.2-2 (elastic)" in n for n in a["notes"])


def test_class_4_tube_is_not_run_for_en_1993_1_1():
    res = run(wall_thickness_mm=8.0)  # d/t 63.5 above 90 x 235/345 = 61.3
    e = row(res, EC3)
    assert not e["available"] and "class 4" in e["reason"]
    assert any("3.2.2.b" in n for n in row(res, API)["notes"])
    with pytest.raises(ValueError, match="cannot run"):
        run(chosen=EC3, wall_thickness_mm=8.0)


@pytest.mark.parametrize("bad", [dict(ec3_buckling_curve="e"), dict(axial_force_kn=0.0), dict(wall_thickness_mm=254.0),
                                 dict(ec3_load_factor=float("inf"))])
def test_bad_inputs_are_refused(bad):
    with pytest.raises(ValueError):
        run(**bad)


def test_report_renders_with_tested_inputs():
    res = run()
    assert not any(a["unusual"] for a in input_assessments(res))
    html = render_report(res)
    assert "Sign-off" in html and "Appendix" in html and "ISO 19902" in html


def test_ec3_curve_depends_on_grade_and_route():
    with pytest.raises(ValueError, match="curve"):
        run(yield_strength_mpa=355, axial_force_kn=3200, ec3_buckling_curve="a0")
    assert row(run(yield_strength_mpa=355, axial_force_kn=3200), EC3)["value"] == pytest.approx(1.058168)
    high = run(yield_strength_mpa=460, axial_force_kn=3400)
    assert row(high, EC3)["value"] == pytest.approx(.969131)
    assert "S460" in row(high, EC3)["notes"][0]
    with pytest.raises(ValueError, match="curve"):
        run(manufacturing_route="cold_formed", ec3_buckling_curve="a")


@pytest.mark.parametrize("curve", ["auto", "a0"])
def test_thick_hot_finished_s460_uses_a0(curve):
    # EN 1993-1-1 (2005) Tables 3.1 and 6.2, 6.3.1.2: alpha = 0.13,
    # A = 71942.47 mm², lambda_bar = 1.061116, chi = 0.67840063.
    e = row(run(wall_thickness_mm=50, effective_length_m=12, yield_strength_mpa=430,
                axial_force_kn=15000, ec3_buckling_curve=curve), EC3)
    assert e["value"] == pytest.approx(1.35 * 15e6 / (0.67840063 * 71942.47 * 430))
    assert e["verdict"] is True


@pytest.mark.parametrize("wall,curve", [(40, "a"), (80, "a0"), (81, "a")])
def test_430_mpa_curve_follows_the_wall_band(wall, curve):
    e = row(run(wall_thickness_mm=wall, yield_strength_mpa=430), EC3)
    assert e["notes"][0].startswith(f"buckling curve {curve} ")


@pytest.mark.parametrize("curve", ["auto", "a0"])
def test_s460nh_25_mm_hand_check(curve):
    # SCI P432 Table 3.5 and EN 1993-1-1 (2005) Table 6.2, 6.3.1.2.
    # A = pi t (D - t), r = hypot(D, D - 2t)/4, alpha(a0) = 0.13.
    result = run(EC3, **S460_CASE, ec3_buckling_curve=curve)
    e = row(result, EC3)
    area = math.pi * 25 * (508 - 25)
    radius = math.hypot(508, 458) / 4
    lb = 12_000 / radius * math.sqrt(440 / 210_000) / math.pi
    phi = (1 + 0.13 * (lb - 0.2) + lb**2) / 2
    chi = 1 / (phi + math.sqrt(phi**2 - lb**2))
    assert e["value"] == pytest.approx(1.35 * 8_500_000 / (area * chi * 440), rel=1e-12)
    assert e["steps"]["column strength over yield"]["value"] == pytest.approx(chi, rel=1e-12)
    assert e["verdict"] is True
    assert "S460 assumed" in e["notes"][0]
    assert not any(a["unusual"] for a in input_assessments(result))


def test_440_mpa_band_and_adjacent_walls():
    for wall, curve in [(16, "a"), (math.nextafter(16, math.inf), "a0"),
                        (40, "a0"), (math.nextafter(40, math.inf), "a")]:
        e = row(run(EC3, wall_thickness_mm=wall, yield_strength_mpa=440), EC3)
        assert e["notes"][0].startswith(f"buckling curve {curve} "), wall
        wrong = "a" if curve == "a0" else "a0"
        with pytest.raises(ValueError, match="ec3_buckling_curve"):
            run(wall_thickness_mm=wall, yield_strength_mpa=440, ec3_buckling_curve=wrong)


@pytest.mark.parametrize("grade", ["S460NH", "S460NLH"])
def test_explicit_product_grade_checks_yield_and_route(grade):
    # SCI P432 Tables 3.4 and 3.5 stop at 40 mm cold formed and 65 mm hot finished.
    for wall, fy in [(16, 460), (25, 440), (40, 440), (math.nextafter(40, math.inf), 430), (65, 430)]:
        e = row(run(EC3, wall_thickness_mm=wall, yield_strength_mpa=fy, steel_grade=grade), EC3)
        assert e["notes"][0].startswith("buckling curve a0 ")
        assert grade in e["notes"][0] and "assumed" not in e["notes"][0]
    for wall, fy in [(16, 440), (25, 460), (40, 430), (41, 440), (66, 430)]:
        with pytest.raises(ValueError, match="steel_grade"):
            run(wall_thickness_mm=wall, yield_strength_mpa=fy, steel_grade=grade)
    hot = run(EC3, **S460_CASE, steel_grade=grade, ec3_buckling_curve="a0")
    cold = run(EC3, **S460_CASE, steel_grade=grade, manufacturing_route="cold_formed")
    assert row(hot, EC3)["value"] == pytest.approx(0.970714628459)
    assert row(cold, EC3)["value"] == pytest.approx(1.304546123097)
    assert row(hot, API)["value"] == row(cold, API)["value"]
    with pytest.raises(ValueError, match="ec3_buckling_curve"):
        run(**S460_CASE, steel_grade=grade, manufacturing_route="cold_formed", ec3_buckling_curve="a0")
    with pytest.raises(ValueError, match="steel_grade"):
        run(wall_thickness_mm=41, yield_strength_mpa=430, steel_grade=grade, manufacturing_route="cold_formed")


def test_numpy_integers_are_converted_before_section_powers_and_load_conversion():
    case = {key: np.int16(value) for key, value in S460_CASE.items()}
    case.update(youngs_modulus_mpa=np.uint32(210_000), ec3_gamma_m1=np.int8(1), ec3_load_factor=np.float64(1.35))
    result = run(EC3, **case)
    assert result == run(EC3, **S460_CASE)
    assert all(type(result["inputs"][key]) is float for key in case)


def test_column_rejects_non_scalars_and_missing_values_for_every_field():
    invalid = (True, np.bool_(True), np.ma.masked, np.ma.array(25, mask=True), math.nan, math.inf, None,
               timedelta(days=25), np.timedelta64(25, "D"), datetime(2020, 1, 1), np.datetime64("NaT"),
               25 + 0j, np.complex128(25), "", "25 mm", "25", np.full((3, 1), np.nan))
    for name, default in INPUTS.items():
        bad_values = invalid + (np.array(default),) if isinstance(default, str) else invalid + (0, -1)
        for value in bad_values:
            case = {**S460_CASE, name: value}
            with pytest.raises(ValueError, match=name):
                run(**case)
            with pytest.raises(ValueError, match=name):
                en_1993_1_1({**INPUTS, **case})


def test_api_inclusive_dt_limit_in_metric_units():
    result = run(outside_diameter_mm=3300, wall_thickness_mm=11, yield_strength_mpa=355, axial_force_kn=3200)
    assert row(result, API)["value"] == pytest.approx(.198838, abs=1e-6)
    with pytest.raises(ValueError, match="exceeds 300"):
        run(outside_diameter_mm=3300.01, wall_thickness_mm=11)
