"""code_sensitivity for lifting: padeye utilisation and lift dynamic factor.

Hand values (40 t lift, one lift point, offshore, class R60; padeye 50 mm plate,
80 mm pin, 82 mm hole, 100 mm radius, 355 MPa yield, E = 210 000 MPa; g = 9.81):

Static load 40 x 9.81 = 392.4 kN.
DNVGL-ST-N001 (2016-06): Table 16-1 offshore 1 + 0.25 sqrt(100/40) = 1.3953;
  skew 1.0; consequence 1.30 (Table 16-5); load 1.30 (16.8.2.4) -> factor 2.3580,
  design load 925.29 kN. Limit 355/1.15 = 308.70 MPa. P.2.7: pin/hole 0.9756 >= 0.96,
  bearing 0.036 sqrt(P E 0.5/(d t)) = 175.24 MPa, utilisation (175.24/308.70)^2 = 0.3223.
  P.2.8: 1.7 P / ((2R - d) t) = 266.61 MPa, utilisation 0.8637 (governs).
DNV 2.7-3 (2011-05): Table 3-4 R60 below 50 t 1.4 + 0.8 sqrt(50/40) = 2.2944;
  single lift point 1.4 (3.5.4) -> factor 3.2122, design load 1260.47 kN.
  Limit 0.85 x 355 = 301.75 MPa. A.3: 0.045 sqrt(P E/(d t)) = 361.57 MPa,
  utilisation 1.4358 (governs). A.4: 2 P/((2R - d) t) = 427.28 MPa, utilisation 1.4160.
API RP 2A-WSD 21st ed. 2.4.2.c: offshore lift point factor 2.0, including dynamic effect.
"""
from __future__ import annotations

import pytest

from digitalmodel.code_sensitivity import REGISTRY, code_sensitivity

N001 = "DNVGL-ST-N001 (2016-06)"
D273 = "DNV 2.7-3 (2011-05)"
API = "API RP 2A-WSD (21st edition)"

PADEYE = dict(gross_mass_t=40.0, plate_thickness_mm=50.0, pin_diameter_mm=80.0, hole_diameter_mm=82.0,
              outer_radius_mm=100.0, yield_strength_mpa=355.0)


def row(res, code):
    return next(r for r in res["codes"] if r["code"] == code)


def test_both_modules_are_registered():
    assert {"lifting_padeye", "lift_dynamic_factor"} <= set(REGISTRY)


def test_padeye_utilisation_by_hand():
    res = code_sensitivity("lifting_padeye", PADEYE, N001)
    n, d = row(res, N001), row(res, D273)
    assert n["value"] == pytest.approx(0.8637, abs=5e-4)
    assert d["value"] == pytest.approx(1.4358, abs=5e-4)
    assert n["steps"]["design load"]["value"] == pytest.approx(925.29, abs=0.01)
    assert d["steps"]["design load"]["value"] == pytest.approx(1260.47, abs=0.01)
    assert n["steps"]["allowable stress"]["value"] == pytest.approx(308.70, abs=0.01)
    assert d["steps"]["allowable stress"]["value"] == pytest.approx(301.75, abs=0.01)
    assert d["ratio_to_chosen"] == pytest.approx(1.4358 / 0.8637, rel=1e-3)
    assert n["verdict"] is True and d["verdict"] is False
    assert res["verdict_changes"] and res["codes_with_another_verdict"] == [D273]
    assert res["most_onerous_code"] == D273


def test_padeye_main_cause_is_the_load_factor_chain():
    res = code_sensitivity("lifting_padeye", PADEYE, N001)
    assert row(res, D273)["main_cause"] in {"dynamic factor", "other load factors"}
    assert row(res, D273)["main_cause_kind"] == "load or safety factor"


def test_padeye_input_errors():
    with pytest.raises(ValueError, match="missing"):
        code_sensitivity("lifting_padeye", {}, N001)
    with pytest.raises(ValueError, match="location"):
        code_sensitivity("lifting_padeye", {**PADEYE, "location": "moon"}, N001)


def test_dynamic_factor_by_hand_and_site_mapping():
    res = code_sensitivity("lift_dynamic_factor", {"gross_mass_t": 40.0}, N001)
    assert row(res, N001)["value"] == pytest.approx(1.3953, abs=5e-5)
    assert row(res, D273)["value"] == pytest.approx(2.2944, abs=5e-5)
    assert row(res, API)["value"] == 2.0
    assert row(res, N001)["steps"]["other load factors"]["value"] == pytest.approx(1.69)
    assert row(res, D273)["steps"]["other load factors"]["value"] == pytest.approx(1.4)
    assert res["most_onerous_code"] == D273 and res["lowest"]["code"] == N001
    assert res["spread_ratio"] == pytest.approx(2.2944 / 1.3953, rel=1e-3)
    # Onshore N001 is 1.10 for 40 t; the API land factor is 1.0 (no dynamic factor).
    land = code_sensitivity("lift_dynamic_factor", {"gross_mass_t": 40.0, "location": "onshore"}, N001)
    assert row(land, N001)["value"] == pytest.approx(1.10)
    assert row(land, API)["value"] == 1.0


def test_dynamic_factor_heavy_lift_and_inshore():
    # 300 t inshore: N001 Table 16-1 row to 300 t gives 1.12; 2.7-3 constant 2.2 for R60 from 50 t;
    # API sheltered lift point 1.5.
    res = code_sensitivity("lift_dynamic_factor", {"gross_mass_t": 300.0, "location": "inshore"}, API)
    assert row(res, N001)["value"] == pytest.approx(1.12)
    assert row(res, D273)["value"] == pytest.approx(2.2)
    assert row(res, API)["value"] == 1.5


@pytest.mark.parametrize("mass,share,angle,skew,t,pin,hole,load,uc", [
    (40, .5, 30, 1.1, 45, 80, 82, 587.64, .60945),
    (50, .75, 60, 1.25, 70, 70, 75, 2103.79, 1.3241)])
def test_n001_per_leg_load(mass, share, angle, skew, t, pin, hole, load, uc):
    case = dict(PADEYE, gross_mass_t=mass, num_slings=2, most_loaded_share=share, sling_angle_deg=angle,
                skew_load_factor=skew, plate_thickness_mm=t, pin_diameter_mm=pin, hole_diameter_mm=hole)
    n001 = code_sensitivity("lifting_padeye", case, N001)["codes"][0]
    assert n001["steps"]["design load"]["value"] == pytest.approx(load, abs=.01)
    assert n001["value"] == pytest.approx(uc, abs=.00005)
    assert n001["verdict"] is (uc <= 1)
