"""code_sensitivity for bracelet anodes on a coated submarine pipeline: DNV-RP-F103 2010 and 2019.

Hand values (OD 323.9 mm, 10 km, three-layer FBE/PP linepipe, 4 % field joints FBE + PP sleeve, non-buried,
fluid 60 degC, 25 years, aluminium bracelets at ambient temperature, 180 kg provided):
surface pi x 0.3239 x 10000 = 10175.619 m2; field joints 407.025 m2; linepipe 9768.594 m2.
Breakdown, both editions: linepipe a = 0.001, b = 0.00003, f_cm = 0.001 + 0.00003 x 25/2 = 0.001375;
  field joint a = 0.01, b = 0.0003, f_cm = 0.01375. Sum of area x f_cm = 13.43182 + 5.59659 = 19.02841 m2.
Capacity 2000 Ah/kg and utilisation 0.80 in both editions.
DNV-RP-F103 (2010) Table 5-1, >50-80 degC non-buried: i_cm 0.060 A/m2; I_cm 1.141704 A;
  mass 1.141704 x 25 x 8760 / (2000 x 0.80) = 156.271 kg; 180 kg PASS.
DNVGL-RP-F103 (2019) Table 6-2, >50-80 degC non-buried: i_cm 0.075 A/m2; I_cm 1.427131 A; mass 195.338 kg; FAIL.
Spread 0.075/0.060 = 1.25.
"""
from __future__ import annotations

import math

import pytest

from digitalmodel.code_sensitivity import REGISTRY, code_sensitivity
from digitalmodel.code_sensitivity.bracelet_anode import F103_2010, F103_2019
from digitalmodel.code_sensitivity.report import input_assessments, render_report

CASE = dict(outer_diameter_m=0.3239, wall_thickness_m=0.0159, length_m=10_000.0, field_joint_area_fraction=0.04,
            fluid_temperature_c=60.0, design_life_years=25.0, bracelet_net_mass_kg=100.0, bracelet_length_m=0.5,
            bracelet_thickness_m=0.05, provided_net_mass_kg=180.0)
AREA = math.pi * 0.3239 * 10_000.0
COATED = AREA * 0.96 * (0.001 + 0.00003 * 12.5) + AREA * 0.04 * (0.01 + 0.0003 * 12.5)


def mass(i_cm, capacity=2000.0):
    return i_cm * COATED * 25 * 8760 / (capacity * 0.8)


def row(res, code):
    return next(r for r in res["codes"] if r["code"] == code)


def run(chosen=F103_2010, **over):
    return code_sensitivity("bracelet_anode_mass", {**CASE, **over}, chosen)


def test_registered_with_two_editions():
    assert [c.code for c in REGISTRY["bracelet_anode_mass"].codes] == [F103_2010, F103_2019]


def test_same_pipeline_by_hand():
    res = run()
    old, new = row(res, F103_2010), row(res, F103_2019)
    assert COATED == pytest.approx(19.02841, abs=1e-5)
    assert old["value"] == pytest.approx(mass(0.060), rel=1e-9) and new["value"] == pytest.approx(mass(0.075), rel=1e-9)
    assert (round(old["value"], 3), round(new["value"], 3)) == (156.271, 195.338)
    assert old["steps"]["mean current demand"]["value"] == pytest.approx(1.141704, abs=1e-6)
    assert [r["verdict"] for r in res["codes"]] == [True, False]
    assert res["codes_with_another_verdict"] == [F103_2019] and res["most_onerous_code"] == F103_2019
    assert res["spread_ratio"] == pytest.approx(1.25, rel=1e-12)


def test_the_cause_is_the_mean_current_density():
    new = row(run(), F103_2019)
    assert new["main_cause"] == "mean current density"
    assert {d["step"] for d in new["differences"] if d["kind"] != "intermediate result"} == {"mean current density"}
    assert "Table 6-2" in new["notes"][0] and "Table 5-1" in row(run(), F103_2010)["notes"][0]
    assert "2019" in new["basis"] and "2010" in row(run(), F103_2010)["basis"]


def test_below_25_degc_the_editions_agree():
    res = run(fluid_temperature_c=20.0)
    assert [r["value"] for r in res["codes"]] == pytest.approx([mass(0.05), mass(0.05)], rel=1e-9)
    assert res["spread_ratio"] == pytest.approx(1.0) and not res["verdict_changes"]


def test_buried_pipeline_uses_the_sediment_rows():
    res = run(exposure="Buried")
    assert row(res, F103_2010)["value"] == pytest.approx(mass(0.025, 1500.0), rel=1e-9)
    assert row(res, F103_2019)["value"] == pytest.approx(mass(0.04, 1500.0), rel=1e-9)


def test_without_field_joints_the_linepipe_alone_counts():
    res = run(field_joint_area_fraction=0.0)
    linepipe = AREA * 0.001375
    assert row(res, F103_2010)["steps"]["mean current demand"]["value"] == pytest.approx(0.06 * linepipe, rel=1e-9)


@pytest.mark.parametrize("bad", [dict(linepipe_coating="paint"), dict(field_joint_coating_2019="3C+x"),
                                 dict(exposure="splash"), dict(field_joint_area_fraction=1.0),
                                 dict(design_life_years=0.0), dict(provided_net_mass_kg=-1.0),
                                 dict(fluid_temperature_c=float("nan"))])
def test_bad_inputs_are_refused(bad):
    with pytest.raises(ValueError):
        run(**bad)


def test_report_renders_with_tested_inputs():
    res = run()
    assert not any(a["unusual"] for a in input_assessments(res))
    html = render_report(res)
    assert "Sign-off" in html and "Appendix" in html and "ISO 15589-2" in html
