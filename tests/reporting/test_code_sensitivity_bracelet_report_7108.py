# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Revision H of the code_sensitivity report: bracelet anode mass worked by hand (#7108).

A synthetic coated pipeline, OD 323.9 mm, 10 km, three-layer FBE/PP linepipe,
4 % field joints (FBE with a PP heat-shrink sleeve), non-buried, fluid 60 degC,
25 years, 100 kg aluminium bracelets at ambient temperature, 180 kg provided,
DNV-RP-F103 (2010) chosen. The hand values are those of
tests/code_sensitivity/test_bracelet_anode_codes.py, written out here from the
table values the adapter names; no module output is used as the oracle.
"""
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
REPORT = ROOT / "docs/reports/modules/code_sensitivity"
OLD, NEW = "DNV-RP-F103 (2010)", "DNVGL-RP-F103 (2019, amended 2021)"
LIFE, FJ, OD, LENGTH = 25.0, 0.04, 0.3239, 10_000.0
AREA = math.pi * OD * LENGTH
F_CM_LP = 0.001 + 0.00003 * LIFE / 2  # Table A.1 / A-1, three-layer FBE/PP
F_CM_FJ = 0.01 + 0.0003 * LIFE / 2  # Table A.2 3C / A-2 2C(2)
COATED = AREA * (1 - FJ) * F_CM_LP + AREA * FJ * F_CM_FJ
CAPACITY, UTILISATION = 2000.0, 0.80
I_CM = {OLD: 0.060, NEW: 0.075}  # Table 5-1 (2010) and 6-2 (2019), >50-80 degC, non-buried
# Non-buried mean current density by fluid temperature, (2010, 2019), A/m2: Table 5-1 bands <=50, >50-80,
# >80-120; Table 6-2 bands <=25, >25-50, >50-80, >80-120 (values as held in cathodic_protection.f103_tables).
SWEEP = {20.0: (0.050, 0.050), 40.0: (0.050, 0.060), 60.0: (0.060, 0.075), 90.0: (0.070, 0.100)}


def mass(i_cm):
    return i_cm * COATED * LIFE * 8760 / (CAPACITY * UTILISATION)


def assert_bracelet_oracle(ba):
    assert AREA == pytest.approx(10175.619, abs=1e-3)
    assert COATED == pytest.approx(19.02841, abs=1e-5)
    rows = {r["code"]: r for r in ba["codes"]}
    old, new = rows[OLD], rows[NEW]
    for code, r in rows.items():
        assert r["mean_current_density"] == I_CM[code]
        assert (r["f_cm_linepipe"], r["f_cm_field_joint"]) == pytest.approx((F_CM_LP, F_CM_FJ), rel=1e-12)
        assert (r["anode_capacity"], r["utilisation_factor"]) == (CAPACITY, UTILISATION)
        assert r["mean_current_demand"] == pytest.approx(I_CM[code] * COATED, rel=1e-9)
        assert r["value"] == pytest.approx(mass(I_CM[code]), rel=1e-9)
    assert (round(old["value"], 3), round(new["value"], 3)) == (156.271, 195.338)
    assert (old["verdict"], new["verdict"]) == (True, False)
    assert new["ratio_to_chosen"] == pytest.approx(1.25, rel=1e-12)
    assert ba["spread_ratio"] == pytest.approx(1.25, rel=1e-12)
    assert ba["most_onerous_code"] == NEW and ba["verdict_changes"] is True
    assert new["main_cause"] == "mean current density"
    sweep = {p["fluid_temperature_c"]: p for p in ba["sweep"]}
    assert sorted(sweep) == sorted(SWEEP)
    for temperature, (old_i, new_i) in SWEEP.items():
        assert sweep[temperature]["required_kg"][OLD] == pytest.approx(mass(old_i), rel=1e-9)
        assert sweep[temperature]["required_kg"][NEW] == pytest.approx(mass(new_i), rel=1e-9)
        assert sweep[temperature]["spread_ratio"] == pytest.approx(new_i / old_i, rel=1e-12)
    assert ba["refusals"]["field_joint_area_fraction"].startswith("field_joint_area_fraction must be")


def results():
    return json.loads((REPORT / "results.json").read_text(encoding="utf-8"))


def builder():
    import importlib.util
    spec = importlib.util.spec_from_file_location(
        "code_sensitivity_report", ROOT / "scripts/reports/build_code_sensitivity_module_report.py")
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def test_committed_bracelet_results_match_hand_calculation():
    assert_bracelet_oracle(results()["bracelet_anode"])


def test_api_replay_matches_bracelet_hand_calculation():
    assert_bracelet_oracle(builder().calculate()["bracelet_anode"])


def test_wrong_bracelet_value_fails_oracle():
    case = builder().calculate()["bracelet_anode"]
    case["codes"][1]["value"] *= 0.060 / 0.075  # the 2010 density applied to the 2019 row
    with pytest.raises(AssertionError):
        assert_bracelet_oracle(case)


def test_report_shows_revision_h():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "5.7 Bracelet anode mass" in text and "Table 19." in text


def test_bracelet_summary_identifies_cause_and_both_demand_changes():
    old, new = results()["bracelet_anode"]["codes"]
    for step in ("mean_current_density", "mean_current_demand", "final_current_demand"):
        assert new[step] / old[step] == pytest.approx(1.25)
    summary = (REPORT / "index.html").read_text(encoding="utf-8").split("For a 10 km,")[1].split("</p>")[0]
    assert "only independent change" in summary
    assert "mean and final current demands both rise by 25%" in summary
