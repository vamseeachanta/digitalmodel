# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Revision M of the code_sensitivity report: mooring line fatigue worked by hand (#7108).

A synthetic line: one 76 mm stud-link chain, a constant tension range of 100 kN
(double amplitude), 1e6 cycles a year for 20 years, adjacent damage ratio d_F 0.5,
not inspected ashore, API RP 2SK (2005) chosen. The closed forms are written out
here from the module docstrings; no module output is used as the oracle.
"""
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
REPORT = ROOT / "docs/reports/modules/code_sensitivity"
API, E301_2009, E301_2018 = "API RP 2SK (2005)", "DNV-OS-E301 (2008, amended 2009)", "DNVGL-OS-E301 (2018)"
D, RANGE_KN, CYCLES = 76.0, 100.0, 1.0e6 * 20.0

# API RP 2SK (2005) 6.2.1, Table 3: stud chain N R^3 = 1000, R over the ORQ breaking strength
# 0.0211 d^2 (44 - 0.08 d) kN (API Spec 2F); 7.5: life at least 3 times the service life.
RBS = 0.0211 * D**2 * (44.0 - 0.08 * D)
R = RANGE_KN / RBS
DAMAGE_API = CYCLES / (1000.0 * R**-3)
# DNV-OS-E301 (2008/2009) F102, F201, Table F1: stud chain a_D 1.2e11, m 3, s over two bars;
# F402: gamma_F = 5 at d_F <= 0.8, 5 + 3 (d_F - 0.8) / 0.2 above.
AREA = 2.0 * math.pi * D**2 / 4.0
S = RANGE_KN * 1000.0 / AREA
DAMAGE_E301 = CYCLES / (1.2e11 * S**-3)


def assert_mooring_fatigue_oracle(mf):
    rows = {r["code"]: r for r in mf["codes"]}
    a, e = rows[API], rows[E301_2009]
    assert RBS == pytest.approx(4621.446912, rel=1e-12)
    assert a["reference_breaking_strength_kn"] == pytest.approx(RBS, rel=1e-12)
    assert a["load_variable"] == pytest.approx(R, rel=1e-12)
    assert a["curve_intercept"] == 1000.0
    assert a["cycles_to_failure"] == pytest.approx(1000.0 * R**-3, rel=1e-12)
    assert a["miner_damage"] == pytest.approx(DAMAGE_API, rel=1e-12)
    assert a["value"] == pytest.approx(3.0 * DAMAGE_API, rel=1e-12)
    assert a["verdict"] is True
    assert e["nominal_area_mm2"] == pytest.approx(AREA, rel=1e-12)
    assert e["load_variable"] == pytest.approx(S, rel=1e-12)
    assert e["curve_intercept"] == 1.2e11
    assert e["cycles_to_failure"] == pytest.approx(1.2e11 * S**-3, rel=1e-12)
    assert e["miner_damage"] == pytest.approx(DAMAGE_E301, rel=1e-12)
    assert e["fatigue_safety_factor"] == 5.0
    assert e["value"] == pytest.approx(5.0 * DAMAGE_E301, rel=1e-12)
    assert e["verdict"] is False
    assert rows[E301_2018]["value"] is None
    assert any(n["code"] == E301_2018 and "gamma_f_dnvgl_2018" in n["reason"] for n in mf["not_comparable"])
    assert mf["spread_ratio"] == pytest.approx(5.0 * DAMAGE_E301 / (3.0 * DAMAGE_API), rel=1e-12)
    assert mf["most_onerous_code"] == E301_2009
    assert mf["verdict_changes"] is True
    # d_F 0.9: gamma_F = 5 + 3 x 0.1 / 0.2 = 6.5.
    high = {r["code"]: r for r in mf["adjacent_damage_0_9"]["codes"]}
    assert high[E301_2009]["fatigue_safety_factor"] == pytest.approx(6.5, rel=1e-12)
    assert high[E301_2009]["value"] == pytest.approx(6.5 * DAMAGE_E301, rel=1e-12)
    # A connecting link: API Table 3 gives a curve; DNV-OS-E301 F202 gives none for Kenter shackles.
    link = mf["connecting_link"]
    assert [r["code"] for r in link["codes"] if r["value"] is not None] == [API]
    assert any(n["code"] == E301_2009 and "F202" in n["reason"] for n in link["not_comparable"])


def results():
    return json.loads((REPORT / "results.json").read_text(encoding="utf-8"))


def builder():
    import importlib.util
    spec = importlib.util.spec_from_file_location(
        "code_sensitivity_report", ROOT / "scripts/reports/build_code_sensitivity_module_report.py")
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def test_committed_mooring_fatigue_results_match_hand_calculation():
    assert_mooring_fatigue_oracle(results()["mooring_line_fatigue"])


def test_api_replay_matches_mooring_fatigue_hand_calculation():
    assert_mooring_fatigue_oracle(builder().calculate_mooring_fatigue())


def test_single_bar_area_fails_mooring_fatigue_oracle():
    case = builder().calculate_mooring_fatigue()
    row = next(r for r in case["codes"] if r["code"] == E301_2009)
    row["value"] = 5.0 * CYCLES / (1.2e11 * (RANGE_KN * 1000.0 / (AREA / 2.0)) ** -3)  # one bar, not two
    with pytest.raises(AssertionError):
        assert_mooring_fatigue_oracle(case)


def test_report_shows_revision_m():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "5.11 Mooring line tension fatigue (revision M)" in text and "Table 25." in text
    (rev_m,) = [c for c in json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
                if c["revision"] == "M"]
    assert "mooring_line_fatigue" in rev_m["change"]
