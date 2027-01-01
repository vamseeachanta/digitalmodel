# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Revision E of the code_sensitivity report: lift_point worked by hand (#7108).

A synthetic 40 t offshore lift on one lift point, 4000 mm2 net section, S355,
DNV 2.7-3 R60 chosen. The factors are those held in lifting_lug.code_checks;
the arithmetic below is written out by hand and not read back from the module.
"""
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
REPORT = ROOT / "docs/reports/modules/code_sensitivity"

N001, D273, API = "DNVGL-ST-N001 (2016-06)", "DNV 2.7-3 (2011-05)", "API RP 2A-WSD (21st edition)"
STATIC_KN = 40.0 * 9.81  # 392.4 kN
# N001: dynamic 1 + 0.25 (100 / 40)^0.5 = 1.395285, skew 1.0, consequence 1.3, load 1.3.
N001_TOTAL = (1 + 0.25 * math.sqrt(100 / 40)) * 1.0 * 1.3 * 1.3  # 2.358031
# 2.7-3 R60: design 1.4 + 0.8 (50 / 40)^0.5 = 2.294427, single lift point 1.4.
D273_TOTAL = (1.4 + 0.8 * math.sqrt(50 / 40)) * 1.4  # 3.212198
HAND = {  # code: (total factor, allowable MPa, utilisation)
    N001: (N001_TOTAL, 355 / 1.15, STATIC_KN * N001_TOTAL * 1000 / 4000 / (355 / 1.15)),  # 0.749356
    D273: (D273_TOTAL, 0.85 * 355, STATIC_KN * D273_TOTAL * 1000 / 4000 / (0.85 * 355)),  # 1.044297
    API: (2.0, 0.6 * 355, STATIC_KN * 2.0 * 1000 / 4000 / (0.6 * 355)),  # 0.921127
}


def test_hand_values_as_printed():
    assert HAND[N001][2] == pytest.approx(0.749356, abs=5e-7)
    assert HAND[D273][2] == pytest.approx(1.044297, abs=5e-7)
    assert HAND[API][2] == pytest.approx(0.921127, abs=5e-7)


def check(lift):
    rows = {r["code"]: r for r in lift["codes"]}
    assert set(rows) == set(HAND)
    for code, (total, allowable, utilisation) in HAND.items():
        r = rows[code]
        assert r["total_factor"] == pytest.approx(total, rel=1e-12)
        assert r["allowable_mpa"] == pytest.approx(allowable, rel=1e-12)
        assert r["value"] == pytest.approx(utilisation, rel=1e-12)
        assert r["verdict"] is (utilisation <= 1.0)
        assert r["ratio_to_chosen"] == pytest.approx(utilisation / HAND[D273][2], rel=1e-12)
    assert lift["most_onerous_code"] == D273
    assert lift["spread_ratio"] == pytest.approx(HAND[D273][2] / HAND[N001][2], rel=1e-12)
    assert lift["verdict_changes"] is True


def test_delivered_results_match_hand():
    results = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    check(results["lift_point"])


def test_fresh_run_matches_hand():
    from digitalmodel.code_sensitivity import code_sensitivity

    r = code_sensitivity("lift_point_tension", {"gross_mass_t": 40.0, "net_area_mm2": 4000.0,
                                                "yield_strength_mpa": 355.0}, D273)
    check({**r, "codes": [{**c, "total_factor": c["steps"]["total load factor on the static load"]["value"],
                           "allowable_mpa": c["steps"]["allowable stress"]["value"]} for c in r["codes"]]})


def test_report_binds_lift_point_as_revision_e():
    html = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "5.4 Lift-point member in axial tension" in html
    changes = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    assert "E" in [entry["revision"] for entry in changes]


def test_offshore_dynamic_factor_uses_three_tonne_minimum():
    from digitalmodel.lifting_lug.code_checks import n001_dynamic_factor

    for mass in (1, 3):
        assert n001_dynamic_factor(mass, "offshore") == pytest.approx(2.443376, abs=5e-7)
    html = (REPORT / "index.html").read_text(encoding="utf-8")
    assert f"{N001}: Table 16-1 (assumed)" in html
    assert "1 + 0.25 (100 / max(mass, 3))^0.5" in html


def test_r60_design_factor_levels_off_at_fifty_tonnes():
    from digitalmodel.lifting_lug.code_checks import dnv_273_load_factors

    for mass in (50, 100):
        design = dnv_273_load_factors(mass, "R60")[0].value
        assert design == pytest.approx(2.2)
        assert design * 1.4 == pytest.approx(3.08)
    html = (REPORT / "index.html").read_text(encoding="utf-8")
    assert f"{D273}: Table 3-4 (assumed)" in html
    assert "1.4 + 0.8 (50 / mass)^0.5 below 50 t, 2.2 at and above 50 t" in html
    assert "R60 design factor decreases as mass rises to 50 t and stays at 2.2 thereafter" in html
