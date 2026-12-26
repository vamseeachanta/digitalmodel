# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Revisions R and S of the process_piping report: H18 and the F15 to F17 refusals (#7112).

Kept apart from test_process_piping_module_report.py because that file is a
bound source of the report: editing it would change the digest the reviewed
revision must hold. The expected values below are hand calculations written
out here, not values read back from the module.
"""
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
REPORT = ROOT / "docs/reports/modules/process_piping"
SCRIPT = ROOT / "scripts/reports/build_process_piping_module_report.py"
REL = 1e-9


def builder():
    spec = importlib.util.spec_from_file_location("process_piping_report_r", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def hand_h18():
    """H18 by hand: NPS 6, 7.11 mm wall, 20 barg, 20 to 150 C, 30 m run, legs 6 m and 3 m."""
    d, wall, c, mill = 0.1683, 7.11e-3, 1.5e-3, 0.125
    p, s, y = 2.0e6, 138e6, 0.4
    t = p * d / (2 * (s + p * y))
    available = wall * (1 - mill) - c
    mawp = 2 * s * available / (d - 2 * y * available)
    growth = 30.0 * 1.2e-5 * (150.0 - 20.0)
    sa = 1.0 * (1.25 * 138e6 + 0.25 * 130e6)
    e = 200e9
    inner = d - 2 * wall
    inertia = math.pi * (d**4 - inner**4) / 64
    legs = {}
    for length in (6.0, 3.0):
        stress = 3 * e * d * growth / length**2
        legs[length] = {
            "bending_stress_range_mpa": stress / 1e6,
            "utilisation": stress / sa,
            "anchor_force_kn": 12 * e * inertia * growth / length**3 / 1e3,
        }
    return {
        "pressure_design_thickness_mm": t * 1e3,
        "minimum_nominal_thickness_mm": (t + c) / (1 - mill) * 1e3,
        "mawp_barg": mawp / 1e5,
        "free_thermal_growth_mm": growth * 1e3,
        "allowable_stress_range_mpa": sa / 1e6,
        "required_leg_length_m": math.sqrt(3 * e * d * growth / sa),
        "legs": legs,
        "simplified_criterion_value": 168.3 * (growth * 1e3) / (30.0 - 24.0) ** 2,
    }


def check(screen):
    hand = hand_h18()
    for key in ("pressure_design_thickness_mm", "minimum_nominal_thickness_mm", "mawp_barg",
                "free_thermal_growth_mm", "allowable_stress_range_mpa",
                "simplified_criterion_value"):
        assert screen[key] == pytest.approx(hand[key], rel=REL), key
    assert [leg["leg_length_m"] for leg in screen["legs"]] == [6.0, 3.0]
    for leg in screen["legs"]:
        expected = hand["legs"][leg["leg_length_m"]]
        for key, value in expected.items():
            assert leg[key] == pytest.approx(value, rel=REL), (leg["leg_length_m"], key)
        assert leg["required_leg_length_m"] == pytest.approx(hand["required_leg_length_m"], rel=REL)
    assert [leg["adequate"] for leg in screen["legs"]] == [True, False]
    assert screen["governing_leg_length_m"] == 3.0
    assert screen["nominal_wall_adequate"] is True
    assert screen["simplified_criterion_satisfied"] is False
    assert screen["formal_analysis_required"] is True


def test_delivered_results_match_h18():
    results = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    check(results["flexibility"]["screen"])


def test_fresh_run_matches_h18():
    from digitalmodel.process_piping.pipe_flexibility import pipe_flexibility_screen

    inputs = builder().INPUTS["flexibility"]
    check(pipe_flexibility_screen(**inputs))


def test_findings_f15_to_f17_are_refused():
    """F15 to F17 are fixed in revision S: each probe is now a ValueError."""
    flex = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))["flexibility"]
    findings = flex["findings"]
    assert findings["f15_subnormal_leg"].startswith("ValueError") and "underflow" in findings["f15_subnormal_leg"]
    assert findings["f16_huge_leg"].startswith("ValueError") and "overflow" in findings["f16_huge_leg"]
    assert findings["f17_string_legs"].startswith("ValueError: leg_lengths_m")
    assert findings["f17_bool_leg"].startswith("ValueError: leg_lengths_m")
    assert findings == builder().calculate_flexibility()["flexibility"]["findings"]


def test_report_names_revisions_r_and_s_and_h18():
    html = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "pipe_flexibility.py" in html
    assert "[H18]" in html
    changes = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    revisions = [c["revision"] for c in changes]
    # Later revisions (U: after-merge read of #7623) may follow T.
    assert revisions[revisions.index("R"):revisions.index("R") + 3] == ["R", "S", "T"]
    assert "F17 (fixed)" in html and "(open)" not in html


def test_h18_distinguishes_resultant_and_assumed_growth():
    html = (REPORT / "index.html").read_text(encoding="utf-8")
    resultant_mm = 24 * 1.2e-5 * (150 - 20) * 1000
    criterion = 168.3 * resultant_mm / (30 - 24)**2
    assert "developed length L = 30 m" in html and "anchor separation U = 24 m" in html
    assert f"{resultant_mm:.3f} mm" in html and f"{criterion:.3f} &lt; 213.2" in html
    assert "conservative assumption" in html and "exemption is not met" not in html


def test_h18_leg_calculation_has_force_units_and_grouped_stress():
    html = (REPORT / "index.html").read_text(encoding="utf-8")
    length = hand_h18()["required_leg_length_m"]
    assert "4.725864 × 10⁹ N;" in html
    assert f"√[4.725864 × 10⁹ / (205 × 10⁶)] = {length:.6f} m" in html


def test_h18_growth_row_names_temperature_rise():
    html = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "Free thermal growth, 30 m at ΔT = 130 °C" in html
