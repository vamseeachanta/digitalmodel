# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Revision R of the process_piping report: the pipe_flexibility screen, H18 (#7112).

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


def test_open_findings_are_recorded_as_observed():
    """F15 to F17 are open: the report records what the code does today."""
    flex = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))["flexibility"]
    findings = flex["open_findings"]
    assert findings["f15_subnormal_leg"].startswith("ZeroDivisionError")
    assert findings["f16_huge_leg"].startswith("OverflowError")
    assert findings["f17_string_legs"] == "accepted"
    assert findings["f17_bool_leg"] == "accepted"


def test_report_names_revision_r_and_h18():
    html = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "pipe_flexibility.py" in html
    assert "[H18]" in html
    changes = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    revisions = changes if isinstance(changes, list) else changes.get("changes", changes)
    assert any(entry.get("revision") == "R" for entry in revisions)
