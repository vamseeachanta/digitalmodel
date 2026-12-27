# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Revision X of the process_piping report: H19, the flexibility_screen.py run (#7112).

flexibility_screen.py (#8064) defines a second ``pipe_flexibility_screen``.
Revision X binds it as a report source and checks one symmetric expansion loop
against the hand calculation written out here; values are not read back from
the module.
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
    spec = importlib.util.spec_from_file_location("process_piping_report_x", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def hand_h19():
    """NPS 6, 7.11 mm wall, 20 barg, 20 to 150 C, anchors 30 m apart, loop legs 6 m and 6 m."""
    d, wall, c, mill = 168.3, 7.11, 1.5, 0.125  # mm
    p, sh, sc, y = 2.0, 130.0, 138.0, 0.4  # MPa
    ea, alpha, dt, spacing, leg = 200000.0, 1.2e-5, 130.0, 30.0, 6.0
    t = p * d / (2 * (sh + p * y))
    available = wall * (1 - mill) - c
    growth = spacing * alpha * dt * 1e3
    sa = 1.25 * sc + 0.25 * sh
    inner = d - 2 * wall
    inertia = math.pi * (d**4 - inner**4) / 64
    area = math.pi * (d**2 - inner**2) / 4
    leg_mm = leg * 1e3
    return {
        "pressure_thickness_mm": t,
        "required_nominal_thickness_mm": (t + c) / (1 - mill),
        "available_wall_mm": available,
        "mawp_barg": 2 * sh * available / (d - 2 * y * available) * 10,
        "thermal_growth_mm": growth,
        "allowable_displacement_stress_range_mpa": sa,
        "required_leg_length_m": math.sqrt(3 * ea * d * growth / (2 * sa)) / 1e3,
        "leg_bending_stress_mpa": 3 * ea * d * growth / (2 * leg_mm**2),
        "displacement_stress_utilisation": 3 * ea * d * growth / (2 * leg_mm**2) / sa,
        "anchor_force_kn": 12 * ea * inertia * growth / (2 * leg_mm**3) / 1e3,
        "fully_restrained_force_kn": ea * area * alpha * dt / 1e3,
        "eq16_value": d * growth / (2 * leg) ** 2,
        "eq16_limit": 208000 * sa / ea,
    }


def check(screen):
    for key, value in hand_h19().items():
        assert screen[key] == pytest.approx(value, rel=REL), key
    assert screen["leg_count"] == 2
    assert screen["stress_range_factor_f"] == 1.0
    assert screen["wall_ok"] is True
    assert screen["flexibility_ok"] is True  # 65.637 MPa against S_A = 205 MPa
    assert screen["eq16_assessed"] is True
    assert screen["formal_stress_analysis_required"] is False  # eq. (16) 54.698 <= K1 213.2


def test_delivered_results_match_h19():
    results = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    check(results["flexibility_screen"]["screen"])


def test_fresh_run_matches_h19():
    from digitalmodel.process_piping.flexibility_screen import pipe_flexibility_screen

    check(pipe_flexibility_screen(**builder().INPUTS["flexibility_screen"]))


def test_report_binds_flexibility_screen_as_revision_x():
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    assert "src/digitalmodel/process_piping/flexibility_screen.py" in manifest["sources"]
    html = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "[H19]" in html
    assert "<code>flexibility_screen.py</code> and <code>floater_screen.py</code> are outside" not in html
    changes = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    assert "flexibility_screen.py" in {c["revision"]: c["change"] for c in changes}["X"]


def test_revision_y_rebinds_to_the_merge_of_8812():
    """#8812 named branch commit 670b9868, which its squash merge left off main (#8610)."""
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    assert manifest["reviewed_source_revision"] == "5d4c5dcde83b5b9288ebda6591f88ad5c2b3381c"
    changes = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    assert [c["revision"] for c in changes][-2:] == ["X", "Y"]
    assert "5d4c5dcd" in changes[-1]["change"] and "#8812" in changes[-1]["change"]
