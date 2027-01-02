# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Revision Y of the process_piping report: H20, line_pressure_drop of floater_screen.py (#7112).

floater_screen.py (#7720) is bound as a report source. One synthetic seawater
line is checked against the hand calculation written out here: Colebrook-White
solved by bisection (not the module's fixed-point iteration) and Swamee-Jain in
closed form. Values are not read back from the module.
"""
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_process_piping_module_report.py"
REL = 1e-9
G = 9.80665  # m/s2, standard gravity


def builder():
    spec = importlib.util.spec_from_file_location("process_piping_report_y", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def delivered():
    """The built report files: the report folder commits only README.md and history rows."""
    module = builder()
    return module.kit.delivered(module.SPEC, module.build)


def colebrook_by_bisection(re, rr):
    """Root of g(x) = x + 2 log10(rr/3.7 + 2.51 x/Re), x = 1/sqrt(f); g rises with x."""
    lo, hi = 1.0, 30.0
    for _ in range(200):
        mid = 0.5 * (lo + hi)
        if mid + 2.0 * math.log10(rr / 3.7 + 2.51 * mid / re) > 0.0:
            hi = mid
        else:
            lo = mid
    x = 0.5 * (lo + hi)
    return 1.0 / (x * x)


def hand_h20():
    """200 m3/h seawater, 0.2 m bore, 50 m, eps 0.046 mm, K 3.5, rise 4 m (all synthetic)."""
    q, d, length, eps = 200.0 / 3600.0, 0.2, 50.0, 4.6e-5
    rho, nu, k, dz, limit = 1025.0, 1.19e-6, 3.5, 4.0, 3.0
    v = q / (math.pi * d * d / 4.0)
    re = v * d / nu
    rr = eps / d
    f = colebrook_by_bisection(re, rr)
    f_sj = 0.25 / math.log10(rr / 3.7 + 5.74 / re**0.9) ** 2
    vh = v * v / (2.0 * G)
    hf, hm = f * length / d * vh, k * vh
    return {
        "velocity_m_s": v,
        "reynolds": re,
        "friction_factor": f,
        "swamee_jain_friction_factor": f_sj,
        "swamee_jain_spread_percent": 100.0 * (f_sj / f - 1.0),
        "friction_head_m": hf,
        "minor_head_m": hm,
        "head_loss_m": hf + hm,
        "total_head_m": hf + hm + dz,
        "pressure_drop_kpa": rho * G * (hf + hm) / 1000.0,
        "total_pressure_drop_kpa": rho * G * (hf + hm + dz) / 1000.0,
        "velocity_utilisation": v / limit,
    }


def check(line):
    hand = hand_h20()
    for key, value in hand.items():
        if key == "velocity_utilisation":
            continue
        # The spread is a ratio less one, so its relative error is larger; 1e-6 here.
        rel = 1e-6 if key == "swamee_jain_spread_percent" else REL
        assert line[key] == pytest.approx(value, rel=rel), key
    assert line["regime"] == "turbulent"
    assert line["elevation_change_m"] == 4.0
    assert line["velocity_check"]["status"] == "within"  # 1.768 m/s against 3 m/s
    assert line["velocity_check"]["utilisation"] == pytest.approx(hand["velocity_utilisation"], rel=REL)
    assert line["warnings"] == []


def test_hand_values_are_in_the_expected_range():
    hand = hand_h20()
    assert hand["velocity_m_s"] == pytest.approx(1.768388, rel=1e-6)
    assert 2.9e5 < hand["reynolds"] < 3.0e5
    assert 0.015 < hand["friction_factor"] < 0.017


def test_delivered_results_match_h20():
    results = json.loads((delivered() / "results.json").read_text(encoding="utf-8"))
    check(results["floater_line"])


def test_fresh_run_matches_h20():
    from digitalmodel.process_piping.floater_screen import line_pressure_drop

    check(line_pressure_drop(**builder().INPUTS["floater_line"]))


def test_report_binds_floater_screen_as_revision_y():
    manifest = json.loads((delivered() / "manifest.json").read_text(encoding="utf-8"))
    assert "src/digitalmodel/process_piping/floater_screen.py" in manifest["sources"]
    html = (delivered() / "index.html").read_text(encoding="utf-8")
    assert "[H20]" in html
    assert "<code>floater_screen.py</code> is outside this report" not in html
    changes = json.loads((delivered() / "changes.json").read_text(encoding="utf-8"))
    assert "Y" in [entry["revision"] for entry in changes]
