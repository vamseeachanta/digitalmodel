# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Revision Z of the process_piping report: H21, ballast_time of floater_screen.py (#7112).

Two synthetic ballast duties are checked against the hand calculation written
out here: time from a pump flow, flow from a target time, and the NPSHa of the
suction check with the suction loss from Colebrook-White solved by bisection
(not the module's fixed-point iteration). Values are not read back from the module.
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
    spec = importlib.util.spec_from_file_location("process_piping_report_z", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def delivered():
    """The built report files: the report folder commits only README.md and history rows."""
    module = builder()
    return module.kit.delivered(module.SPEC, module.build)


def colebrook(re, rr):
    """Darcy f from 1/sqrt(f) = -2 log10(rr/3.7 + 2.51/(Re sqrt(f))) by bisection on 1/sqrt(f)."""
    lo, hi = 1.0, 20.0  # x = 1/sqrt(f)
    for _ in range(200):
        x = 0.5 * (lo + hi)
        if x + 2.0 * math.log10(rr / 3.7 + 2.51 * x / re) > 0:
            hi = x
        else:
            lo = x
    return 1.0 / (0.5 * (lo + hi)) ** 2


def hand_h21():
    """Synthetic duty: 1200 m3, two pumps at 200 m3/h; suction line 0.2 m bore, 50 m, K = 3.5."""
    volume, pumps, per_pump = 1200.0, 2, 200.0
    d, length, eps, nu, k = 0.2, 50.0, 4.6e-5, 1.19e-6, 3.5
    rho, ps, pv, z, npshr = 1025.0, 101325.0, 2000.0, 1.5, 3.0
    v = per_pump / 3600.0 / (math.pi * d * d / 4.0)
    f = colebrook(v * d / nu, eps / d)
    loss = (f * length / d + k) * v * v / (2.0 * G)
    npsha = (ps - pv) / (rho * G) + z - loss
    return {
        "time_h": volume / (pumps * per_pump),  # 3.0 h
        "target_pump_flow_m3_h": volume / (pumps * 4.0),  # 150 m3/h per pump for 4 h
        "suction_velocity_m_s": v,
        "suction_loss_m": loss,
        "npsha_m": npsha,
        "margin_m": npsha - npshr,
        "margin_ratio": npsha / npshr,
    }


def check(rate, target):
    hand = hand_h21()
    assert rate["time_h"] == pytest.approx(hand["time_h"], rel=REL)
    assert rate["pump_flow_m3_h"] == 200.0 and rate["number_of_pumps"] == 2
    s = rate["suction"]
    for key in ("suction_velocity_m_s", "suction_loss_m", "npsha_m", "margin_m", "margin_ratio"):
        assert s[key] == pytest.approx(hand[key], rel=REL), key
    assert s["npshr_m"] == 3.0 and s["required_margin"] == "not established"
    assert rate["list_and_trim"]["status"] == "not established"
    assert target["pump_flow_m3_h"] == pytest.approx(hand["target_pump_flow_m3_h"], rel=REL)
    assert target["time_h"] == 4.0
    assert "suction" not in target


def test_hand_values_are_in_the_expected_range():
    hand = hand_h21()
    assert hand["time_h"] == 3.0 and hand["target_pump_flow_m3_h"] == 150.0
    assert hand["suction_velocity_m_s"] == pytest.approx(1.768388, rel=1e-6)
    assert 1.1 < hand["suction_loss_m"] < 1.3  # H20 head loss: same line and flow
    assert 10.0 < hand["npsha_m"] < 11.0


def test_delivered_results_match_h21():
    results = json.loads((delivered() / "results.json").read_text(encoding="utf-8"))
    check(results["ballast_rate"], results["ballast_target"])


def test_fresh_run_matches_h21():
    from digitalmodel.process_piping.floater_screen import ballast_time

    inputs = builder().INPUTS
    check(ballast_time(**inputs["ballast_rate"]), ballast_time(**inputs["ballast_target"]))


def test_report_adds_ballast_time_as_revision_z():
    html = (delivered() / "index.html").read_text(encoding="utf-8")
    assert "[H21]" in html
    changes = json.loads((delivered() / "changes.json").read_text(encoding="utf-8"))
    assert "Z" in [entry["revision"] for entry in changes]
