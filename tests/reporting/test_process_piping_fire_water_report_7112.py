# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Revision AA of the process_piping report: H22, fire_water_demand of floater_screen.py (#7112).

One synthetic design fire area is checked against the hand calculation written
out here: deluge demand sum(A r), the hydrant allowance n q, the split on a
symmetric two-path ring main (equal paths, so half the demand on each), and the
pump discharge pressure and head for a remote required pressure. Colebrook-White
is solved by bisection, not by the module's iteration. Values are not read back
from the module.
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
    spec = importlib.util.spec_from_file_location("process_piping_report_aa", SCRIPT)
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


def hand_h22():
    """Zones 500 m2 at 10 and 200 m2 at 12.5 L/(min m2); 2 hydrants at 50 m3/h;
    ring 0.3 m bore, two 150 m paths with K = 2, 20 m rise, 700 kPa at the remote node."""
    deluge = 500.0 * 10.0 * 60.0 / 1000.0 + 200.0 * 12.5 * 60.0 / 1000.0  # 300 + 150 m3/h
    hydrant = 2 * 50.0
    demand = deluge + hydrant  # 550 m3/h
    d, length, eps, nu, k, rho, rise, p_remote = 0.3, 150.0, 4.6e-5, 1.19e-6, 2.0, 1025.0, 20.0, 700.0
    q = demand / 2.0  # equal paths carry equal flow
    v = q / 3600.0 / (math.pi * d * d / 4.0)
    f = colebrook(v * d / nu, eps / d)
    loss = (f * length / d + k) * v * v / (2.0 * G)
    p_pump = p_remote + rho * G * (loss + rise) / 1000.0
    return {"deluge_flow_m3_h": deluge, "hydrant_flow_m3_h": hydrant, "demand_m3_h": demand,
            "path_flow_m3_h": q, "velocity_m_s": v, "head_loss_m": loss,
            "pump_discharge_pressure_kpa": p_pump, "pump_head_m": p_pump * 1000.0 / (rho * G)}


def check(result):
    hand = hand_h22()
    for key in ("deluge_flow_m3_h", "hydrant_flow_m3_h", "demand_m3_h",
                "pump_discharge_pressure_kpa", "pump_head_m"):
        assert result[key] == pytest.approx(hand[key], rel=REL), key
    assert [z["flow_m3_h"] for z in result["zones"]] == pytest.approx([300.0, 150.0], rel=REL)
    ring = result["ring_main"]
    assert ring["status"] == "computed"
    assert ring["path_a_flow_m3_h"] == pytest.approx(hand["path_flow_m3_h"], rel=REL)
    assert ring["path_b_flow_m3_h"] == pytest.approx(hand["path_flow_m3_h"], rel=REL)
    assert ring["path_a_velocity_m_s"] == pytest.approx(hand["velocity_m_s"], rel=REL)
    assert ring["head_loss_m"] == pytest.approx(hand["head_loss_m"], rel=REL)
    assert "pump_redundancy" not in result


def test_hand_values_are_in_the_expected_range():
    hand = hand_h22()
    assert (hand["deluge_flow_m3_h"], hand["hydrant_flow_m3_h"], hand["demand_m3_h"]) == (450.0, 100.0, 550.0)
    assert hand["velocity_m_s"] == pytest.approx(1.080682, rel=1e-6)
    assert 0.5 < hand["head_loss_m"] < 1.0
    assert 905.0 < hand["pump_discharge_pressure_kpa"] < 910.0  # 700 + 1025 g (loss + 20) / 1000


def test_delivered_results_match_h22():
    results = json.loads((delivered() / "results.json").read_text(encoding="utf-8"))
    check(results["fire_water"])


def test_fresh_run_matches_h22():
    from digitalmodel.process_piping.floater_screen import fire_water_demand

    check(fire_water_demand(**builder().INPUTS["fire_water"]))


def test_report_adds_fire_water_demand_as_revision_aa():
    html = (delivered() / "index.html").read_text(encoding="utf-8")
    assert "[H22]" in html
    changes = json.loads((delivered() / "changes.json").read_text(encoding="utf-8"))
    assert "AA" in [entry["revision"] for entry in changes]
