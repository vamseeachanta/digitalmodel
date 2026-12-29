# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand checks and delivery integrity of the on-bottom stability module report (#7858).

Expected values are the section 5 hand calculations, never builder output.
All inputs, factors and coefficients are synthetic placeholders.
"""
import copy
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_on_bottom_stability_module_report.py"
REPORT = ROOT / "docs/reports/modules/on_bottom_stability"
EXACT = {"rel": 1e-12, "abs": 0}


def builder():
    spec = importlib.util.spec_from_file_location("on_bottom_stability_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def hand_case(t_coat):
    dc = 0.3 + 2 * t_coat
    w = 9.81 * math.pi / 4 * (7800 * (0.09 - 0.0729) + 2400 * (dc**2 - 0.09) - 1025 * dc**2)
    q = 0.5 * 1025 * dc * 1.5**2
    fh, fz = 1.5 * q, 0.9 * 1.0 * q
    demand = 1.1 * (fh + 0.6 * fz)
    return dc, w, q, fh, fz, demand


def assert_hand_values(data):
    w = data["worked"]
    # Bracket 7800 x 0.0171 + 2400 x 0.07 - 1025 x 0.16 = 137.38 kg/m per pi/4.
    assert w["W_s_N_m"] == pytest.approx(9.81 * math.pi / 4 * 137.38, **EXACT)
    p = w["peaks"]
    assert p["dynamic_pressure_N_m"] == pytest.approx(461.25, **EXACT)
    assert p["horizontal_N_m"] == pytest.approx(691.875, **EXACT)
    assert p["lift_N_m"] == pytest.approx(415.125, **EXACT)
    assert p["KC_extreme"] == pytest.approx(25.0, **EXACT)
    assert p["current_ratio"] == pytest.approx(0.5, **EXACT)
    c = w["check"]
    ws = 9.81 * math.pi / 4 * 137.38
    assert c["demand_N_m"] == pytest.approx(1.1 * 940.95, **EXACT)
    assert c["capacity_N_m"] == pytest.approx(0.6 * ws, **EXACT)
    assert c["lateral_utilisation"] == pytest.approx(1.1 * 940.95 / (0.6 * ws), **EXACT)
    assert c["vertical_utilisation"] == pytest.approx(1.1 * 415.125 / ws, **EXACT)
    assert c["is_stable"] is False and c["governing_check"] == "absolute_lateral"
    m = w["margin"]
    assert m["required_weight_N_m"] == pytest.approx(1.1 * 940.95 / 0.6, **EXACT)
    assert m["required_vertical_weight_N_m"] == pytest.approx(1.1 * 415.125, **EXACT)
    # Eq. (3.3) form with x = D_c / z0 = 4000, heading 90 deg.
    x = 4000.0
    assert data["V_D_m_s"] == pytest.approx(
        0.6 * ((1 + 1 / x) * math.log(1 + x) - 1) / math.log(1 + 3.0 / 1e-4), rel=1e-12)
    for t, row in zip(data["inputs"]["sweep_t_coat_m"], data["sweep"]):
        dc, ws_t, q, fh, fz, demand = hand_case(t)
        assert row["coated_diameter_m"] == pytest.approx(dc, **EXACT)
        assert row["W_s_N_m"] == pytest.approx(ws_t, rel=1e-12)
        assert row["peaks"]["horizontal_N_m"] == pytest.approx(fh, **EXACT)
        assert row["check"]["lateral_utilisation"] == pytest.approx(demand / (0.6 * ws_t), rel=1e-12)
        assert row["check"]["is_stable"] is (max(demand / (0.6 * ws_t), 1.1 * fz / ws_t) <= 1)
    # 150 mm of concrete: eta_h = 1552.57 / 1906.4 = 0.814, no slip.
    assert data["sweep"][-1]["check"]["is_stable"] is True
    assert data["f1_refused_weights"] == ["'1000'", "None"]


def test_public_functions_match_hand_values(tmp_path):
    assert_hand_values(builder().calculate(tmp_path / "calc"))


def test_delivered_results_match_hand_values():
    assert_hand_values(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_regenerated_wrong_value_fails_hand_checks(tmp_path, monkeypatch):
    module = builder()
    original = module.calculate

    def wrong(scratch):
        data = copy.deepcopy(original(scratch))
        data["worked"]["peaks"]["lift_N_m"] = 461.25
        return data

    monkeypatch.setattr(module, "calculate", wrong)
    module.build(tmp_path / "scratch", tmp_path / "out")
    with pytest.raises(AssertionError):
        assert_hand_values(json.loads((tmp_path / "out/results.json").read_text(encoding="utf-8")))


def test_scratch_inside_checkout_is_refused():
    with pytest.raises(ValueError, match="outside the checkout"):
        builder().calculate(ROOT / "scratch-in-checkout")


def test_rendered_hand_steps_match_independent_values():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    section = page.split('<h2 id="s5">', 1)[1].split('<h2 id="s6">', 1)[0]
    ws = 9.81 * math.pi / 4 * 137.38
    for text in (f"= {ws:.3f} N/m", "q = 0.5 × 1025 × 0.4 × 1.5² = 461.250 N/m",
                 f"= {1.1 * 940.95 / 0.6:.3f} N/m", f"η<sub>h</sub> = {1.1 * 940.95 / (0.6 * ws):.4f}"):
        assert text in section, text


def test_delivery_rebuilds_byte_identical_with_valid_links(tmp_path):
    module = builder()
    module.kit.check_delivery(module.SPEC, module.build, tmp_path)


def test_printed_weight_gate():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert page.index("w &gt; 0") < page.index("η<sub>h</sub> =")
    assert "w ≤ 0 fails" in page


def test_sweep_changes_kc_only():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    for row in data["sweep"]:
        assert row["peaks"]["current_ratio"] == 0.5
        assert row["peaks"]["KC_extreme"] == pytest.approx(10 / row["coated_diameter_m"])
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "KC falls from 25 to 16.6667" in page
    assert "M = V/U stays at 0.5" in page
