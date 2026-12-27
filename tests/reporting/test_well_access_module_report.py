# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand checks and delivery integrity of the well_access module report (#7860).

Expected values are the hand calculations H1 to H4 of the report, section 5,
never builder output.
"""
import copy
import importlib.util
import json
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_well_access_module_report.py"
REPORT = ROOT / "docs/reports/modules/well_access"
EXACT = {"rel": 1e-12, "abs": 1e-12}
WELL_DAYS = 10 * 20 * 365.0


def builder():
    spec = importlib.util.spec_from_file_location("well_access_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def assert_hand_values(data):
    # H1: NHPP integral over the age bands, 20-year life, 10 wells.
    assert data["lwi_demand_per_well"] == pytest.approx(0.15 * 10 + 0.25 * 10, **EXACT)
    assert data["workover_demand_per_well"] == pytest.approx(0.03 * 20, **EXACT)
    dry, sub = data["dry_tree"], data["subsea"]
    assert dry["events"] == {"light_well_intervention": [40.0, 40.0, 0.0], "workover": [6.0, 6.0, 0.0]}
    assert sub["events"] == {"light_well_intervention": [40.0, 24.0, 16.0], "workover": [6.0, 3.0, 3.0]}
    # H2: subsea pools; batched LWI campaigns capped at one a year, MODU one mob per event.
    assert sub["pools"]["lwi_vessel"] == pytest.approx(
        {"demand_days": 24 * 8 + 20 * 20, "available_days": 60 * 20, "rho": 0.4933,
         "wait_days": 0.0, "mobilisation_days": 20 * 20}, **EXACT)
    assert sub["pools"]["modu"] == pytest.approx(
        {"demand_days": 3 * 45 + 3 * 30, "available_days": 30 * 20, "rho": 0.375,
         "wait_days": 0.0, "mobilisation_days": 3 * 30}, **EXACT)
    assert dry["pools"]["lwi_vessel"]["rho"] == pytest.approx(0.2667, **EXACT)
    assert dry["pools"]["modu"]["rho"] == pytest.approx(0.45, **EXACT)
    # H3: uptime U = A (1 - f_int - f_def), rounded as the module rounds.
    f_int_sub = (24 * 8 + 3 * 45) / WELL_DAYS
    f_def_sub = (16 + 3) * 90 / WELL_DAYS
    assert sub["uptime"]["f_intervention"] == pytest.approx(round(f_int_sub, 6), **EXACT)
    assert sub["uptime"]["f_deferred"] == pytest.approx(round(f_def_sub, 6), **EXACT)
    assert sub["uptime"]["field_uptime"] == pytest.approx(round(0.95 * (1 - f_int_sub - f_def_sub), 4), **EXACT)
    f_int_dry = (40 * 8 + 6 * 45) / WELL_DAYS
    assert dry["uptime"]["f_deferred"] == 0.0
    assert dry["uptime"]["field_uptime"] == pytest.approx(round(0.95 * (1 - f_int_dry), 4), **EXACT)
    assert data["uptime_delta"] == pytest.approx(0.9423 - 0.9235, abs=1e-12)
    # H4: F1 is fixed; a NaN or 1.5 multiplier and a misspelt key are refused by name.
    assert data["f1_refusal_nan_multiplier"].startswith("access_multiplier['light_well_intervention']")
    assert data["f1_refusal_multiplier_1p5"].endswith("got 1.5")
    assert "light_well_interventions" in data["f1_refusal_misspelt_key"]
    assert set(data["f2_refusals"]) == {"duration_days", "available_days_per_year", "mobilisation_lead_days"}
    for field, message in data["f2_refusals"].items():
        assert field in message
    # H4. Dry tree has no lead. For the reduced-capacity case only the denominator changes.
    assert all(pool["mobilisation_days"] == 0 for pool in dry["pools"].values())
    assert data["mobilisation_delta_days"] == 20 * 20 + 3 * 30
    assert data["tight_lwi"] == {
        "resource_class": "lwi_vessel", "available_days": 25 * 20, "demand_days": 592,
        "mobilisation_days": 400, "rho": 592 / 500, "wait_days": 592 - 500,
    }


def test_public_functions_match_hand_values(tmp_path):
    assert_hand_values(builder().calculate(tmp_path / "calc"))


def test_delivered_results_match_hand_values():
    assert_hand_values(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_regenerated_wrong_value_fails_hand_checks(tmp_path, monkeypatch):
    module = builder()
    original = module.calculate

    def wrong(scratch):
        data = copy.deepcopy(original(scratch))
        data["subsea"]["uptime"]["field_uptime"] = 0.95
        return data

    monkeypatch.setattr(module, "calculate", wrong)
    module.build(tmp_path / "scratch", tmp_path / "out")
    with pytest.raises(AssertionError):
        assert_hand_values(json.loads((tmp_path / "out/results.json").read_text(encoding="utf-8")))


def test_scratch_inside_checkout_is_refused():
    with pytest.raises(ValueError, match="outside the checkout"):
        builder().calculate(ROOT / "scratch-in-checkout")


def test_delivery_rebuilds_byte_identical_with_valid_links(tmp_path):
    module = builder()
    module.kit.check_delivery(module.SPEC, module.build, tmp_path)


def test_rendered_hand_steps_match_independent_values():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    section = page.split('<h2 id="s5">', 1)[1].split('<h2 id="s6">', 1)[0]
    for text in (
        "0.15 × 10 + 0.25 × 10 = 4.000",
        "24 × 8 + 20 × 20 = 592 days",
        "592/1200 = 0.4933",
        "20 × 20 + 3 × 30 − 0 = 490 days",
        "592/500 = 1.184",
        "592 − 500 = 92 days",
        f"(24 × 8 + 3 × 45)/73 000 = {(24 * 8 + 3 * 45) / WELL_DAYS:.6f}",
        f"(16 + 3) × 90/73 000 = {(16 + 3) * 90 / WELL_DAYS:.6f}",
        f"U = 0.95 × (1 − {(24 * 8 + 3 * 45) / WELL_DAYS:.6f} − {(16 + 3) * 90 / WELL_DAYS:.6f}) = 0.9235",
    ):
        assert text in section, text
