# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand checks and delivery integrity of the tug module report (#7113).

Expected values are the closed forms H1 to H6 of the report, section 5,
never builder output.
"""
import copy
import importlib.util
import json
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_tug_module_report.py"
REPORT = ROOT / "docs/reports/modules/tug"
EXACT = {"rel": 1e-9, "abs": 0}
G = 9.80665


def builder():
    spec = importlib.util.spec_from_file_location("tug_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def assert_hand_values(data):
    # H1: 0.0145 t/kW x 3000 kW; astern 0.95; transverse 1.00 (ASD).
    bp = data["bollard_pull"]
    assert bp["ahead_t"] == pytest.approx(43.5, **EXACT)
    assert bp["astern_t"] == pytest.approx(41.325, **EXACT)
    assert bp["transverse_t"] == pytest.approx(43.5, **EXACT)
    # H2: q = 0.5 x 1025 x (10 x 0.514444)^2; F = q A C / (1000 g).
    q = 0.5 * 1025.0 * (10 * 0.514444) ** 2
    assert data["escort"]["steering_t"] == pytest.approx(q * 100 * 1.6 / (1000 * G), **EXACT)
    assert data["escort"]["braking_t"] == pytest.approx(q * 100 * 0.9 / (1000 * G), **EXACT)
    assert data["escort"]["exceeds_bollard_pull"] is True
    # H3: wind, current and drift in kN over g; required = sum / 0.8.
    req = data["required_bp"]
    wind = 0.5 * 0.001222 * 20**2 * 400 / G
    current = 0.5 * 1.025 * 1**2 * 100 / G
    drift = 1.025 * 20 * (0.5 * 2) ** 2 / 8
    assert req["wind_t"] == pytest.approx(wind, **EXACT)
    assert req["current_t"] == pytest.approx(current, **EXACT)
    assert req["wave_drift_t"] == pytest.approx(drift, **EXACT)
    assert req["required_t"] == pytest.approx((wind + current + drift) / 0.8, **EXACT)
    assert req["required_t"] == pytest.approx(22.197, abs=5e-4)
    # H4: K = 2.625 - 43.5 g / 1600 (200 < T_b < 1000 kN); DNV 2010 3.64 - 0.8 x 43.5/50; ABS 2.
    k = 2.625 - 43.5 * G / 1600
    tl = data["towline"]
    assert tl["dnv_factor"] == pytest.approx(k, **EXACT)
    assert tl["dnv_required_mbl_t"] == pytest.approx(43.5 * k, **EXACT)
    assert tl["dnv_required_mbl_t"] == pytest.approx(102.590, abs=5e-4)
    assert tl["dnv_2010_factor"] == pytest.approx(3.64 - 0.8 * 43.5 / 50, **EXACT)
    assert tl["abs_factor"] == pytest.approx(2.0, **EXACT)
    # H5: U = 250 g J = 2451.6625 kJ.
    assert data["snapback_kj"] == pytest.approx(250 * 9806.65 / 1000, **EXACT)
    # H6: 0.5 x 1e7 kg x 0.2^2 x 1.5 x 0.7 x 1.0 / 1000 = 210 kJ; 210/300.
    assert data["berthing"]["energy_kj"] == pytest.approx(210.0, **EXACT)
    assert data["berthing"]["utilisation"] == pytest.approx(0.7, **EXACT)
    assert data["berthing"]["adequate"] is True
    # F1: NaN power, True power and NaN escort speed are refused.
    assert set(data["f1_probes"].values()) == {"refused"}


def test_public_functions_match_hand_values(tmp_path):
    assert_hand_values(builder().calculate(tmp_path / "calc"))


def test_delivered_results_match_hand_values():
    assert_hand_values(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_regenerated_wrong_value_fails_hand_checks(tmp_path, monkeypatch):
    module = builder()
    original = module.calculate

    def wrong(scratch):
        data = copy.deepcopy(original(scratch))
        data["towline"]["dnv_required_mbl_t"] = 87.0
        return data

    monkeypatch.setattr(module, "calculate", wrong)
    module.build(tmp_path / "scratch", tmp_path / "out")
    with pytest.raises(AssertionError):
        assert_hand_values(json.loads((tmp_path / "out/results.json").read_text(encoding="utf-8")))


def test_scratch_in_checkout_is_refused():
    with pytest.raises(ValueError, match="outside the checkout"):
        builder().calculate(ROOT / "scratch-in-checkout")


def test_delivery_rebuilds_byte_identical_with_valid_links(tmp_path):
    module = builder()
    module.kit.check_delivery(module.SPEC, module.build, tmp_path)


def test_reviewed_revision_holds_the_bound_source_bytes():
    module = builder()
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    try:
        module.check_reviewed_revision(manifest)
    except LookupError as error:
        pytest.skip(str(error))


def test_reviewed_baseline_refuses_an_undeclared_change():
    """The pin must hold the reviewed digests; every later change is declared."""
    module = builder()
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    towline = "src/digitalmodel/tug/towline.py"
    assert manifest["changed_since_review"] == [towline]
    assert manifest["sources"][towline] != manifest["reviewed_sources"][towline]
    try:
        module.check_reviewed_revision(manifest)
    except LookupError as error:
        pytest.skip(str(error))
    hidden = {**manifest, "changed_since_review": []}
    with pytest.raises(AssertionError, match="changed_since_review"):
        module.check_reviewed_revision(hidden)
    forged = {**manifest, "reviewed_sources": {**manifest["reviewed_sources"], towline: manifest["sources"][towline]}}
    with pytest.raises(AssertionError):
        module.check_reviewed_revision(forged)
