# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand checks and delivery integrity of the added_resistance module report (#7868).

Expected values are the hand calculations H1 to H4 of the report, section 5,
never builder output.
"""
import copy
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_added_resistance_module_report.py"
REPORT = ROOT / "docs/reports/modules/added_resistance"
EXACT = {"rel": 1e-12, "abs": 0}
RHO, G, LPP, B, LBWL = 1025.0, 9.81, 100.0, 16.0, 20.0
HS, TP, W_MIN, W_MAX = 1.5, 8.0, 0.4, 3.0


def builder():
    spec = importlib.util.spec_from_file_location("added_resistance_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def stawave_c():
    return RHO * G * B * math.sqrt(B / LBWL) / 16


def assert_hand_values(data):
    c = stawave_c()
    # H1: ITTC G-1, R = C*Hs^2 inside every gate.
    assert data["stawave_coefficient_n_m2"] == pytest.approx(c, **EXACT)
    assert data["stawave_resistance_n"] == pytest.approx(c * HS**2, **EXACT)
    assert data["stawave_status"] == "EVALUATED"
    assert data["gate_heading_60_status"] == "NOT_EVALUATED"
    assert data["gate_heading_60_resistance_n"] is None
    assert data["gate_hs_limit_m"] == pytest.approx(2.25 * math.sqrt(LPP / 100), **EXACT)
    assert data["gate_hs_2p3_status"] == "NOT_EVALUATED"
    # H2: equivalent regular response K = 8C and its transfer.
    assert data["equivalent_k_n_m2"] == pytest.approx(8 * c, **EXACT)
    assert data["equivalent_transfer"] == pytest.approx(8 * c / (RHO * G * B**2 / LPP), **EXACT)
    # H3: the spectral mean of the constant response returns G-1.
    assert data["pm_variance_m2"] == pytest.approx(HS**2 / 16, rel=1e-12)
    wp = 2 * math.pi / TP
    omitted = math.exp(-1.25 * (wp / W_MIN) ** 4) + 1 - math.exp(-1.25 * (wp / W_MAX) ** 4)
    assert data["pm_omitted_fraction"] == pytest.approx(omitted, rel=1e-12)
    assert data["spectral_mean_n"] == pytest.approx(c * HS**2, rel=1e-12)
    # H4: added shaft power and constant-power speed loss.
    ra = c * HS**2
    assert data["added_shaft_power_w"] == pytest.approx(ra * 6.0 / 0.7, **EXACT)
    root = (-(ra - 100e3) + math.sqrt((ra - 100e3) ** 2 + 4 * 50e3 * 1.2e6)) / (2 * 50e3)
    assert data["speed_loss_status"] == "EVALUATED"
    assert data["reduced_speed_m_s"] == pytest.approx(root, abs=1e-9)
    assert data["speed_loss_m_s"] == pytest.approx(6.0 - root, abs=1e-9)
    # F1 (fixed in revision B): booleans are refused, not read as 1.
    assert "boolean" in data["f1_boolean_shaft_power_refusal"]
    assert "f1_boolean_shaft_power_w" not in data


def test_public_functions_match_hand_values(tmp_path):
    assert_hand_values(builder().calculate(tmp_path / "calc"))


def test_delivered_results_match_hand_values():
    assert_hand_values(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_regenerated_wrong_value_fails_hand_checks(tmp_path, monkeypatch):
    module = builder()
    original = module.calculate

    def wrong(scratch):
        data = copy.deepcopy(original(scratch))
        data["stawave_resistance_n"] = 2.0 * data["stawave_resistance_n"]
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
    c = stawave_c()
    for text in (
        f"0.894427 = {c:.3f} N/m²",
        f"R = {c:.3f} × 1.5² = {c * HS**2:.3f} N",
        f"K = 8C = {8 * c:.3f} N/m²",
    ):
        assert text in section, text
