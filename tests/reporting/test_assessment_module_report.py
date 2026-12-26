# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand checks and delivery integrity of the asset_integrity/assessment module report (#7851).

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
SCRIPT = ROOT / "scripts/reports/build_assessment_module_report.py"
REPORT = ROOT / "docs/reports/modules/assessment"
C = 1e-11


def builder():
    spec = importlib.util.spec_from_file_location("assessment_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def linear_segment(da, k0, k1, m):
    """Closed-form integral of da/(C K^m) for K linear in a."""
    s = (k1 - k0) / da
    if k0 == k1:
        return da / (C * k0**m)
    if m == 1:
        return math.log(k1 / k0) / (C * s)
    return (k1 ** (1 - m) - k0 ** (1 - m)) / (C * s * (1 - m))


def assert_hand_values(data):
    # H1: rising then constant DeltaK, m = 3.
    assert data["base_cycles"] == pytest.approx(150000.0 + 62500.0, rel=1e-12)
    assert data["base_cycles"] == pytest.approx(
        linear_segment(0.004, 10.0, 20.0, 3) + linear_segment(0.005, 20.0, 20.0, 3), rel=1e-12)
    assert data["base_status"] == "FINITE"
    assert data["base_minimum_threshold_ratio"] == pytest.approx(5.0, rel=1e-12)
    # H2: a DeltaK multiplier of 2 divides life by 2^m.
    assert data["doubled_cycles"] == pytest.approx(212500.0 / 8, rel=1e-12)
    # H3: m = 1 logarithmic limit.
    assert data["m1_cycles"] == pytest.approx(math.log(2) / (C * 2500) + 0.005 / (C * 20), rel=1e-12)
    # H4: arrest where the falling DeltaK reaches the threshold.
    assert data["arrest_status"] == "ARRESTED"
    assert data["arrest_a_m"] == pytest.approx(0.001 + 0.002 * 2 / 3, rel=1e-12)
    assert data["arrest_cycles_to_arrest"] == pytest.approx(
        linear_segment(0.002 * 2 / 3, 4.0, 2.0, 3), rel=1e-12)
    assert data["arrest_cycles"] is None
    assert data["interpolated_k_at_3mm"] == pytest.approx(15.0, rel=1e-12)
    assert data["extrapolation_refused"] is True


def test_public_functions_match_hand_values(tmp_path):
    assert_hand_values(builder().calculate(tmp_path / "calc"))


def test_delivered_results_match_hand_values():
    assert_hand_values(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_regenerated_wrong_value_fails_hand_checks(tmp_path, monkeypatch):
    module = builder()
    original = module.calculate

    def wrong(scratch):
        data = copy.deepcopy(original(scratch))
        data["base_cycles"] = 200000.0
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
        "= 150 000 cycles",
        "= 62 500 cycles",
        "N = 212 500 cycles",
        "212 500/2³ = 26 562.5 cycles",
        "a = 0.001 + 0.002 × (4 − 2)/(4 − 1) = 0.002333 m",
    ):
        assert text in section, text
