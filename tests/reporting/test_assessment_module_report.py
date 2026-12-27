# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand checks and delivery integrity of the asset_integrity/assessment module report (#7851).

Expected values are the hand calculations H1 to H12 of the report, section 5,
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
    # H5: B31.8 t = P D / (2 SMYS F E T) = 1000 x 12.75 / (2 x 52000 x 0.72).
    l1 = data["level1"]
    assert l1["b31_8"]["t_min_in"] == pytest.approx(12750.0 / 74880.0, rel=1e-12)
    assert l1["b31_8"]["margin_in"] == pytest.approx(0.250 - 12750.0 / 74880.0, rel=1e-12)
    assert l1["b31_8"]["verdict"] == "ACCEPT"
    # H6: B31.4 at equality, t = 1800 x 10 / (2 x 50000 x 0.72) = 0.25 in exactly.
    assert l1["b31_4_equal"]["t_min_in"] == pytest.approx(0.25, rel=1e-12)
    assert l1["b31_4_equal"]["margin_in"] == pytest.approx(0.0, abs=1e-15)
    assert l1["b31_4_equal"]["verdict"] == "ACCEPT"
    # H7: UG-27(c)(1) with R = OD/2: 150 x 24 / (20000 x 0.85 - 0.6 x 150).
    assert l1["asme_viii"]["t_min_in"] == pytest.approx(3600.0 / 16910.0, rel=1e-12)
    assert l1["asme_viii"]["margin_in"] == pytest.approx(0.200 - 3600.0 / 16910.0, rel=1e-12)
    assert l1["asme_viii"]["verdict"] == "FAIL_LEVEL_1"
    # Inside radius R = Ro - t solved for t: P Ro / (S E + 0.4 P).
    assert l1["asme_viii_inside_radius_t_in"] == pytest.approx(3600.0 / 17060.0, rel=1e-12)
    # H8: missing or inconsistent inputs are refused, not defaulted.
    assert l1["refused"] == {"asme_viii_without_allowable": True, "se_not_above_0_6p": True,
                             "b31_8_without_smys": True, "factor_above_one": True}

    # H9 and H10: an area average cannot clear a consumed ligament.
    cases = data["level2"]
    equal = cases["equal"]
    assert equal["t_am_in"] == pytest.approx((0.2 + 0.25) / 2, rel=1e-12)
    assert equal["t_mm_in"] == 0.2
    assert equal["rsf"] == equal["rsf_a"] == 0.9
    assert equal["rsf_minus_limit"] == 0
    assert equal["t_mm_in"] / 0.25 == pytest.approx(0.8)
    assert equal["verdict"] == "NOT_EVALUATED"
    assert "Part 4" in equal["not_evaluated"]["minimum_thickness"]
    consumed = cases["consumed"]
    assert consumed["t_am_in"] == pytest.approx(1.52 / 4 - 0.02, rel=1e-12)
    assert consumed["t_mm_in"] == 0
    assert consumed["rsf"] == 1
    assert consumed["verdict"] == "FAIL_LEVEL_2"

    # H11 and H12: independent form M Rt / (M - 1 + Rt) on the remote basis.
    t = 12750 / 74880
    for name, length, ratio, mean in [
        ("local", 2, 3 / 5, (34 * 0.5 + 0.62) / 36),
        ("long", 25, 47 / 50, 0.485),
    ]:
        case = cases[name]
        lam = 1.285 * length / math.sqrt(t * (12.75 - 2 * t))
        mt = math.sqrt(193 if name == "long" else 1 + 0.48 * lam**2)
        expected = mt * ratio / (mt - 1 + ratio)
        assert case["flaw_length_in"] == length
        assert case["lambda"] == pytest.approx(lam, rel=1e-12)
        assert case["folias_factor"] == pytest.approx(mt, rel=1e-12)
        assert case["t_am_in"] == pytest.approx(mean, rel=1e-12)
        assert case["t_mm_in"] == 0.5 * ratio
        assert case["rt"] == ratio
        assert case["t_c_in"] == 0.5
        assert case["t_c_basis"] == "t_rd - FCA"
        assert case["rsf_by_t_c_basis"]["t_min"] == 1
        assert case["rsf_by_t_c_basis"]["t_rd - FCA"] == case["rsf"]
        assert case["rsf"] == pytest.approx(expected, rel=1e-12)
        assert case["rsf_minus_limit"] == pytest.approx(expected - 0.9, rel=1e-12)
        assert case["rsf_a"] == 0.9
        assert "circumferential_extent" in case["not_evaluated"]

    # Public synthetic ffs-metal-loss result in PR #5453, section 1 (rounded).
    assert cases["local"]["rsf"] == pytest.approx(0.803, abs=0.0005)
    assert cases["local"]["projection_in"] == [0, 0.3]
    assert cases["local"]["flags"] == []
    assert cases["local"]["verdict"] == "FAIL_LEVEL_2"
    assert cases["long"]["projection_in"] is None
    assert cases["long"]["flags"] == ["API579_FOLIAS_LAMBDA_GT_20"]
    assert cases["long"]["verdict"] == "NOT_EVALUATED"


def test_public_functions_match_hand_values(tmp_path):
    assert_hand_values(builder().calculate(tmp_path / "calc"))


def test_delivered_results_match_hand_values():
    assert_hand_values(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


@pytest.mark.parametrize("fault", ["growth", "local", "long", "consumed", "equal"])
def test_regenerated_wrong_value_fails_hand_checks(tmp_path, monkeypatch, fault):
    module = builder()
    original = module.calculate

    def wrong(scratch):
        data = copy.deepcopy(original(scratch))
        if fault == "growth":
            data["base_cycles"] = 200000.0
        else:
            data["level2"][fault]["verdict"] = "ACCEPT"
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
        "t = 1000 × 12.75/(2 × 52 000 × 0.72) = 12 750/74 880 = 0.170 in",
        "t = 1800 × 10/(2 × 50 000 × 0.72) = 0.250 in",
        "t = 150 × 24/(20 000 × 0.85 − 0.6 × 150) = 3600/16 910 = 0.213 in",
        "3600/17 060 = 0.211 in",
        "RSF = 0.225/0.250 = 0.900 at the 0.900 limit",
        "0.200/0.250 = 0.800, below 0.900. NOT_EVALUATED.",
        "The consumed ligament governs. FAIL_LEVEL_2.",
        "= 0.803171, below 0.900 by 0.096829. FAIL_LEVEL_2.",
        "22.100119 &gt; 20",
        "no projection interval exists. NOT_EVALUATED.",
    ):
        assert text in section, text


def test_rendered_f2_ratio_matches_independent_value():
    # F2: UG-27(c)(1) with R = OD/2 against R = Ro - t, (3600/16910)/(3600/17060) - 1.
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    ratio = (17060.0 / 16910.0 - 1.0) * 100.0
    assert f"{ratio:.1f} %" == "0.9 %"
    assert "this gives 0.9 % more thickness than R = OD/2 − t" in page


def test_level2_source_cites_the_level2_clauses():
    # ASME FFS-1 (2021) contents: §4.4.2 and §5.4.2 are Level 1; §4.4.3 and §5.4.3 Level 2.
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    source = (ROOT / "src/digitalmodel/asset_integrity/assessment/level2_engine.py").read_text(
        encoding="utf-8")
    for text in (page, source):
        assert "§4.4.3 and Part 5 §5.4.3" in text
        assert "§4.4.2" not in text
