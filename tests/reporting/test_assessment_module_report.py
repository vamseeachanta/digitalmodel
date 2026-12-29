# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand checks and delivery integrity of the asset_integrity/assessment module report (#7851).

Expected values are the hand calculations H1 to H8 of the report, section 5,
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
    # H7: UG-27(c)(1) with R = OD/2 - t, solve for t at 150 psi.
    assert l1["asme_viii"]["t_min_in"] == pytest.approx(3600.0 / 17060.0, rel=1e-12)
    assert l1["asme_viii"]["margin_in"] == pytest.approx(0.200 - 3600.0 / 17060.0, rel=1e-12)
    assert l1["asme_viii"]["verdict"] == "FAIL_LEVEL_1"
    # Inside radius R = Ro - t solved for t: P Ro / (S E + 0.4 P).
    assert l1["asme_viii_inside_radius_t_in"] == pytest.approx(3600.0 / 17060.0, rel=1e-12)
    # H8: missing or inconsistent inputs are refused, not defaulted.
    assert l1["refused"] == {"asme_viii_without_allowable": True, "se_not_above_0_6p": True,
                             "b31_8_without_smys": True, "factor_above_one": True}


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
        "t = 1000 × 12.75/(2 × 52 000 × 0.72) = 12 750/74 880 = 0.170 in",
        "t = 1800 × 10/(2 × 50 000 × 0.72) = 0.250 in",
        "t = 150 × 24/(20 000 × 0.85 + 0.4 × 150) = 3600/17 060 = 0.211 in",
    ):
        assert text in section, text


def test_vessel_pressure_screen_uses_inside_radius():
    from digitalmodel.asset_integrity.assessment.level1_screener import Level1Screener

    vessel = Level1Screener("ASME_VIII_DIV1", 48, 300, allowable_stress_psi=20000,
                            weld_joint_efficiency=0.85)
    result = vessel.evaluate(0.425)
    # UG-27(c)(1), solve t(17000 - 0.6P) = P(24 - t).
    assert result["t_min_in"] == pytest.approx(7200 / 17120)
    assert result["verdict"] == "ACCEPT"


def test_arrest_depth_table_preserves_micrometres():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "Arrest depth</td><td>0.002333</td>" in page


def test_vessel_ug27_pressure_limit_includes_joint_efficiency():
    import numpy as np
    from digitalmodel.asset_integrity.assessment.level1_screener import Level1Screener

    # UG-27(c)(1) pressure limit. Both materials give SE = 15000 psi.
    for stress, efficiency in [(15000, 1), (20000, 0.75)]:
        def vessel(pressure):
            return Level1Screener("ASME_VIII_DIV1", np.int32(6), pressure,
                                  allowable_stress_psi=stress, weld_joint_efficiency=efficiency)

        limit = np.int32(5775)  # 0.385 * 15000
        assert vessel(limit).t_min() == pytest.approx(17325 / 17310)
        rounded = np.nextafter(float(limit), math.inf)
        assert vessel(rounded).t_min() == pytest.approx(17325 / 17310, rel=1e-12)
        with pytest.raises(ValueError, match="UG-27"):
            vessel(9000).evaluate(1.46)
        with pytest.raises(ValueError, match="UG-27"):
            vessel(limit * (1 + 1e-8)).t_min()


def test_vessel_ug27_accepts_decimal_pressure_at_limit():
    from digitalmodel.asset_integrity.assessment.level1_screener import Level1Screener

    # UG-27(c)(1) [P]. 0.385 × 10400 × 0.70 = 2802.8 psi in decimal.
    # At equality, divide numerator and denominator by SE to check the wall.
    vessel = Level1Screener("ASME_VIII_DIV1", 48, 2802.8, allowable_stress_psi=10400,
                            weld_joint_efficiency=0.70)
    assert vessel.t_min() == pytest.approx(0.385 * 24 / (1 + 0.4 * 0.385), rel=1e-12)


def test_vessel_rejects_nonphysical_scalars():
    import numpy as np
    from digitalmodel.asset_integrity.assessment.level1_screener import Level1Screener

    params = dict(nominal_od_in=6, design_pressure_psi=300, allowable_stress_psi=15000,
                  weld_joint_efficiency=1, b31_design_factor=1, smys_psi=52000)
    for bad in (np.timedelta64(1, "ns"), np.datetime64("2026-01-01"), np.ma.masked,
                True, np.bool_(False), np.nan, 1j, "invalid"):
        for key in params:
            with pytest.raises(ValueError, match=key):
                Level1Screener("ASME_VIII_DIV1", **{**params, key: bad})
        with pytest.raises(ValueError, match="tmm_in"):
            Level1Screener("ASME_VIII_DIV1", **params).evaluate(bad)
