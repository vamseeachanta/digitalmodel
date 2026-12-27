"""Zheng et al. (2016) stiff-over-soft clay peak and its depth (#7713).

The fits are restated with L/D = 0 in Lee et al. (2022),
Ocean Engineering 266, 112657, accepted manuscript, Equations 2 and 3; and
J. Mar. Sci. Eng. 2025, 13, 1344, Equations 2 and 3:

    q_peak / s_ub = 6.35 + 5 [(s_ub/s_ut)^-1 (t/D)^0.75 (1 + kD/s_ub)^0.5]^0.77
    d_peak / D    = min(t/D, 1.3 (s_ub/s_ut)^1.5 (t/D) (1 + kD/s_ub)^0.5)  (Zheng Eq. 4)

Expected values below are hand arithmetic of those two lines, written here
without importing the code under test.
"""

import json
import math

import pytest

from digitalmodel.geotechnical.spudcan_zheng_2016 import (
    CALIBRATION_RANGE,
    TOOL_NAME,
    zheng_2016_normalised,
    zheng_2016_peak_screen,
)
from digitalmodel.geotechnical.spudcan_zheng_2016_cases import (
    HOSSAIN_RANDOLPH_2010A,
    LEE_2022_TABLE_2,
    SOURCES_PATH,
    compare_cases,
)


def hand(ratio, t_d, kd_s):
    x = (1.0 / ratio) * t_d ** 0.75 * (1.0 + kd_s) ** 0.5
    return 6.35 + 5.0 * x ** 0.77, min(t_d, 1.3 * ratio ** 1.5 * t_d * (1.0 + kd_s) ** 0.5)


def test_normalised_peak_matches_hand_arithmetic():
    # s_ub/s_ut = 0.25, t/D = 0.25, k = 0: 4 * 0.25**0.75 = 1.41421; ** 0.77 = 1.30589
    q, d = zheng_2016_normalised(strength_ratio=0.25, thickness_ratio=0.25, gradient_ratio=0.0)
    assert q == pytest.approx(12.879299, rel=1e-6)
    assert d == pytest.approx(0.040625, rel=1e-12)


def test_normalised_with_gradient_matches_hand_arithmetic():
    q, d = zheng_2016_normalised(strength_ratio=0.25, thickness_ratio=1.0, gradient_ratio=3.0)
    eq, ed = hand(0.25, 1.0, 3.0)
    assert q == pytest.approx(eq, rel=1e-12)
    assert d == pytest.approx(ed, rel=1e-12)
    assert q == pytest.approx(31.1441, rel=1e-4)


def test_dimensional_screen_lee_t1_inputs():
    # Lee et al. (2022) Table 2, test T1: D = 12 m, t/D = 1, s_ut = 36, s_ubs = 14 kPa, k = 0.
    out = zheng_2016_peak_screen(diameter_m=12.0, crust_thickness_m=12.0, su_crust_kpa=36.0,
                                 su_soft_kpa=14.0)
    eq, ed = hand(14.0 / 36.0, 1.0, 0.0)
    assert out["tool"] == TOOL_NAME
    assert out["q_peak_over_su_soft"] == pytest.approx(eq, rel=1e-12)
    assert out["q_peak_kpa"] == pytest.approx(14.0 * eq, rel=1e-12)
    assert out["d_peak_m"] == pytest.approx(12.0 * ed, rel=1e-12)
    assert out["peak_in_crust"] is True
    assert out["within_calibration"] is True
    assert out["lower_bound"]["status"] == "not applied: q_u0_kpa not supplied"
    json.dumps(out, allow_nan=False)


def test_lower_bound_governs_when_supplied_and_higher():
    out = zheng_2016_peak_screen(diameter_m=12.0, crust_thickness_m=12.0, su_crust_kpa=36.0,
                                 su_soft_kpa=14.0, q_u0_kpa=400.0)
    assert out["q_peak_kpa"] == 400.0
    assert out["q_peak_over_su_soft"] == pytest.approx(400 / 14)
    assert out["lower_bound"]["status"] == "governs"


def test_outside_calibration_warns():
    out = zheng_2016_peak_screen(diameter_m=10.0, crust_thickness_m=1.0, su_crust_kpa=120.0,
                                 su_soft_kpa=10.0)
    assert out["within_calibration"] is False
    assert any("s_ub/s_ut" in w for w in out["warnings"])
    assert any("t/D" in w for w in out["warnings"])
    assert CALIBRATION_RANGE["strength_ratio"] == (0.25, 0.8)


@pytest.mark.parametrize("kwargs", [
    {"su_soft_kpa": 40.0},  # soft not weaker than crust
    {"diameter_m": 0.0},
    {"soft_gradient_kpa_m": -1.0},
    {"su_crust_kpa": float("nan")},
    {"crust_thickness_m": True},
])
def test_rejects_bad_inputs(kwargs):
    base = {"diameter_m": 12.0, "crust_thickness_m": 12.0, "su_crust_kpa": 36.0,
            "su_soft_kpa": 14.0}
    base.update(kwargs)
    with pytest.raises(ValueError):
        zheng_2016_peak_screen(**base)


def test_cases_are_transcribed():
    assert len(HOSSAIN_RANDOLPH_2010A) == 16
    assert len(LEE_2022_TABLE_2) == 6
    t5 = HOSSAIN_RANDOLPH_2010A["E2UU-II-T5"]
    assert (t5["thickness_ratio"], t5["strength_ratio"], t5["gradient_ratio"],
            t5["d_peak_over_d"], t5["q_peak_over_su_soft"]) == (0.75, 0.287, 0.0, 0.07, 16.23)
    t6 = LEE_2022_TABLE_2["T6"]
    assert (t6["thickness_ratio"], t6["strength_ratio"], t6["q_peak_over_su_soft"]) == (1.5, 0.26, 25.38)
    assert SOURCES_PATH.is_file()
    text = SOURCES_PATH.read_text()
    assert "lee-2022-mitigation-stiff-over-soft" in text
    assert "jmse-2025-13-1344" in text


def test_comparison_reports_ratios_without_forcing_agreement():
    rows = compare_cases()
    assert len(rows) == 22
    e2 = next(r for r in rows if r["case"] == "E2UU-II-T5")
    eq, ed = hand(0.287, 0.75, 0.0)
    assert e2["predicted_q_peak_over_su_soft"] == pytest.approx(eq, rel=1e-12)
    assert e2["q_ratio_predicted_to_measured"] == pytest.approx(eq / 16.23, rel=1e-12)
    assert e2["d_ratio_predicted_to_measured"] == pytest.approx(ed / 0.07, rel=1e-12)
    assert e2["sample"] == "in Zheng et al. (2016) calibration data"
    t1 = next(r for r in rows if r["case"] == "T1")
    assert t1["sample"] == "not in Zheng et al. (2016) calibration data (tests reported 2022)"
    assert all(r["comparison_class"] == "empirical fit vs centrifuge test (not a validation)"
               for r in rows)
    assert all(math.isfinite(r["q_ratio_predicted_to_measured"]) for r in rows)


def test_new_citations_carry_provenance():
    yaml = pytest.importorskip("yaml")
    citations = yaml.safe_load(SOURCES_PATH.read_text())["citations"]
    for cid, doi in (("lee-2022-mitigation-stiff-over-soft", "10.1016/j.oceaneng.2022.112657"),
                     ("jmse-2025-13-1344", "10.3390/jmse13071344")):
        entry = citations[cid]
        assert entry["doi"] == doi
        assert len(entry["sha256"]) == 64 and int(entry["sha256"], 16) >= 0
        assert entry["retrieved"] == "2026-12-25"
        assert entry["url"].startswith("https://")


def test_peak_depth_capped_at_interface():
    # Zheng (2016) Eq. 4. The unconstrained prediction is 5.970631 m.
    out = zheng_2016_peak_screen(diameter_m=10, crust_thickness_m=5,
                                 su_crust_kpa=40, su_soft_kpa=30, soft_gradient_kpa_m=3)
    assert out["d_peak_m"] == 5
    assert out["d_peak_over_d"] == 0.5
    assert out["peak_in_crust"] is False


def test_original_calibration_thicknesses():
    # Zheng (2016) Table 1, 3 m spudcans in 1.5, 4.5, 6 and 7.5 m crusts.
    rows = {r["case"]: r for r in compare_cases() if r["case"] in HOSSAIN_RANDOLPH_2010A}
    for name, depth in [("E2UU-I-T3", 1.5), ("E2UU-II-T6", 4.5), ("E2UNU-II-T6", 4.5),
                        ("E2UU-III-T9", 6), ("E2UU-IV-T12", 7.5)]:
        assert rows[name]["thickness_ratio"] == depth / 3
        assert "Zheng" in rows[name]["locator"]
    ratios = [r["q_ratio_predicted_to_measured"] for r in rows.values()]
    assert sum(ratios) / len(ratios) == pytest.approx(1.049327, abs=1e-6)


def test_lee_t1_net_load_and_datum():
    out = zheng_2016_peak_screen(diameter_m=12, crust_thickness_m=12,
                                 su_crust_kpa=36, su_soft_kpa=14)
    assert out["peak_load_kn"] == pytest.approx(26437.026, abs=0.001)
    assert out["method"]["pressure_basis"] == "net"
    assert out["method"]["load_basis"] == "net"
    assert out["method"]["depth_datum"] == "mudline to lowest point of largest cross-section"
    assert not any("datum" in s or "net or gross" in s for s in out["not_established"])
