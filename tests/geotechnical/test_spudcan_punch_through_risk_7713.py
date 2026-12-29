"""Fs/Rp punch-through risk zones of Hossain, Menzies, Bhardwaj and Wong (2025) (#7713).

Source: Jack-up conference 2025, Paper 13, "Factor of safety for assessing
punch-through failure during installation and preloading of spudcan
foundations". Fs = Qmax / VLo and Rp = Qmin / VLo; Table 1 gives the four zones:

    1 High              Fs <= 1.00        and Rp <= 1.0
    2 Moderate to High  1.00 < Fs <= 1.35 and Rp <= 1.0
    3 Low to Moderate   1.35 < Fs <= 1.50 and Rp <= 1.0
    4 Low               Fs > 1.50 and/or Rp > 1.0

Table 2 lists Qmax, Qmin, VLo and the published Fs, Rp (two decimals) of 29
field case histories. Expected zones below are read from Table 1 by hand.
"""

import json

import pytest
import yaml

from digitalmodel.geotechnical.spudcan_punch_through_risk import (
    HOSSAIN_2025_TABLE_2,
    SOURCES_PATH,
    TOOL_NAME,
    punch_through_risk_zone,
)


def zone_of(fs, rp):
    if rp > 1.0 or fs > 1.5:
        return 4
    if fs <= 1.0:
        return 1
    return 2 if fs <= 1.35 else 3


@pytest.mark.parametrize(("q_max", "q_min", "v_lo", "zone", "risk"), [
    (75.0, 0.0, 100.0, 1, "High"),             # Fig. 5a point: Fs 0.75, Rp 0
    (100.0, 0.0, 100.0, 1, "High"),            # Fs = 1.00 boundary is zone 1
    (135.0, 100.0, 100.0, 2, "Moderate to High"),  # Fs 1.35, Rp 1.0: both upper bounds
    (150.0, 100.0, 100.0, 3, "Low to Moderate"),   # Fs 1.50, Rp 1.0
    (151.0, 50.0, 100.0, 4, "Low"),            # Fs > 1.50
    (120.0, 101.0, 100.0, 4, "Low"),           # Rp > 1.0 alone gives zone 4
])
def test_table_1_zones_and_boundaries(q_max, q_min, v_lo, zone, risk):
    out = punch_through_risk_zone(q_max_kn=q_max, q_min_kn=q_min, preload_kn=v_lo)
    assert out["zone"] == zone
    assert out["risk"] == risk
    assert out["fs"] == pytest.approx(q_max / v_lo, rel=1e-15)
    assert out["rp"] == pytest.approx(q_min / v_lo, rel=1e-15)
    assert out["strong_over_weak"] is True


@pytest.mark.parametrize("peak, preload, fs, zone", [
    (75000.3, 50000.2, 1.50, 3),
    (65540.07, 48548.2, 1.35, 2),
])
def test_decimal_loads_at_inclusive_zone_limits(peak, preload, fs, zone):
    out = punch_through_risk_zone(q_max_kn=peak, q_min_kn=preload, preload_kn=preload)
    assert (out["zone"], out["fs"], out["rp"]) == (zone, fs, 1.0)


def test_decimal_loads_at_warning_limits():
    out = punch_through_risk_zone(q_max_kn=20000.12, q_min_kn=10000.06, preload_kn=50000.3)
    assert out["notes"] == []
    assert (out["fs"], out["rp"]) == (0.4, 0.2)


def test_weak_layer_stronger_than_strong_layer_is_outside_the_chart():
    # Fig. 5h: Fs 1.00, Rp 1.2 violates strong over weak; the paper excludes it.
    out = punch_through_risk_zone(q_max_kn=100.0, q_min_kn=120.0, preload_kn=100.0)
    assert out["strong_over_weak"] is False
    assert out["zone"] is None
    assert out["risk"] == "not established"


def test_published_notes_on_low_fs_and_low_rp():
    out = punch_through_risk_zone(q_max_kn=30.0, q_min_kn=15.0, preload_kn=100.0)
    assert out["zone"] == 1
    text = " ".join(out["notes"])
    assert "0.4" in text and "0.2" in text


@pytest.mark.parametrize("name", sorted(HOSSAIN_2025_TABLE_2))
def test_table_2_case_histories_reproduce_published_fs_and_rp(name):
    case = HOSSAIN_2025_TABLE_2[name]
    out = punch_through_risk_zone(q_max_kn=case["q_max_mn"] * 1000.0,
                                  q_min_kn=case["q_min_mn"] * 1000.0,
                                  preload_kn=case["preload_mn"] * 1000.0)
    # Published to two decimals: within half a unit of the last digit.
    assert out["fs"] == pytest.approx(case["fs_published"], abs=0.005 + 1e-9)
    assert out["rp"] == pytest.approx(case["rp_published"], abs=0.005 + 1e-9)
    assert out["zone"] == zone_of(case["fs_published"], case["rp_published"])


def test_table_2_has_29_rows_and_spot_values():
    assert len(HOSSAIN_2025_TABLE_2) == 29
    assert HOSSAIN_2025_TABLE_2["case_history_6"]["q_max_mn"] == 120
    assert HOSSAIN_2025_TABLE_2["case_history_29"]["rp_published"] == 0.24
    zones = [zone_of(c["fs_published"], c["rp_published"])
             for c in HOSSAIN_2025_TABLE_2.values()]
    assert {z: zones.count(z) for z in (1, 2, 3, 4)} == {1: 18, 2: 3, 3: 0, 4: 8}


@pytest.mark.parametrize("bad", [
    {"q_max_kn": 0.0, "q_min_kn": 1.0, "preload_kn": 1.0},
    {"q_max_kn": 1.0, "q_min_kn": -1.0, "preload_kn": 1.0},
    {"q_max_kn": 1.0, "q_min_kn": 1.0, "preload_kn": 0.0},
    {"q_max_kn": float("nan"), "q_min_kn": 1.0, "preload_kn": 1.0},
    {"q_max_kn": True, "q_min_kn": 1.0, "preload_kn": 1.0},
])
def test_refuses_bad_inputs(bad):
    with pytest.raises(ValueError):
        punch_through_risk_zone(**bad)


def test_result_is_plain_json_with_source_and_status():
    out = punch_through_risk_zone(q_max_kn=60000.0, q_min_kn=48000.0, preload_kn=56000.0)
    json.dumps(out, allow_nan=False)
    assert out["tool"] == TOOL_NAME
    assert "Table 1" in out["source"]
    assert "not accepted" in out["status"]
    citations = yaml.safe_load(SOURCES_PATH.read_text())["citations"]
    assert "hossain-2025-punch-through-fs-rp" in citations
