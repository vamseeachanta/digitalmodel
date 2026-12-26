"""DTMB 5415 screen. Hand checks in docs/examples/dtmb5415-tank.md."""

import json
import math

import pytest

from digitalmodel.naval_architecture import dtmb5415_particulars as dp
from digitalmodel.naval_architecture.dtmb5415_tank_comparison import (
    dtmb5415_tank_comparison,
)


def test_insean_series_and_limit():
    result = dtmb5415_tank_comparison(cstern=0)
    json.dumps(result, allow_nan=False)
    assert result["status"] == "provisional"
    assert "assumed" in " ".join(result["assumptions"])
    assert "not established" in result["primary_readback"]
    assert result["lcb_percent_lwl_forward"] == pytest.approx(-0.513692)
    assert result["form_factor_1_plus_k1"] == pytest.approx(1.105578)
    points = result["points"]
    # olivieri_ct.csv lines 11, 24, 29, 33, 35-36, 42, 52-54.
    assert [p["froude_lpp"] for p in points] == [
        0.1,
        0.2,
        0.25,
        0.28,
        0.3,
        0.35,
        0.4,
        0.41,
    ]
    assert [p["ct_efd"] for p in points] == pytest.approx(
        [0.00402, 0.00395, 0.00407, 0.00423, 0.00444, 0.00484, 0.006335, 0.00667]
    )
    assert [p["runs"] for p in points] == [1, 1, 1, 1, 2, 1, 2, 1]
    assert [p["percent_difference"] for p in points[:-1]] == pytest.approx(
        [1.330956, -6.159505, -1.831512, 3.471220, -1.692220, -3.073888, -4.195887],
        abs=1e-6,
    )
    high = points[-1]
    assert high["froude_lwl"] > 0.4
    assert high["status"] == "not evaluated"
    assert "0.4" in high["reason"]
    assert high["ct_holtrop"] is high["percent_difference"] is None


def test_low_speed_includes_transom():
    point = dtmb5415_tank_comparison(cstern=0)["points"][0]
    assert point["ct_transom"] == pytest.approx(0.00014812644)
    assert point["ct_holtrop"] == pytest.approx(0.00407350443)


@pytest.mark.parametrize(
    "stern, difference", [(-10, 1.154568), (0, 3.471220), (10, 5.787871)]
)
def test_design_point(stern, difference):
    result = dtmb5415_tank_comparison(cstern=stern)
    point = result["points"][3]
    assert point["froude_lpp"] == 0.28
    assert point["speed_m_s"] == pytest.approx(2.09690337)
    assert point["cf_ittc57"] == pytest.approx(0.00291074831)
    assert point["ct_viscous"] == pytest.approx(0.00326647863 * (1 + 0.003 * stern))
    assert point["ct_wave"] == pytest.approx(0.00111035395)
    assert point["ct_transom"] == 0
    assert point["ct_holtrop"] == pytest.approx(
        0.00437683258 + 0.00326647863 * 0.003 * stern
    )
    assert point["percent_difference"] == pytest.approx(difference, abs=1e-6)


@pytest.mark.parametrize(
    "value", [None, True, False, "0", math.nan, math.inf, -math.inf, -10.01, 11]
)
def test_invalid_stern(value):
    with pytest.raises(ValueError, match="cstern"):
        dtmb5415_tank_comparison(cstern=value)


@pytest.mark.parametrize(
    "field, value",
    [
        ("ct", None),
        ("ct", 0),
        ("ct", math.nan),
        ("ct", True),
        ("ct", "0.00423"),
        ("cf", 0.0035),
        ("reynolds", -1),
        ("froude", 0.5),
        ("line", 99),
    ],
)
def test_invalid_run_cannot_drop_out_of_comparison(monkeypatch, field, value):
    sources, runs = dp.tank_records()
    runs[-1][field] = value  # even the speed outside the regression must be checked
    monkeypatch.setattr(dp, "tank_records", lambda: (sources, runs))
    with pytest.raises((TypeError, ValueError)):
        dtmb5415_tank_comparison(cstern=0)


def test_source_provenance_and_repeats():
    sources, runs = dp.tank_records()
    assert all(s["retrieved"] and s["locator"] for s in sources.values())
    assert sources["tank"]["sha256"] == (
        "b3cbe628dce2bf2c928355a8c00f8063fb45415677f6a7d269c2afaec40db307"
    )
    assert [row["ct"] for row in runs if row["froude"] == 0.3] == [0.00445, 0.00443]
    assert [row["ct"] for row in runs if row["froude"] == 0.4] == [0.00635, 0.00632]
