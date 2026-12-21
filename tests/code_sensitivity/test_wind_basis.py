"""Steady wind adapter preserves the sourced calculations and exclusions."""
import pytest

from digitalmodel.code_sensitivity import code_sensitivity


def test_wind_force_spread_and_scope():
    result = code_sensitivity("wind_basis", {"speed_m_s": 60*0.514444, "period_s": 30},
                              "OCIMF MEG4 (2018)")
    rows = {r["code"]: r for r in result["codes"]}
    assert rows["OCIMF MEG4 (2018)"]["value"] == pytest.approx(0.5*1.225*(60*0.514444)**2)
    assert rows["API RP 2SK (2005) Method 1"]["value"] == pytest.approx(550.9, abs=0.05)
    assert all(r["verdict"] is None for r in rows.values())
    assert all(r["basis"] for r in rows.values())
    assert not result["verdict_changes"]
    assert any("Method 2" in r["code"] for r in result["not_comparable"])
    assert result["lowest"]["value"] == pytest.approx(504.8, abs=0.05)


def test_area_and_coefficient_scale_every_code():
    inputs = {"speed_m_s": 30, "period_s": 600}
    one = code_sensitivity("wind_basis", inputs, "OCIMF MEG4 (2018)")
    six = code_sensitivity("wind_basis", {**inputs, "area_m2": 3, "cf": 2}, "OCIMF MEG4 (2018)")
    for a, b in zip(one["codes"], six["codes"], strict=True):
        assert b["value"] == pytest.approx(6*a["value"])
