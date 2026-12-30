"""Tests for the AI campus screening cost tool (bottom up and reference class)."""

from __future__ import annotations

import csv
import math
from dataclasses import replace

import pytest

from digitalmodel.power.datacenter import campus_cost as cc


def test_central_case_matches_hand_calculation():
    est = cc.bottom_up(cc.SCENARIOS["central"], it_mw=1000)
    assert est.facility_mm == pytest.approx(15_000)
    assert est.it_mm == pytest.approx(30_000)
    assert est.total_mm == pytest.approx(45_000)
    assert est.peak_draw_mw == pytest.approx(1200)


def test_low_and_high_cases():
    low = cc.bottom_up(cc.SCENARIOS["low"], 1000)
    high = cc.bottom_up(cc.SCENARIOS["high"], 1000)
    assert low.total_mm == pytest.approx(30_000)
    assert high.base_mm == pytest.approx(63_300)
    # 1,300 MW x 3.3 = 4,290; 13 % of 23,300 = 3,029; 63,300 + 7,319 = 70,619
    assert high.gas_plant_mm == pytest.approx(4_290)
    assert high.delay_mm == pytest.approx(3_029)
    assert high.total_mm == pytest.approx(70_619)


def test_cost_scales_linearly_with_it_load():
    a = cc.bottom_up(cc.SCENARIOS["central"], 500)
    b = cc.bottom_up(cc.SCENARIOS["central"], 1000)
    assert b.base_mm == pytest.approx(2 * a.base_mm)


def test_tornado_orders_by_swing_and_holds_others_central():
    rows = cc.tornado(cc.SCENARIOS["central"], 1000)
    names = [r["input"] for r in rows]
    assert names == [
        "IT equipment",
        "Facility",
        "Own gas plant",
        "One-year slip on the facility",
    ]
    got = {r["input"]: (r["low_mm"], r["high_mm"]) for r in rows}
    assert got["IT equipment"] == pytest.approx((35_000, 55_000))
    assert got["Facility"] == pytest.approx((40_000, 53_300))
    assert got["Own gas plant"] == pytest.approx((45_000, 49_290))
    assert got["One-year slip on the facility"] == pytest.approx((45_900, 46_950))
    assert all(r["central_mm"] == pytest.approx(45_000) for r in rows)


def test_energy_table():
    assert cc.annual_energy_twh(1000, 1.2, 0.8) == pytest.approx(8.4096)
    assert cc.annual_energy_twh(1000, 1.15, 0.5) == pytest.approx(5.037)
    assert cc.annual_energy_twh(1000, 1.5, 0.8) == pytest.approx(10.512)
    with pytest.raises(ValueError):
        cc.annual_energy_twh(1000, 1.2, 0)


def test_gas_plant_size_rounds_up():
    assert cc.gas_plant_mw(1000, 1.2, 0.08) == 1300
    assert cc.gas_plant_mw(1000, 1.2, 0.0) == 1200  # exact multiple stays
    with pytest.raises(ValueError):
        cc.gas_plant_mw(1000, 0.9, 0.1)


@pytest.mark.parametrize(
    "change",
    [
        {"pue": 0.9},
        {"facility_rate_mm_per_mw": -1.0},
        {"it_rate_mm_per_mw": math.nan},
        {"slip_years": -1.0},
    ],
)
def test_inputs_rejected(change):
    with pytest.raises(ValueError):
        replace(cc.SCENARIOS["central"], **change)


def test_bottom_up_rejects_non_positive_load():
    with pytest.raises(ValueError):
        cc.bottom_up(cc.SCENARIOS["central"], 0)


def _row(rid, capex="", mw="", currency="USD", basis="unspecified", kind="campus", inc=""):
    return {
        "CAMPUS_ID": rid,
        "RECORD_TYPE": kind,
        "ANNOUNCED_CAPEX_MM": capex,
        "CAPEX_CURRENCY": currency if capex else "",
        "PLANNED_CAPACITY_MW": mw,
        "CAPACITY_BASIS": basis if mw else "",
        "CAPEX_INCLUDES_IT": inc,
    }


ROWS = [
    _row("a", "10000", "1000"),
    _row("b", "15000", "1000", basis="IT"),
    _row("c", "25000", "1400"),
    _row("d", "20000", "1000", basis="facility"),
    _row("chips", "31600", "833", basis="IT", inc="true"),
    _row("eur", "8500", "1200", currency="EUR"),
    _row("nocap", "20000"),
    _row("nocost", "", "1000"),
    _row("prog", "50000", "1000", kind="programme"),
]


def test_reference_class_filters_and_explains():
    rc = cc.reference_class(ROWS)
    assert rc.ids == ["a", "b", "c", "d"]
    assert rc.cost_per_mw_mm == pytest.approx([10.0, 15.0, 25000 / 1400, 20.0])
    assert rc.excluded == {
        "chips": "stated investment includes IT equipment",
        "eur": "investment in EUR",
        "nocap": "no stated capacity",
        "nocost": "no stated investment",
        "prog": "programme, not one campus",
    }


def test_reference_class_caller_exclusion_keeps_reason():
    rc = cc.reference_class(ROWS, exclude={"a": "power plant only"})
    assert "a" not in rc.ids and rc.excluded["a"] == "power plant only"


def test_reference_class_quantiles():
    rc = cc.reference_class(ROWS)
    # sorted: 10, 15, 17.857, 20
    assert rc.quantile(0.0) == pytest.approx(10.0)
    assert rc.quantile(1.0) == pytest.approx(20.0)
    assert rc.quantile(0.5) == pytest.approx((15 + 25000 / 1400) / 2)
    assert rc.quantile(0.25) == pytest.approx(13.75)
    s = rc.summary()
    assert s["n"] == 4 and s["median"] == pytest.approx(rc.quantile(0.5))


def test_reference_class_estimate():
    rc = cc.reference_class(ROWS)
    est = cc.reference_class_estimate(rc, 1000)
    assert est["central"]["total_mm"] == pytest.approx(rc.quantile(0.5) * 1000 + 30_000)
    assert est["low"]["it_mm"] == pytest.approx(20_000)
    with pytest.raises(ValueError):
        cc.reference_class_estimate(cc.reference_class(ROWS[:2]), 1000)


def test_cli_reads_a_campus_csv(tmp_path, capsys):
    path = tmp_path / "campuses.csv"
    with path.open("w", newline="") as handle:
        writer = csv.DictWriter(handle, fieldnames=list(ROWS[0]))
        writer.writeheader()
        writer.writerows(ROWS)
    assert cc.main(["--campuses", str(path), "--it-mw", "1000"]) == 0
    out = capsys.readouterr().out
    assert '"n": 4' in out and '"total_mm": 45000.0' in out


@pytest.mark.parametrize("investment,capacity", [
    ("-1000", "100"), ("0", "100"), ("inf", "100"), ("1000", "nan"),
])
def test_reference_class_excludes_invalid_cost_or_capacity(investment, capacity):
    rows = [
        dict(CAMPUS_ID=str(i), ANNOUNCED_CAPEX_MM=cost, PLANNED_CAPACITY_MW=mw,
             CAPEX_CURRENCY="USD", CAPACITY_BASIS="IT")
        for i, (cost, mw) in enumerate([
            (investment, capacity), ("1000", "100"), ("2000", "100"), ("3000", "100"),
        ])
    ]
    rc = cc.reference_class(rows)
    assert rc.n == 3
    assert cc.reference_class_estimate(rc, 100)["central"]["total_mm"] == (20 + 30) * 100
