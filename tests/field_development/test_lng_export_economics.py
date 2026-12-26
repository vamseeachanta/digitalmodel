"""Tests for the LNG export economics layer: operating cost, cargo value, shipping and payback."""

from __future__ import annotations

import json
import math
from pathlib import Path

import pytest

from digitalmodel.economics import lng_export_economics as ee
from digitalmodel.field_development.lng_train_energy import Cited

DATA = Path(__file__).parent / "data"


def s(v):
    return Cited(v, "synthetic")


def test_annual_output_and_cargo_energy():
    assert ee.annual_output_mmbtu(capacity_mtpa=s(10), mmbtu_per_tonne=s(52), utilisation=s(1.0)) == pytest.approx(520e6)
    # 100,000 m3 x 0.5 fill x 500 kg/m3 = 25,000 t x 50 MMBtu/t
    assert ee.cargo_mmbtu(cargo_m3=s(100_000), fill=s(0.5), lng_density_kg_m3=s(500), mmbtu_per_tonne=s(50)) == pytest.approx(1.25e6)
    with pytest.raises(ValueError):
        ee.annual_output_mmbtu(capacity_mtpa=s(10), mmbtu_per_tonne=s(52), utilisation=s(2))


def test_operating_cost_components():
    o = ee.operating_cost(
        henry_hub_usd_per_mmbtu=s(4.0), fuel_share_of_feed=s(0.2),
        om_usd_per_mmbtu=s(0.6), annual_mmbtu=500e6,
    )
    assert o.fuel_usd_per_mmbtu == pytest.approx(0.2 / 0.8 * 4.0)
    assert o.fixed_usd_per_year == pytest.approx(3e8)
    assert o.fixed_usd_per_mmbtu == pytest.approx(0.6)
    assert o.total_usd_per_mmbtu == pytest.approx(1.6)
    with pytest.raises(ValueError):
        ee.operating_cost(henry_hub_usd_per_mmbtu=s(4), fuel_share_of_feed=s(1.5),
                          om_usd_per_mmbtu=s(0.6), annual_mmbtu=1e6)


def test_grid_power_adds_cost_per_mmbtu():
    o = ee.operating_cost(
        henry_hub_usd_per_mmbtu=s(4.0), fuel_share_of_feed=s(0.02), om_usd_per_mmbtu=s(0.6),
        annual_mmbtu=1e8, grid_power_usd_per_mwh=s(50), grid_kwh_per_tonne=s(300),
        mmbtu_per_tonne=s(50),
    )
    assert o.power_usd_per_mmbtu == pytest.approx(50 * 300 / 1e3 / 50)


def test_shipping_with_no_boil_off_is_charter_over_cargo():
    cost, delivered = ee.shipping_cost_per_mmbtu(
        loaded_mmbtu=3e6, charter_usd_per_day=s(100_000), one_way_days=s(15),
        boil_off_per_day=s(1e-12), port_and_canal_usd=0.0, fob_usd_per_mmbtu=5.0,
    )
    assert delivered == pytest.approx(3e6)
    assert cost == pytest.approx(100_000 * 30 / 3e6)


def test_boil_off_reduces_delivered_energy_and_adds_its_value():
    cost0, _ = ee.shipping_cost_per_mmbtu(loaded_mmbtu=3e6, charter_usd_per_day=s(1), one_way_days=s(10),
                                          boil_off_per_day=s(1e-12), port_and_canal_usd=0.0, fob_usd_per_mmbtu=6.0)
    cost1, delivered = ee.shipping_cost_per_mmbtu(loaded_mmbtu=3e6, charter_usd_per_day=s(1), one_way_days=s(10),
                                                  boil_off_per_day=s(0.001), port_and_canal_usd=0.0, fob_usd_per_mmbtu=6.0)
    lost = 3e6 * (1 - 0.999 ** 10)
    assert delivered == pytest.approx(3e6 - lost)
    assert cost1 > cost0
    # Hand value: lost = 3e6 * (1 - 0.999**10) = 29,865.36 MMBtu; delivered
    # = 2,970,134.64 MMBtu; cost = (1 USD/d * 2 * 10 d + 29,865.36 MMBtu * 6 USD/MMBtu)
    # / 2,970,134.64 = 0.0603381 USD/MMBtu. Without the boil-off value the
    # cost would be 20 / 2,970,134.64 = 6.73e-6, which still exceeds cost0.
    assert cost1 == pytest.approx(0.0603380580, rel=1e-9)


def test_cargo_economics_adds_up():
    r = ee.cargo_economics(
        route="test", loaded_mmbtu=3e6, henry_hub_usd_per_mmbtu=s(4.0), hh_multiplier=s(1.15),
        fixed_fee_usd_per_mmbtu=s(2.5), charter_usd_per_day=s(60_000), one_way_days=s(10),
        boil_off_per_day=s(1e-12), port_and_canal_usd=s(300_000),
        destination_price_usd_per_mmbtu=s(10.0),
    )
    assert r.fob_usd_per_mmbtu == pytest.approx(7.1)
    assert r.shipping_usd_per_mmbtu == pytest.approx((60_000 * 20 + 300_000) / 3e6)
    assert r.delivered_cost_usd_per_mmbtu == pytest.approx(7.1 + 0.5)
    assert r.margin_usd_per_mmbtu == pytest.approx(10 - 7.6)
    assert r.fob_value_usd == pytest.approx(7.1 * 3e6)


def test_payback_simple_and_discounted():
    assert ee.simple_payback_years(capex_usd=10, annual_cash_usd=0) == math.inf
    assert ee.discounted_payback_years(capex_usd=10, annual_cash_usd=1, rate=0.0) == pytest.approx(10)
    # annuity factor at 10% for 20 years is 8.514 < 10: never pays back within a 20-year horizon
    assert ee.discounted_payback_years(capex_usd=10, annual_cash_usd=1, rate=0.10, horizon=20) == math.inf
    # 3 years at 0%-like check: capex equals PV of first two years exactly
    pv2 = 1 / 1.05 + 1 / 1.05 ** 2
    assert ee.discounted_payback_years(capex_usd=pv2, annual_cash_usd=1, rate=0.05) == pytest.approx(2.0)
    p = ee.payback(capex_usd=s(12e9), contracted_mmbtu_per_year=500e6, fixed_fee_usd_per_mmbtu=s(2.5),
                   fixed_opex_usd_per_year=250e6, discount_rate=s(0.08))
    assert p.annual_cash_usd == pytest.approx(1e9)
    assert p.simple_years == pytest.approx(12.0)
    assert p.discounted_years > p.simple_years
    assert p.cumulative_cash_usd_bn[0] == pytest.approx(-12.0)
    assert p.cumulative_cash_usd_bn[12] == pytest.approx(0.0)


def test_cited_input_file_runs_and_every_input_is_cited():
    inputs = json.loads((DATA / "lng_export_inputs.json").read_text(encoding="utf-8"))

    def walk(node):
        if isinstance(node, dict) and "value" in node:
            assert str(node.get("source", "")).strip(), node
            return
        if isinstance(node, dict):
            for v in node.values():
                walk(v)
        elif isinstance(node, list):
            for v in node:
                walk(v)

    walk(inputs)
    result = ee.run_inputs(inputs)
    assert result["operating_cost"]["total_usd_per_mmbtu"] > 0
    assert 100 < result["cargoes_per_year"] < 200
    for r in result["routes"]:
        assert r["delivered_cost_usd_per_mmbtu"] > r["fob_usd_per_mmbtu"]
    b = result["breakeven"]
    assert b["discounted_fee_usd_per_mmbtu"] > b["simple_fee_usd_per_mmbtu"] > 0
    for p in result["payback"]:
        assert p["discounted_years"] == math.inf or p["simple_years"] < p["discounted_years"]


def test_breakeven_fee_repays_capital_exactly():
    fee = ee.breakeven_fee_usd_per_mmbtu(capex_usd=12e9, contracted_mmbtu_per_year=500e6,
                                         fixed_opex_usd_per_year=250e6, rate=0.08, years=20)
    cash = fee * 500e6 - 250e6
    assert ee.discounted_payback_years(capex_usd=12e9, annual_cash_usd=cash, rate=0.08) == pytest.approx(20, abs=1e-6)
    assert ee.breakeven_fee_usd_per_mmbtu(capex_usd=10e9, contracted_mmbtu_per_year=1e9,
                                          fixed_opex_usd_per_year=0, rate=0, years=10) == pytest.approx(1.0)


def test_json_output_has_no_infinities():
    assert ee._finite({"a": [math.inf, 1.0]}) == {"a": [None, 1.0]}
