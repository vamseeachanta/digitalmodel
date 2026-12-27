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


def test_published_end_of_period_payment():
    # NumPy Financial v1.0.0, pmt, Examples. One unit per payment period,
    # so the fee is the magnitude of the published monthly payment.
    # https://github.com/numpy/numpy-financial/blob/v1.0.0/numpy_financial/_financial.py
    fee = ee.breakeven_fee_usd_per_mmbtu(
        capex_usd=200_000, contracted_mmbtu_per_year=1, fixed_opex_usd_per_year=0,
        rate=0.075 / 12, years=180,
    )
    assert fee == pytest.approx(1854.0247200054619, rel=1e-12)


def test_decimal_payback_at_expiry():
    # Synthetic contract, in millions of USD: 5 × 2.76 × 3 = 41.4.
    p = ee.payback(
        capex_usd=s(41.4e6), contracted_mmbtu_per_year=5e6, fixed_fee_usd_per_mmbtu=s(2.76),
        fixed_opex_usd_per_year=0, discount_rate=s(0.08), years=3,
    )
    assert p.simple_years == 3
    assert p.discounted_years == math.inf
    assert ee.discounted_payback_years(
        capex_usd=p.capex_usd, annual_cash_usd=p.annual_cash_usd, rate=0, horizon=3,
    ) == 3


@pytest.mark.parametrize("rate", [0.08, 0.10, 0.25])
def test_breakeven_fee_recovers_at_contract_expiry(rate):
    # End-of-period annuity: the 20 discounted net receipts sum to capital.
    fee = ee.breakeven_fee_usd_per_mmbtu(
        capex_usd=12e9, contracted_mmbtu_per_year=500e6, fixed_opex_usd_per_year=250e6,
        rate=rate, years=20,
    )
    contract = dict(capex_usd=s(12e9), contracted_mmbtu_per_year=500e6,
                    fixed_opex_usd_per_year=250e6, discount_rate=s(rate), years=20)
    assert ee.payback(fixed_fee_usd_per_mmbtu=s(fee), **contract).discounted_years == 20
    # A shortfall beyond the 1e-9 relative tolerance still misses the term.
    short = ee.payback(fixed_fee_usd_per_mmbtu=s(fee * (1 - 2e-9)), **contract)
    assert short.discounted_years == math.inf


def test_discounted_payback_still_interpolates_after_a_near_miss_before_expiry():
    # At 25%, year one pays 80 and year two pays 64. The balance needs part of year two.
    years = ee.discounted_payback_years(
        capex_usd=80 + 4e-8, annual_cash_usd=100, rate=0.25, horizon=2,
    )
    assert years == pytest.approx(1 + 4e-8 / 64, rel=1e-14)


def test_payback_at_and_beyond_term():
    # 100 + 100 undiscounted, or 80 + 64 at 25%.
    for rate, limit in [(0, 200), (0.25, 144)]:
        case = dict(annual_cash_usd=100, rate=rate, horizon=2)
        assert ee.discounted_payback_years(capex_usd=limit, **case) == 2
        assert ee.discounted_payback_years(capex_usd=limit + 1, **case) == math.inf
    p = ee.payback(capex_usd=s(201), contracted_mmbtu_per_year=50, fixed_fee_usd_per_mmbtu=s(2),
                   fixed_opex_usd_per_year=0, discount_rate=s(0.25), years=2)
    assert p.simple_years == p.discounted_years == math.inf
    assert p.cumulative_cash_usd_bn[-1] == pytest.approx(-1e-9)


@pytest.mark.parametrize("bad", [None, True, False, "1", math.nan, math.inf, -math.inf, 1j])
def test_invalid_numbers_are_named(bad):
    with pytest.raises(ValueError, match="annual_cash_usd"):
        ee.simple_payback_years(capex_usd=100, annual_cash_usd=bad)
    with pytest.raises(ValueError, match="rate"):
        ee.discounted_payback_years(capex_usd=100, annual_cash_usd=20, rate=bad)
    with pytest.raises(ValueError, match="annual_mmbtu"):
        ee.operating_cost(henry_hub_usd_per_mmbtu=s(4), fuel_share_of_feed=s(0.2),
                          om_usd_per_mmbtu=s(1), annual_mmbtu=bad)
    with pytest.raises(ValueError, match="loaded_mmbtu"):
        ee.shipping_cost_per_mmbtu(loaded_mmbtu=bad, charter_usd_per_day=s(1), one_way_days=s(1),
                                    boil_off_per_day=s(0.01), port_and_canal_usd=0, fob_usd_per_mmbtu=1)
    with pytest.raises(ValueError, match="capacity_mtpa"):
        ee.annual_output_mmbtu(capacity_mtpa=bad, mmbtu_per_tonne=s(50), utilisation=s(1))


@pytest.mark.parametrize("bad", [0, -1, 2.1, 10_001, None, True, "2", math.nan, math.inf])
def test_term_must_be_whole_and_bounded(bad):
    with pytest.raises(ValueError, match="years"):
        ee.breakeven_fee_usd_per_mmbtu(capex_usd=100, contracted_mmbtu_per_year=1,
                                        fixed_opex_usd_per_year=0, rate=0, years=bad)
    with pytest.raises(ValueError, match="horizon"):
        ee.discounted_payback_years(capex_usd=100, annual_cash_usd=20, rate=0, horizon=bad)


def test_cited_boolean_and_partial_grid_inputs_refused():
    # Simulate an invalid legacy record now rejected at Cited construction.
    fill = s(1)
    object.__setattr__(fill, "value", True)
    with pytest.raises(ValueError, match="fill"):
        ee.cargo_mmbtu(cargo_m3=s(1), fill=fill, lng_density_kg_m3=s(500), mmbtu_per_tonne=s(50))
    with pytest.raises(ValueError, match="grid_power_usd_per_mwh"):
        ee.operating_cost(henry_hub_usd_per_mmbtu=s(4), fuel_share_of_feed=s(0.2),
                          om_usd_per_mmbtu=s(1), annual_mmbtu=100, grid_kwh_per_tonne=s(300))


@pytest.mark.parametrize("key,bad", [
    ("contracted_share", 1.01), ("contract_years", 2.5), ("contract_years", 0),
    ("fuel_share_of_feed", 1), ("discount_rate", 1), ("capacity_mtpa", None),
    ("capacity_mtpa", True), ("capacity_mtpa", "10"), ("capacity_mtpa", math.nan),
])
def test_bad_plant_fields_refused(key, bad):
    inputs = json.loads((DATA / "lng_export_inputs.json").read_text(encoding="utf-8"))
    inputs["plant"][key]["value"] = bad
    with pytest.raises(ValueError, match=key):
        ee.run_inputs(inputs)


@pytest.mark.parametrize("field,bad", [
    ("value", True), ("value", "2"), ("value", None), ("value", math.nan),
    ("source", None), ("source", False), ("source", "  "),
])
def test_fee_case_requires_number_and_citation(field, bad):
    inputs = json.loads((DATA / "lng_export_inputs.json").read_text(encoding="utf-8"))
    inputs["fee_cases"][0][field] = bad
    with pytest.raises(ValueError, match="fee_cases"):
        ee.run_inputs(inputs)


def test_missing_port_cost_has_no_margin_and_short_term_has_no_recovery(tmp_path, capsys):
    inputs = json.loads((DATA / "lng_export_inputs.json").read_text(encoding="utf-8"))
    inputs["plant"]["contract_years"] = {"value": 1, "source": "assumed"}
    inputs["routes"][0].pop("port_and_canal_usd")
    path, out = tmp_path / "input.json", tmp_path / "out.json"
    path.write_text(json.dumps(inputs), encoding="utf-8")
    assert ee.main([str(path), "--out", str(out)]) == 0
    result = json.loads(out.read_text(encoding="utf-8"))
    assert result["routes"][0]["margin_usd_per_mmbtu"] is None
    assert result["payback"][0]["discounted_years"] is None
    assert len(result["payback"][0]["cumulative_cash_usd_bn"]) == 2
    output = capsys.readouterr().out
    assert "NOT_EVALUATED" in output and "no recovery in term" in output


def test_grid_drive_from_cited_inputs():
    inputs = json.loads((DATA / "lng_export_inputs.json").read_text(encoding="utf-8"))
    inputs["plant"]["grid_kwh_per_tonne"] = {"value": 300, "source": "assumed"}
    with pytest.raises(ValueError, match="grid_power_usd_per_mwh"):
        ee.run_inputs(inputs)
    inputs["prices"]["grid_power_usd_per_mwh"] = {"value": 50, "source": "assumed"}
    inputs["plant"]["mmbtu_per_tonne"] = {"value": 50, "source": "assumed"}
    # 0.3 MWh/t at 50 USD/MWh, spread over 50 MMBtu/t.
    assert ee.run_inputs(inputs)["operating_cost"]["power_usd_per_mmbtu"] == pytest.approx(0.3)


def test_explicit_null_port_is_invalid():
    inputs = json.loads((DATA / "lng_export_inputs.json").read_text(encoding="utf-8"))
    inputs["routes"][0]["port_and_canal_usd"] = None
    with pytest.raises(ValueError, match="port_and_canal_usd"):
        ee.run_inputs(inputs)


def test_unrepresentable_delivery_refused():
    with pytest.raises(ValueError, match="delivered_mmbtu"):
        ee.shipping_cost_per_mmbtu(loaded_mmbtu=2e6, charter_usd_per_day=s(1), one_way_days=s(2000),
                                    boil_off_per_day=s(0.5), port_and_canal_usd=0, fob_usd_per_mmbtu=7)
