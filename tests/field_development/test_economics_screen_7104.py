"""Synthetic, pre-tax hand calculations for the economics report (#7104)."""

import sys
from dataclasses import replace
from types import SimpleNamespace

import pytest

from digitalmodel.field_development import economics as ec


@pytest.fixture
def scenario(monkeypatch):
    monkeypatch.setattr(ec, "_resolve_fiscal_calculator", lambda inp: None)
    monkeypatch.setattr(ec, "_resolve_financial_adapter", lambda: ec._numpy_financial_metrics)
    return ec.EconomicsInput(
        field_name="Synthetic", host_type="TLP", water_depth_m=1000,
        production_capacity_bopd=1e6 / 365, field_life_years=1,
        oil_price_usd_per_bbl=12, opex_usd_per_bbl=2, capex_usd_mm=10, abex_usd_mm=1,
        fiscal_regime=ec.FiscalRegime.US, discount_rate=0.1,
        decline_type=ec.DeclineType.HARMONIC, decline_rate=1,
    )


@pytest.mark.parametrize("years, capital, flows", [
    (1, [3, 8], [-3, 2]),  # 12 - 2 - (7 + 1), including all outstanding capital
    (2, [3, 5, 3], [-3, 5, 2]),  # second year at half rate: (12 - 2)/2 - 2 - 1
])
def test_full_capital_on_every_path(scenario, monkeypatch, years, capital, flows):
    case = replace(scenario, field_life_years=years)
    result = ec.evaluate_economics(case)
    expected = sum(cf / 1.1**t for t, cf in enumerate(flows))
    assert result.metrics.npv_usd_mm == pytest.approx(expected)
    assert "Pre-tax only" in result.basis
    if years == 1:
        assert result.metrics.npv_usd_mm < 0
        assert result.metrics.irr == pytest.approx(-1 / 3)
        assert result.metrics.payback_years is None

    # Only the external schedule record is a stand-in.
    monkeypatch.setitem(sys.modules, "worldenergydata.economics.dcf",
                        SimpleNamespace(CashFlowSchedule=SimpleNamespace))
    schedule = ec.build_economics_schedule(case)
    assert schedule.capex == pytest.approx([c * 1e6 for c in capital])
    assert sum(schedule.capex) == pytest.approx(11e6)
    assert [(r - o - c) / 1e6 for r, o, c in zip(
        schedule.revenue, schedule.opex, schedule.capex, strict=True
    )] == pytest.approx(flows)

    calls = []

    def fiscal(revenue, opex, capex, rate):
        calls.append(capex)
        return 0.1 * revenue  # assumed test levy

    monkeypatch.setattr(ec, "_resolve_fiscal_calculator", lambda inp: fiscal)
    metrics = ec.evaluate_economics(case).metrics
    assert calls == pytest.approx(capital[1:])
    assert metrics.pre_tax_npv_usd_mm == pytest.approx(expected)
    levy = 1.2 / 1.1 + (0.6 / 1.1**2 if years == 2 else 0)
    assert metrics.npv_usd_mm == pytest.approx(expected - levy)


INVALID = [float("nan"), float("inf"), True, "1", None]


@pytest.mark.parametrize("value", INVALID)
@pytest.mark.parametrize("name", [
    "water_depth_m", "production_capacity_bopd", "oil_price_usd_per_bbl",
    "field_life_years", "discount_rate", "reservoir_recovery_factor", "b_factor",
    "decline_rate",
])
def test_invalid_required_number(scenario, name, value):
    with pytest.raises(ValueError, match=name):
        replace(scenario, **{name: value})


@pytest.mark.parametrize("value", [*INVALID[:-1], -1])
@pytest.mark.parametrize("name", [
    "capex_usd_mm", "abex_usd_mm", "opex_usd_per_bbl", "carbon_cost_usd_per_tonne",
    "reservoir_size_mmbbl",
])
def test_invalid_optional_override_at_construction_and_after_edit(scenario, name, value):
    with pytest.raises(ValueError, match=name):
        replace(scenario, **{name: value})
    setattr(scenario, name, value)
    with pytest.raises(ValueError, match=name):
        ec.evaluate_economics(scenario)


@pytest.mark.parametrize("value", INVALID)
def test_numeric_sequences_refuse_coercion(scenario, value):
    with pytest.raises(ValueError, match="cash_flows"):
        ec.internal_rates_of_return([-1, value])
    with pytest.raises(ValueError, match="rates"):
        ec.select_internal_rate([value])
    with pytest.raises(ValueError, match="decline_rates"):
        ec.decline_sensitivity(scenario, decline_rates=[value])
    with pytest.raises(ValueError, match="carbon_prices"):
        ec.carbon_sensitivity(scenario, carbon_prices=[value])


@pytest.mark.parametrize("value", [*INVALID[:-1], -1])
def test_invalid_schedule_and_carbon_overrides(scenario, value):
    for name in ("capex_usd_mm", "opex_usd_mm_per_yr", "abex_usd_mm"):
        with pytest.raises(ValueError, match=name):
            ec.build_economics_schedule(scenario, **{name: value})
    with pytest.raises(ValueError, match="discount_rate"):
        ec.carbon_sensitivity(scenario, discount_rate=value)


def test_domain_limits(scenario):
    with pytest.raises(ValueError, match="rates"):
        ec.select_internal_rate([-1])
    with pytest.raises(ValueError, match="carbon_prices"):
        ec.carbon_sensitivity(scenario, carbon_prices=[])
    with pytest.raises(ValueError, match="field_life_years"):
        replace(scenario, field_life_years=1.5)
    with pytest.raises(ValueError, match="discount_rate"):
        replace(scenario, discount_rate=1.01)


@pytest.mark.parametrize("value", INVALID)
def test_bad_provider_values_cannot_imply_break_even(scenario, monkeypatch, value):
    monkeypatch.setattr(ec, "_resolve_financial_adapter", lambda: lambda *args: {"npv": value})
    with pytest.raises(ValueError, match="npv"):
        ec.evaluate_economics(scenario)
    monkeypatch.setattr(ec, "_resolve_fiscal_calculator", lambda inp: lambda *args: value)
    with pytest.raises(ValueError, match="government_take"):
        ec.evaluate_economics(scenario)


def test_fiscal_error_cannot_drop_a_charge(scenario, monkeypatch):
    def broken(*args):
        raise RuntimeError("missing tax input")

    monkeypatch.setattr(ec, "_resolve_fiscal_calculator", lambda inp: broken)
    with pytest.raises(RuntimeError, match="missing tax input"):
        ec.evaluate_economics(scenario)
