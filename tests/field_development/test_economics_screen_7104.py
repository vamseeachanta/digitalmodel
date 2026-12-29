"""Synthetic hand calculations for the economics report (#7104)."""

import math
import sys
from dataclasses import replace
from types import SimpleNamespace

import numpy as np
import pytest

from digitalmodel.field_development import economics as ec


@pytest.fixture
def one_year():
    return ec.EconomicsInput(
        field_name="Synthetic", host_type="TLP", water_depth_m=1000,
        production_capacity_bopd=1e6 / 365, field_life_years=1,
        oil_price_usd_per_bbl=12, opex_usd_per_bbl=2, capex_usd_mm=10, abex_usd_mm=1,
        fiscal_regime=ec.FiscalRegime.US, discount_rate=0.1,
        decline_type=ec.DeclineType.HARMONIC, decline_rate=1,
    )


@pytest.fixture
def scenario(one_year, monkeypatch):
    monkeypatch.setattr(ec, "_resolve_fiscal_calculator", lambda inp: None)
    monkeypatch.setattr(ec, "_resolve_financial_adapter", lambda: ec._numpy_financial_metrics)
    return one_year


@pytest.mark.parametrize("model, tail", [
    (ec.DeclineType.EXPONENTIAL, [math.exp(-1), math.exp(-2)]),
    (ec.DeclineType.LINEAR, [0.6, 0.2]),
])
def test_zero_unused_shape_and_numpy_life(scenario, model, tail):
    case = replace(scenario, field_life_years=np.int64(5), decline_type=model, b_factor=0)
    # Three plateau years at 10 MM margin, then two years of decline.
    flows = [-3, 5, 8, 10, 10 * tail[0], 10 * tail[1] - 1]
    expected = sum(cf / 1.1**t for t, cf in enumerate(flows))
    assert ec.evaluate_economics(case).metrics.npv_usd_mm == pytest.approx(expected)


@pytest.mark.parametrize("price, last, mirr", [(12, 2, -1 / 3), (9, -1, math.nan)])
def test_unrecovered_investment_preserves_npv(scenario, monkeypatch, price, last, mirr):
    # worldenergydata.fdas.core.financial uses infinity for no payback and
    # NaN for MIRR without both signs. The one-year margin is price - 2 - 7 - 1.
    def provider(flows, rate):
        assert flows == pytest.approx([-3, last])
        return {"npv": -3 + last / 1.1, "payback_years": math.inf, "mirr_annual": mirr}

    monkeypatch.setattr(ec, "_resolve_financial_adapter", lambda: provider)
    metrics = ec.evaluate_economics(replace(scenario, oil_price_usd_per_bbl=price)).metrics
    assert metrics.npv_usd_mm == pytest.approx(-3 + last / 1.1)
    assert metrics.payback_years is None
    if last > 0:
        assert metrics.mirr == pytest.approx(-1 / 3)
    else:
        assert metrics.mirr is None


@pytest.mark.parametrize("name, value", [
    ("payback_years", math.inf), ("payback_years", -math.inf),
    ("mirr_annual", math.nan), ("mirr_annual", math.inf), ("irr_annual", math.nan),
])
def test_invalid_metrics_still_rejected_on_recovered_flows(scenario, monkeypatch, name, value):
    # [-3, 5, 2] has both signs and pays back in year one.
    result = {"npv": -3 + 5 / 1.1 + 2 / 1.21, name: value}
    monkeypatch.setattr(ec, "_resolve_financial_adapter", lambda: lambda *args: result)
    with pytest.raises(ValueError, match=name):
        ec.evaluate_economics(replace(scenario, field_life_years=2))


def test_brazil_without_schedule_is_pre_tax(one_year):
    result = ec.evaluate_economics(replace(one_year, fiscal_regime=ec.FiscalRegime.Brazil))
    assert "Pre-tax only" in result.basis
    assert result.metrics.npv_usd_mm == pytest.approx(-3 + 2 / 1.1)
    assert result.metrics.payback_years is None
    assert result.metrics.irr == pytest.approx(-1 / 3)


def test_five_year_us_loss_with_provider(one_year):
    pytest.importorskip("worldenergydata.fdas")
    pytest.importorskip("worldenergydata.eia_us.analysis.us_fiscal")
    case = replace(one_year, field_life_years=np.int64(5), oil_price_usd_per_bbl=1,
                   decline_type=ec.DeclineType.LINEAR, b_factor=0)
    metrics = ec.evaluate_economics(case).metrics
    # FederalOnshoreFiscal charges 16.67% of gross. Even before royalties,
    # each barrel loses one dollar. The last year includes 1 MM abandonment.
    volumes = [0, 1, 1, 1, 0.6, 0.2]
    costs = [3, 5, 2, 0, 0, 1]
    expected = sum(-(c + v * 1.1667) / 1.1**t
                   for t, (c, v) in enumerate(zip(costs, volumes, strict=True)))
    assert metrics.npv_usd_mm == pytest.approx(expected)
    assert metrics.payback_years is None
    assert metrics.mirr is None
    assert metrics.irr is None


def test_brazil_annual_dollar_schedule(one_year):
    br = pytest.importorskip("worldenergydata.brazil_anp.analysis.field_economics")
    schedule = br.ParticipationSchedule(
        "USD", "annual", ((1e6, 0), (math.inf, 0.1)), "Assumed marginal bands",
    )
    case = replace(one_year, fiscal_regime=ec.FiscalRegime.Brazil,
                   brazil_participation_schedule=schedule)
    result = ec.evaluate_economics(case)
    # ConcessionRegime illustrative royalty below 5000 bpd and corporate tax.
    # Only the second million of the 2 MM net revenue attracts participation.
    taxable = 2 - 12 * 0.05 - (2 - 1) * 0.1
    assert result.metrics.npv_usd_mm == pytest.approx(-3 + taxable * (1 - 0.34) / 1.1)
    assert result.metrics.pre_tax_npv_usd_mm == pytest.approx(-3 + 2 / 1.1)
    assert "Fiscal adjustment applied" in result.basis
    case.brazil_participation_schedule = replace(schedule, period="quarter")
    with pytest.raises(ValueError, match="period"):
        ec.evaluate_economics(case)


def test_norway_uses_total_tax_once(one_year):
    pytest.importorskip("worldenergydata.sodir.npv_norway")
    result = ec.evaluate_economics(replace(one_year, fiscal_regime=ec.FiscalRegime.Norway))
    # NorwayNPVCalculator.calculate_taxes (PRO-106) applies both rates to 2 MM.
    assert result.metrics.npv_usd_mm == pytest.approx(-3 + 2 * (1 - 0.22 - 0.56) / 1.1)
    assert result.metrics.pre_tax_npv_usd_mm == pytest.approx(-3 + 2 / 1.1)
    assert result.metrics.payback_years is None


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
