"""Synthetic cashflows (USD MM) and hand-integrated production."""
from dataclasses import replace

import numpy as np
import pytest

from digitalmodel.field_development import economics as ec
from digitalmodel.field_development.concept_selection import HostType
from digitalmodel.field_development.opex_estimator import estimate_opex
from digitalmodel.field_development.production_profile import GasCap, rate_at_time
from digitalmodel.field_development.production_schedule import (
    WellSchedule, field_cumulative_production, optimize_plateau,
)
from digitalmodel.field_development.workflow import FieldDevelopmentSpec, evaluate_field_development


@pytest.fixture
def pretax(monkeypatch):
    monkeypatch.setattr(ec, "_resolve_fiscal_calculator", lambda inp: None)
    monkeypatch.setattr(ec, "_resolve_financial_adapter", lambda: ec._numpy_financial_metrics)
    return FieldDevelopmentSpec(
        field_name="Synthetic", water_depth_m=2100, reservoir_size_mmbbl=400,
        production_capacity_bopd=10000, oil_price_usd_per_bbl=75, discount_rate=0.10,
        fiscal_regime=ec.FiscalRegime.US, field_life_years=2, opex_usd_per_bbl=10,
        capex_usd_mm=260, abex_usd_mm=100,
    )


@pytest.mark.parametrize("ooip,years", [(50, 5), (730, 30)])
def test_oil_balance(pretax, ooip, years):
    case = ec.EconomicsInput("Synthetic", 1500, "Spar", 10000, 60, 0, ec.FiscalRegime.US,
                             years, ooip, opex_usd_per_bbl=10, capex_usd_mm=200, abex_usd_mm=10)
    eur = ooip * 0.15
    assert sum(ec._production_factors(case, years)) * 3.65 == pytest.approx(eur)
    assert ec.evaluate_economics(case).metrics.npv_usd_mm == pytest.approx(eur * 50 - 210)
    if years == 30:
        assert case.decline_rate == 0


def test_discount_basis(pretax):
    case = ec.EconomicsInput("Synthetic", 1500, "Spar", 10000, 60, 0.085, ec.FiscalRegime.US,
                             5, opex_usd_per_bbl=10, capex_usd_mm=200, abex_usd_mm=10)
    result = ec.evaluate_economics(case)
    assert "8.5%" in result.basis
    assert result.metrics.npv_usd_mm == pytest.approx(376.60, abs=0.005)


def test_workflow_recoverable_oil(pretax):
    spec = replace(pretax, production_capacity_bopd=100000, field_life_years=30,
                   capex_usd_mm=2000, discount_rate=0)
    result = evaluate_field_development(spec)
    assert "60 MMbbl" in result.concept.summary
    assert result.economics.metrics.npv_usd_mm == pytest.approx(400 * 0.15 * 65 - 2100)


def test_workflow_tieback_distance(pretax):
    spec = replace(pretax, reservoir_size_mmbbl=50, distance_to_infra_km=30, capex_usd_mm=None)
    result = evaluate_field_development(spec)
    # 30 km band, scaled by capacity and rounded to 0.001 billion.
    assert result.economics.costs.capex_usd_mm == round((0.85 + 10 * 0.020) * 0.1**0.4, 3) * 1000
    assert result.economics.metrics.npv_usd_mm == pytest.approx(
        -0.3 * 418 + (3.65 * 65 - 0.5 * 418) / 1.1 + (3.65 * 65 - 0.2 * 418 - 100) / 1.1**2
    )


def test_no_viable_host(pretax):
    with pytest.raises(ValueError, match="No viable"):
        evaluate_field_development(replace(pretax, water_depth_m=3200))


def test_unsigned_time_before_start():
    assert field_cumulative_production(np.uint16(30), [WellSchedule(np.uint16(60), 0, 0, 1000, 0)]) == 0
    assert GasCap(np.uint16(60), 100000, 0).cumulative_scf(np.uint16(30)) == 0


@pytest.mark.parametrize("days,peak", [(np.uint16(365), 5000), (365, np.uint16(5000))])
def test_plateau_area(days, peak):
    well = WellSchedule(np.uint16(0), np.uint16(0), days, peak, 0.001)
    assert field_cumulative_production(np.uint16(30), [well]) == 30 * 5000


def test_peak_after_abandonment():
    well = WellSchedule(np.uint8(200), np.uint8(100), 0, 5000, 0.01)
    with pytest.raises(ValueError, match="No plateau"):
        optimize_plateau([well], minimum_recovery_bbl=50000, end_day=250)


@pytest.fixture
def weak_promotion():
    """Exercise NumPy's NEP 50 promotion on the pinned 1.26 release."""
    if not hasattr(np, "_set_promotion_state"):
        yield
        return
    previous = np._get_promotion_state()
    try:
        np._set_promotion_state("weak")
        yield
    finally:
        np._set_promotion_state(previous)


def test_half_precision_opex(weak_promotion):
    estimate = estimate_opex(HostType.TLP, np.float16(5000), 5)
    assert estimate.base_usd_mm_per_yr == round(160 * 0.05**0.7, 2)
    assert estimate.opex_per_bbl_usd == round(19.65 / (5000 * 365 / 1e6), 2)


def test_harmonic_limit():
    profile = dict(ramp_duration_days=0, plateau_duration_days=0, plateau_rate_bbl_per_day=1000,
                   decline_rate_per_day=0.01, b_factor=1, economic_limit_bbl_per_day=100)
    assert rate_at_time(900, **profile) == pytest.approx(1000 / (1 + 0.01 * 900))
    assert rate_at_time(900.001, **profile) == 0
