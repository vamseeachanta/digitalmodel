# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Hand integrations, public analogs, and an independent annual DCF check."""

import math
import sys
from dataclasses import replace
from types import SimpleNamespace

import pytest

from digitalmodel.field_development import (
    AnnualPrices,
    EconomicsInput,
    FiscalRegime,
    GasCap,
    Reserves,
    WellSchedule,
    build_economics_schedule,
    classify_reserves,
    economics,
    estimated_ultimate_recovery,
    evaluate_economics,
    generate_production_profile,
    generate_type_curve,
    optimize_plateau,
)
from digitalmodel.field_development.production_schedule import field_rate_at_time


def test_staggered_integrals_and_gas_balance():
    # A ramps for two days, holds one day and then halves daily.
    # B adds 50 bbl/day starting on day 2. The gas cap starts on day 3.
    wells = [
        WellSchedule(0, 2, 1, 100, math.log(2)),
        WellSchedule(2, 0, 0, 50, 0),
    ]
    first, second = generate_production_profile(
        iter(wells),
        period_ends_days=[2, 4],
        watercut_knots=[(0, 0), (100, 0.5), (500, 0.5)],
        associated_gor_scf_per_bbl=700,
        solution_gor_scf_per_bbl=500,
        gas_cap=GasCap(3, 2000, math.log(2)),
    )
    assert first.oil_bbl == 100
    assert first.oil_rate_bbl_per_day == 50
    assert first.gas_cap_scf == 0
    assert first.water_bbl == pytest.approx(200 * math.log(2) - 100)
    oil = 100 + 50 / math.log(2) + 2 * 50
    assert second.oil_bbl == pytest.approx(oil)
    assert second.cumulative_oil_bbl == pytest.approx(oil + 100)
    assert second.water_rate_bbl_per_day == pytest.approx(oil / 2)
    assert second.watercut_fraction == pytest.approx(0.5)
    assert second.solution_gas_scf == pytest.approx(500 * oil)
    assert second.associated_gas_scf == pytest.approx(700 * oil)
    assert second.gas_cap_scf == pytest.approx(1000 / math.log(2))
    assert second.gas_rate_scf_per_day == pytest.approx(
        (700 * oil + 1000 / math.log(2)) / 2
    )


def test_irregular_grid_conserves_volumes_across_watercut_knots():
    def forecast(ends):
        return generate_production_profile(
            [WellSchedule(1, 0, 0, 100, 0)],
            period_ends_days=ends,
            watercut_knots=[(0, 0), (100, 0.5), (200, 0), (400, 0.25)],
            solution_gor_scf_per_bbl=10,
        )

    (coarse,) = forecast([5])
    fine = forecast([1, 1.5, 2.1, 4, 5])
    assert fine[0].watercut_fraction == fine[0].gas_scf == 0
    assert coarse.gas_scf == coarse.solution_gas_scf == 4000
    assert coarse.water_bbl == pytest.approx(
        400 * math.log(2) + 800 * math.log(4 / 3) - 400
    )
    for name in ("oil_bbl", "water_bbl", "gas_scf"):
        assert sum(getattr(p, name) for p in fine) == pytest.approx(
            getattr(coarse, name)
        )


@pytest.mark.parametrize(
    "b,tail",
    [
        (0, 750),
        (0.5, 1000),
        (1, 1000 * math.log(4)),
    ],
)
def test_eur_and_economic_limit_agree_with_profile(b, tail):
    # D=0.1, qi=100 and q_limit=25. Triangle + rectangle = 400 bbl.
    well = WellSchedule(3, 2, 3, 100, 0.1, b, 25)
    assert field_rate_at_time(3.1, [well]) == pytest.approx(5)  # still ramping
    assert field_rate_at_time(100, [well]) == 0
    assert estimated_ultimate_recovery([well]) == pytest.approx(400 + tail)
    first, idle = generate_production_profile([well], period_ends_days=[100, 200])
    assert first.oil_bbl == pytest.approx(400 + tail)
    assert idle.oil_bbl == 0


def test_finite_and_divergent_tails_and_field_cessation():
    base = WellSchedule(0, 0, 0, 100, 0.1)
    hyperbolic = replace(base, b_factor=0.5, start_day=50)
    assert estimated_ultimate_recovery([base, hyperbolic]) == pytest.approx(3000)
    for well in [replace(base, b_factor=1), replace(base, decline_rate_per_day=0)]:
        with pytest.raises(ValueError, match="end_day"):
            estimated_ultimate_recovery([well])
    flat = replace(base, decline_rate_per_day=0)
    assert estimated_ultimate_recovery([flat, hyperbolic], end_day=10) == 1000


def test_plateau_optimization_rejects_faster_low_recovery_case():
    # Candidate EURs are 1000, 800, 600 bbl respectively.
    slow = WellSchedule(0, 0, 0, 100, 0.1)
    middle = WellSchedule(0, 0, 0, 160, 0.2)
    fast = WellSchedule(0, 0, 0, 180, 0.3)
    cases = [fast, slow, middle]
    assert optimize_plateau(iter(cases), minimum_recovery_bbl=800) == middle
    assert optimize_plateau(cases, minimum_recovery_bbl=500) == fast
    with pytest.raises(ValueError, match="No plateau"):
        optimize_plateau(cases, minimum_recovery_bbl=1001)


def test_public_analog_type_curve():
    """2021–2023 calendar-year oil, aligned by year in this example.

    SODIR Ekofisk saleable net oil (million Sm³), annual rows at
    https://factpages.sodir.no/en/field/PageView/All/43506
    BSEE Gulf field GC644 (bbl), sum MON_O_PROD_VOL by field code for
    each delimited OGOR-A file at https://www.data.bsee.gov/Main/OGOR-A.aspx
    All three years have 365 days. Normalization removes the volume units.
    """
    ekofisk = [4.724064, 4.135255, 3.911828]
    gc644 = [6_553_339, 5_705_194, 5_371_834]
    curve = generate_type_curve(
        ([v / 365 for v in history] for history in (ekofisk, gc644)),
        peak_rate_bbl_per_day=1000,
    )
    assert curve == pytest.approx(
        [
            1000,
            500 * (4.135255 / 4.724064 + 5705194 / 6553339),
            500 * (3.911828 / 4.724064 + 5371834 / 6553339),
        ]
    )


def test_reserves_use_exceedance_and_subtract_production():
    samples = (
        estimated_ultimate_recovery([WellSchedule(0, 0, 0, q, 0.1)])
        for q in range(20, 9, -1)
    )
    assert classify_reserves(samples, produced_bbl=100) == Reserves(10, 50, 90)


@pytest.mark.parametrize("ends", [[], [0], [2, 1], [1, 1], [True], [math.nan]])
def test_invalid_periods(ends):
    with pytest.raises(ValueError):
        generate_production_profile([], period_ends_days=ends)


@pytest.mark.parametrize(
    "options",
    [
        {"solution_gor_scf_per_bbl": 20, "associated_gor_scf_per_bbl": 10},
        {"associated_gor_scf_per_bbl": -1},
        {"solution_gor_scf_per_bbl": math.inf},
        {"watercut_knots": [(0, 0), (5, 0.8)]},
    ],
)
def test_invalid_phase_inputs(options):
    with pytest.raises(ValueError):
        generate_production_profile(
            [WellSchedule(0, 0, 0, 10, 0)], period_ends_days=[1], **options
        )


@pytest.mark.parametrize("samples", [[], [math.inf], [1, -1], [True]])
def test_invalid_histories_and_reserves(samples):
    with pytest.raises(ValueError):
        classify_reserves(samples)
    with pytest.raises(ValueError):
        generate_type_curve([samples], peak_rate_bbl_per_day=100)


@pytest.fixture
def project():
    # Annual oil is 182,500 then 365,000 bbl. The cap doubles year-two gas.
    profile = generate_production_profile(
        [WellSchedule(0, 365, 365, 1000, 0)],
        period_ends_days=[100, 365, 730],
        solution_gor_scf_per_bbl=1000,
        gas_cap=GasCap(365, 1_000_000, 0),
    )
    return EconomicsInput(
        field_name="Synthetic",
        host_type="TLP",
        water_depth_m=1000,
        field_life_years=2,
        production_capacity_bopd=1000,
        oil_price_usd_per_bbl=70,
        discount_rate=0.1,
        fiscal_regime=FiscalRegime.US,
        capex_usd_mm=10,
        abex_usd_mm=1,
        opex_usd_per_bbl=2,
        carbon_cost_usd_per_tonne=25,
        production_profile=profile,
        price_deck=(AnnualPrices(50, 2, 0.75), AnnualPrices(60, 4, 0.8)),
    )


def test_profile_revenue_fiscal_and_dcf_share_annual_volumes(project, monkeypatch):
    # Exercise the actual bridge with a stand-in only for the optional data class.
    monkeypatch.setitem(
        sys.modules,
        "worldenergydata.economics.dcf",
        SimpleNamespace(CashFlowSchedule=SimpleNamespace),
    )
    schedule = build_economics_schedule(project)
    first = 182_500 * (50 + 2) * 0.75
    second = 365_000 * (60 + 2 * 4) * 0.8
    assert schedule.revenue == pytest.approx([0, first, second])
    assert schedule.opex == pytest.approx([0, 365_000, 730_000])
    assert schedule.carbon_cost == pytest.approx([0, 182_500, 365_000])

    calls = []

    def fiscal(revenue, opex, capex, bopd):
        calls.append((revenue, opex, capex, bopd))
        return 0.1 * revenue

    monkeypatch.setattr(economics, "_resolve_fiscal_calculator", lambda inp: fiscal)
    monkeypatch.setattr(
        economics,
        "_resolve_financial_adapter",
        lambda: economics._numpy_financial_metrics,
    )
    metrics = evaluate_economics(project).metrics
    assert calls[0] == pytest.approx((first / 1e6, 0.365, 5, 500))
    assert calls[1] == pytest.approx((second / 1e6, 0.73, 3, 1000))

    def npv(share):
        y1 = share * first / 1e6 - 5 - 0.5475
        y2 = share * second / 1e6 - 3 - 1.095
        return -3 + y1 / 1.1 + y2 / 1.1**2

    assert metrics.pre_tax_npv_usd_mm == pytest.approx(npv(1))
    assert metrics.npv_usd_mm == pytest.approx(npv(0.9))


def test_reject_misaligned_deck_and_profile(project):
    with pytest.raises(ValueError, match="price_deck"):
        replace(project, price_deck=project.price_deck[:1])
    with pytest.raises(ValueError, match="field_life_years"):
        replace(project, production_profile=project.production_profile[:-1])
    with pytest.raises(ValueError, match="365-day"):
        replace(
            project,
            production_profile=generate_production_profile(
                [], period_ends_days=[400, 730]
            ),
        )
    with pytest.raises(ValueError, match="fixed"):
        economics.decline_sensitivity(project)


@pytest.mark.parametrize(
    "changes",
    [
        {"b_factor": -0.1},
        {"b_factor": 1.1},
        {"b_factor": True},
        {"economic_limit_bbl_per_day": 100},
        {"economic_limit_bbl_per_day": -1},
    ],
)
def test_invalid_decline_rejected_even_before_first_oil(changes):
    well = WellSchedule(50, 1, 2, 100, 0.02, **changes)
    with pytest.raises(ValueError):
        generate_production_profile([well], period_ends_days=[1])


def test_cessation_excludes_unreachable_peak():
    ramp = WellSchedule(0, 100, 0, 1000, 0)
    producing = WellSchedule(0, 1, 0, 100, 0)
    assert (
        optimize_plateau(
            [ramp, producing],
            minimum_recovery_bbl=100,
            end_day=10,
        )
        == producing
    )


def test_type_curve_normalizes_each_field_over_common_periods():
    assert generate_type_curve(
        [[0, 2, 1], [0, 10, 20, 90]],
        peak_rate_bbl_per_day=400,
    ) == pytest.approx((0, 400, 400))
    with pytest.raises(ValueError, match="common interval"):
        generate_type_curve([[0, 0, 1], [1, 2]], peak_rate_bbl_per_day=400)
    with pytest.raises(ValueError, match="produced_bbl"):
        classify_reserves([10, 20], produced_bbl=11)


def test_price_and_volume_validation(project):
    with pytest.raises(ValueError, match="oil_bbl"):
        replace(project.production_profile[0], oil_bbl=-1)
    with pytest.raises(ValueError, match="net_revenue_interest"):
        AnnualPrices(10, 10, 1.01)
    with pytest.raises(ValueError, match="gas_usd_per_mcf"):
        AnnualPrices(70, math.nan)


def test_profile_with_flat_oil_only_pricing(project):
    flat = replace(project, price_deck=None)
    # 70 oil price less 2 per barrel OPEX and 1 per barrel carbon.
    assert economics._build_annual_cashflows(flat, 10, 0.73, 1) == pytest.approx(
        [-3, 0.1825 * 67 - 5, 0.365 * 67 - 3]
    )
