"""Tests for the energy technology levelised-cost screen (#8068).

Every expected value here is the closed form written out by hand, so the test
fails if the module's arithmetic drifts from the stated method.
"""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.economics import energy_tech_screen as ets


def test_capital_recovery_factor_matches_closed_form():
    # CRF = i (1+i)^n / ((1+i)^n - 1)
    i, n = 0.07, 30
    expected = i * (1 + i) ** n / ((1 + i) ** n - 1)
    assert ets.capital_recovery_factor(wacc=i, life_years=n) == pytest.approx(expected, rel=1e-12)
    assert expected == pytest.approx(0.0805864, abs=5e-8)
    # A zero discount rate is the straight-line limit 1/n.
    assert ets.capital_recovery_factor(wacc=0.0, life_years=20) == pytest.approx(0.05, rel=1e-12)


def test_capital_recovery_factor_rejects_bad_inputs():
    with pytest.raises(ValueError):
        ets.capital_recovery_factor(wacc=-0.01, life_years=30)
    with pytest.raises(ValueError):
        ets.capital_recovery_factor(wacc=0.07, life_years=0)
    with pytest.raises(ValueError):
        ets.capital_recovery_factor(wacc=float("nan"), life_years=30)


def test_levelised_cost_of_energy_hand_check():
    # 1000 USD/kW, 20 USD/kW-yr fixed, 0.002 USD/kWh variable, no fuel,
    # capacity factor 0.40, WACC 7 %, 30 years.
    crf = 0.07 * 1.07 ** 30 / (1.07 ** 30 - 1)
    annual_mwh_per_kw = 8760 * 0.40 / 1000.0
    capital = crf * 1000.0 / annual_mwh_per_kw
    fixed = 20.0 / annual_mwh_per_kw
    out = ets.energy_tech_screen(
        technology="reference case",
        capacity_factor=0.40,
        capex_usd_per_kw=1000.0,
        fixed_om_usd_per_kw_yr=20.0,
        variable_om_usd_per_mwh=2.0,
        fuel_usd_per_mwh=0.0,
        wacc=0.07,
        life_years=30,
    )
    assert out["capital_recovery_factor"] == pytest.approx(crf, rel=1e-12)
    assert out["annual_energy_mwh_per_kw"] == pytest.approx(annual_mwh_per_kw, rel=1e-12)
    assert out["components_usd_per_mwh"]["capital"] == pytest.approx(capital, rel=1e-12)
    assert out["components_usd_per_mwh"]["fixed_om"] == pytest.approx(fixed, rel=1e-12)
    assert out["components_usd_per_mwh"]["variable_om"] == pytest.approx(2.0, rel=1e-12)
    assert out["components_usd_per_mwh"]["fuel"] == 0.0
    assert out["lcoe_usd_per_mwh"] == pytest.approx(capital + fixed + 2.0, rel=1e-12)
    # 1000 x 0.0805864 / 3.504 = 22.998 USD/MWh capital, 5.708 fixed, 2.000 variable.
    assert out["lcoe_usd_per_mwh"] == pytest.approx(30.706, abs=0.001)


def test_fuel_from_heat_rate_matches_the_product():
    # 7.0 MMBtu/MWh at 4.00 USD/MMBtu is 28.00 USD/MWh of fuel.
    assert ets.fuel_cost_usd_per_mwh(
        heat_rate_mmbtu_per_mwh=7.0, fuel_price_usd_per_mmbtu=4.00
    ) == pytest.approx(28.0, rel=1e-12)
    out = ets.energy_tech_screen(
        technology="fuelled reference case",
        capacity_factor=0.50,
        capex_usd_per_kw=1200.0,
        fixed_om_usd_per_kw_yr=25.0,
        variable_om_usd_per_mwh=4.0,
        fuel_usd_per_mwh=ets.fuel_cost_usd_per_mwh(
            heat_rate_mmbtu_per_mwh=7.0, fuel_price_usd_per_mmbtu=4.00
        ),
        wacc=0.07,
        life_years=30,
    )
    assert out["components_usd_per_mwh"]["fuel"] == pytest.approx(28.0, rel=1e-12)
    assert out["lcoe_usd_per_mwh"] == pytest.approx(
        sum(out["components_usd_per_mwh"].values()), rel=1e-12
    )


def test_lcoe_scales_inversely_with_capacity_factor():
    kw = dict(
        technology="reference case", capex_usd_per_kw=1000.0, fixed_om_usd_per_kw_yr=20.0,
        variable_om_usd_per_mwh=0.0, fuel_usd_per_mwh=0.0, wacc=0.07, life_years=30,
    )
    low = ets.energy_tech_screen(capacity_factor=0.20, **kw)["lcoe_usd_per_mwh"]
    high = ets.energy_tech_screen(capacity_factor=0.40, **kw)["lcoe_usd_per_mwh"]
    # With no per-MWh cost every term is fixed per kW, so halving the capacity
    # factor doubles the levelised cost exactly.
    assert low == pytest.approx(2 * high, rel=1e-12)


def test_sensitivity_rows_reproduce_the_screen():
    out = ets.energy_tech_screen(
        technology="reference case",
        capacity_factor=0.40,
        capex_usd_per_kw=1000.0,
        fixed_om_usd_per_kw_yr=20.0,
        variable_om_usd_per_mwh=2.0,
        fuel_usd_per_mwh=0.0,
        wacc=0.07,
        life_years=30,
        capacity_factor_range=(0.30, 0.50),
        wacc_range=(0.05, 0.09),
    )
    cf_rows = out["sensitivity"]["capacity_factor"]
    assert [r["capacity_factor"] for r in cf_rows] == [0.30, 0.40, 0.50]
    for row in cf_rows:
        single = ets.energy_tech_screen(
            technology="reference case", capacity_factor=row["capacity_factor"],
            capex_usd_per_kw=1000.0, fixed_om_usd_per_kw_yr=20.0,
            variable_om_usd_per_mwh=2.0, fuel_usd_per_mwh=0.0, wacc=0.07, life_years=30,
        )
        assert row["lcoe_usd_per_mwh"] == pytest.approx(single["lcoe_usd_per_mwh"], rel=1e-12)
    wacc_rows = out["sensitivity"]["wacc"]
    assert [r["wacc"] for r in wacc_rows] == [0.05, 0.07, 0.09]
    assert wacc_rows[0]["lcoe_usd_per_mwh"] < wacc_rows[-1]["lcoe_usd_per_mwh"]
    # The band spans the rows of both sweeps.
    band = out["lcoe_band_usd_per_mwh"]
    every = [r["lcoe_usd_per_mwh"] for r in cf_rows + wacc_rows]
    assert band["low"] == pytest.approx(min(every), rel=1e-12)
    assert band["high"] == pytest.approx(max(every), rel=1e-12)


def test_cost_data_and_trl_basis_are_not_established_without_a_cited_source():
    out = ets.energy_tech_screen(
        technology="reference case", capacity_factor=0.40, capex_usd_per_kw=1000.0,
        fixed_om_usd_per_kw_yr=20.0, variable_om_usd_per_mwh=2.0, fuel_usd_per_mwh=0.0,
        wacc=0.07, life_years=30, trl=6,
    )
    assert out["cost_basis"] == "not established"
    assert out["trl"] == 6
    assert out["trl_risk_note"].startswith("not established")
    assert "screen" in out["screening_notice"].lower()
    assert out["review"] == []
    cited = ets.energy_tech_screen(
        technology="reference case", capacity_factor=0.40, capex_usd_per_kw=1000.0,
        fixed_om_usd_per_kw_yr=20.0, variable_om_usd_per_mwh=2.0, fuel_usd_per_mwh=0.0,
        wacc=0.07, life_years=30, cost_basis="NREL ATB 2025, moderate case, retrieved 2026-12-26",
    )
    assert cited["cost_basis"] == "NREL ATB 2025, moderate case, retrieved 2026-12-26"
    assert cited["trl"] is None


def test_screen_rejects_an_impossible_capacity_factor_or_life():
    kw = dict(
        technology="reference case", capex_usd_per_kw=1000.0, fixed_om_usd_per_kw_yr=20.0,
        variable_om_usd_per_mwh=2.0, fuel_usd_per_mwh=0.0, wacc=0.07, life_years=30,
    )
    for bad in (0.0, 1.5, -0.1, float("inf")):
        with pytest.raises(ValueError):
            ets.energy_tech_screen(capacity_factor=bad, **kw)
    with pytest.raises(ValueError):
        ets.energy_tech_screen(
            technology="reference case", capacity_factor=0.4, capex_usd_per_kw=1000.0,
            fixed_om_usd_per_kw_yr=20.0, variable_om_usd_per_mwh=2.0, fuel_usd_per_mwh=0.0,
            wacc=0.07, life_years=30, trl=12,
        )
    with pytest.raises(ValueError):
        ets.fuel_cost_usd_per_mwh(heat_rate_mmbtu_per_mwh=-1.0, fuel_price_usd_per_mmbtu=4.0)


def test_hours_per_year_is_the_non_leap_year():
    assert ets.HOURS_PER_YEAR == 8760
    assert math.isclose(
        ets.annual_energy_mwh_per_kw(capacity_factor=1.0), 8.76, rel_tol=1e-12
    )


# --- #8737: CRF near zero WACC, blank cost_basis, TRL note attribution -----

_PLANT = dict(
    technology="reference case", capacity_factor=0.40, capex_usd_per_kw=1000.0,
    fixed_om_usd_per_kw_yr=20.0, variable_om_usd_per_mwh=2.0, fuel_usd_per_mwh=0.0,
    life_years=30,
)


@pytest.mark.parametrize(
    ("i", "n", "expected"),
    [
        # Series CRF = 1/n + i/2 + O(i^2) for small i: 1/30 + 5e-16.
        (1e-15, 30, 1 / 30 + 5e-16),
        (5e-324, 30, 1 / 30),
        (1e-12, 1.0, 1.0 + 5e-13),
        # Large n: CRF tends to i.
        (0.07, 1e6, 0.07),
        (1e6, 1e6, 1e6),
    ],
)
def test_capital_recovery_factor_keeps_its_digits_near_the_limits(i, n, expected):
    assert math.isclose(ets.capital_recovery_factor(wacc=i, life_years=n), expected, rel_tol=1e-12)


def test_capital_recovery_factor_tiny_life_is_finite_and_matches_series():
    # x = n log1p(i) is about 6.8e-302: CRF = (i / log1p(i)) (1 + x / 2) / n.
    i, n = 0.07, 1e-300
    expected = (i / math.log1p(i)) / n
    assert math.isclose(ets.capital_recovery_factor(wacc=i, life_years=n), expected, rel_tol=1e-12)


def test_capital_recovery_factor_continuous_across_the_series_switch():
    # x = n log1p(i) = 1e-8 is the switch; both sides agree with the closed form.
    n = 10.0
    for x in (1e-8 * (1 - 1e-9), 1e-8, 1e-8 * (1 + 1e-9)):
        i = math.expm1(x / n)
        expected = i / -math.expm1(-x)
        assert math.isclose(ets.capital_recovery_factor(wacc=i, life_years=n), expected, rel_tol=1e-12)


def test_lcoe_does_not_fall_when_wacc_rises_from_zero():
    at_zero = ets.energy_tech_screen(wacc=0.0, **_PLANT)["lcoe_usd_per_mwh"]
    at_tiny = ets.energy_tech_screen(wacc=1e-15, **_PLANT)["lcoe_usd_per_mwh"]
    # i = 0: 1000 / 30 / 3.504 + 20 / 3.504 + 2 = 17.220700 USD/MWh.
    assert math.isclose(at_zero, 17.220700, abs_tol=5e-7)
    assert at_tiny >= at_zero
    assert math.isclose(at_tiny, at_zero, rel_tol=1e-12)


@pytest.mark.parametrize("blank", ["", "   ", "\t\n"])
def test_blank_cost_basis_reads_not_established(blank):
    out = ets.energy_tech_screen(wacc=0.07, cost_basis=blank, **_PLANT)
    assert out["cost_basis"] == "not established"


def test_cost_basis_is_stripped_when_given():
    out = ets.energy_tech_screen(wacc=0.07, cost_basis="  NREL ATB 2025  ", **_PLANT)
    assert out["cost_basis"] == "NREL ATB 2025"


@pytest.mark.parametrize("bad", [5, 1.5, True, float("nan"), b"NREL", ["NREL"]])
def test_cost_basis_must_be_text(bad):
    with pytest.raises(TypeError):
        ets.energy_tech_screen(wacc=0.07, cost_basis=bad, **_PLANT)


def test_trl_note_does_not_credit_a_caller_citation():
    note = ets.energy_tech_screen(wacc=0.07, trl=6, **_PLANT)["trl_risk_note"]
    assert "the caller cites" not in note
    assert "assumed to be on the DOE technology readiness scale" in note
    assert "DOE G 413.3-4A, TRL 1 to 9" in note
    assert "the source of the level is not established" in note


@pytest.mark.parametrize(
    "override",
    [
        {"technology": float("nan")},
        {"technology": None},
        {"trl": np.True_},
        {"trl": True},
        {"trl": 6.5},
        {"trl": float("nan")},
        {"trl": "6"},
        {"capacity_factor_range": (True, 0.5)},
        {"wacc_range": (np.False_, 0.09)},
        {"wacc_range": (0.05, 0.09 + 0j)},
        {"capacity_factor_range": (None, 0.5)},
    ],
)
def test_screen_refuses_non_real_and_boolean_inputs(override):
    kw = dict(_PLANT, wacc=0.07)
    kw.update(override)
    with pytest.raises((TypeError, ValueError)):
        ets.energy_tech_screen(**kw)


def test_screen_accepts_numpy_integer_inputs_on_the_limits():
    out = ets.energy_tech_screen(
        technology="reference case", capacity_factor=np.float64(1.0), capex_usd_per_kw=np.int32(1000),
        fixed_om_usd_per_kw_yr=np.int32(20), variable_om_usd_per_mwh=np.int64(2),
        fuel_usd_per_mwh=np.int32(0), wacc=np.int32(0), life_years=np.int32(30),
        trl=np.int32(9), wacc_range=(0, 0.1 * 3),
    )
    assert out["trl"] == 9
    assert ets.energy_tech_screen(wacc=0.07, trl=np.int64(1), **_PLANT)["trl"] == 1
    # i = 0, CF 1: 1000 / 30 / 8.76 + 20 / 8.76 + 2.
    assert math.isclose(out["lcoe_usd_per_mwh"], 1000 / 30 / 8.76 + 20 / 8.76 + 2, rel_tol=1e-12)


def test_decimal_wind_costs():
    from decimal import Decimal

    costs = map(Decimal, ("1000", "20", "2", "0"))
    row = ets.energy_tech_screen("wind", 0.4, *costs, 0.07, 30)
    assert row["lcoe_usd_per_mwh"] == pytest.approx((0.0805864 * 1000 + 20) / 3.504 + 2)
