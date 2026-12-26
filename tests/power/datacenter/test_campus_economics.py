"""Tests for the AI campus NPV and IRR model."""

from __future__ import annotations

from dataclasses import replace
from pathlib import Path

import pytest

from digitalmodel.power.datacenter import campus_economics as ce

# Copy of the cited worldenergydata table, so the published results are pinned here.
INPUTS = Path(__file__).parent / "data" / "ai_campus_economics_inputs.csv"


@pytest.fixture(scope="module")
def inputs():
    return ce.load_inputs(INPUTS)


@pytest.fixture(scope="module")
def base(inputs):
    return ce.base_case(inputs)


def simple(**changes) -> ce.CampusEconomics:
    """100 spent in year 1, 60 a year in years 2 and 3, no tax."""
    values = dict(
        it_mw=1, facility_rate_mm_per_mw=40, it_rate_mm_per_mw=60, revenue_mm_per_mw_year=70,
        pue=1, utilisation=0, power_usd_per_mwh=0, other_opex_mm_per_mw_year=10,
        facility_phasing=(1.0,), block_shares=(1.0,), block_start_years=(1,),
        it_life_years=2, it_generations=1, tax_rate=0, expensed_fraction=1, amortisation_years=1,
    )
    return ce.CampusEconomics(**{**values, **changes})


def test_simple_case_by_hand():
    flows = ce.cash_flows(simple()).net
    assert flows == pytest.approx([-100, 60, 60])
    # Mid-year: -100/1.1^0.5 + 60/1.1^1.5 + 60/1.1^2.5
    assert ce.npv(flows, 0.10) == pytest.approx(3.9407, abs=1e-3)
    # 100 (1+r)^2 = 60 (1+r) + 60 gives r = 0.130662
    assert ce.irr(flows) == pytest.approx(0.130662, abs=1e-6)
    assert ce.payback_year(flows) == pytest.approx(2 + 40 / 60)


def test_immediate_expensing_taxes_the_state_like_a_partner():
    """With full expensing and no deferral the state takes 21 % of every flow, so the IRR is unchanged."""
    before = ce.cash_flows(simple())
    after = ce.cash_flows(simple(tax_rate=0.21))
    assert after.net == pytest.approx([0.79 * x for x in before.net])
    assert ce.irr(after.net) == pytest.approx(ce.irr(before.net))


def test_base_case_yearly_amounts(base):
    f = ce.cash_flows(base)
    assert len(f.net) == 19
    assert sum(f.facility_capex) == pytest.approx(15_000)
    assert sum(f.it_capex) == pytest.approx(90_000)
    assert [y + 1 for y, x in enumerate(f.it_capex) if x] == [3, 4, 8, 9, 13, 14]
    # First power at the start of year 4, full load from year 5.
    assert f.revenue[:5] == pytest.approx([0, 0, 0, 4_850, 9_700])
    # 1 GW x 1.2 x 8,760 h x 0.8 x USD 85.1 per MWh
    assert f.power[4] == pytest.approx(715.66, abs=0.01)
    assert f.other_opex[4] == pytest.approx(309)
    # All capital is deducted by the end.
    profit = sum(f.revenue) - sum(f.power) - sum(f.other_opex) - 105_000
    assert sum(f.tax) == pytest.approx(0.21 * profit)


def test_published_results(inputs):
    r = ce.run(inputs)
    got = r["base"]["npv_usd_bn"]
    assert [round(got[k], 1) for k in ("8%", "10%", "12%")] == [-4.1, -6.6, -8.4]
    assert r["base"]["irr"] == pytest.approx(0.0565, abs=5e-4)
    assert r["breakeven_revenue_mm_per_mw_year"]["8%"] == pytest.approx(10.47, abs=0.01)
    assert r["late_2026_prices"]["irr"] == pytest.approx(0.150, abs=5e-4)
    assert r["landlord"]["irr"] == pytest.approx(0.063, abs=5e-4)


def test_breakeven_and_irr_agree(base):
    for rate in (0.08, 0.12):
        c = replace(base, revenue_mm_per_mw_year=ce.breakeven_revenue(base, rate))
        flows = ce.cash_flows(c).net
        assert ce.npv(flows, rate) == pytest.approx(0, abs=1e-6)
        assert ce.irr(flows) == pytest.approx(rate, abs=1e-9)


def test_delay_moves_income_and_not_facility_spend(base):
    now, late = ce.cash_flows(base), ce.cash_flows(replace(base, delay_years=1))
    assert late.facility_capex[:4] == now.facility_capex[:4]
    assert late.revenue[1:] == pytest.approx(now.revenue)
    assert late.it_capex[1:] == pytest.approx(now.it_capex)


def test_delay_with_it_already_bought_loses_a_year_of_income(base):
    now = ce.cash_flows(base)
    late = ce.cash_flows(replace(base, delay_years=1, delay_it_already_bought=True))
    assert late.it_capex == pytest.approx(now.it_capex)
    assert len(late.net) == len(now.net)
    assert sum(now.revenue) - sum(late.revenue) == pytest.approx(9_700)


def test_sensitivity_order_unfavourable_first(base):
    reference = ce.npv(ce.cash_flows(base).net, 0.08)
    for name, cases in ce.sensitivity(base).items():
        worth = [ce.npv(ce.cash_flows(c).net, 0.08) for c in cases]
        assert worth[0] < reference, name
        if len(worth) == 2:
            assert worth[1] > reference, name


def test_list_inputs_with_one_value_stay_lists(tmp_path):
    """One block, one construction year and one discount rate are valid inputs."""
    single = {"facility_phasing": "1", "block_shares": "1", "block_start_years": "3", "discount_rates": "0.08"}
    lines = []
    for line in INPUTS.read_text(encoding="utf-8").splitlines():
        key, _, rest = line.partition(",")
        lines.append(f"{key},{single[key]},{rest.partition(',')[2]}" if key in single else line)
    table = tmp_path / "inputs.csv"
    table.write_text("\n".join(lines) + "\n", encoding="utf-8")

    x = ce.load_inputs(table)
    assert {key: x[key] for key in single} == {
        "facility_phasing": (1.0,), "block_shares": (1.0,),
        "block_start_years": (3.0,), "discount_rates": (0.08,),
    }
    assert ce.base_case(x).block_start_years == (3,)
    assert list(ce.run(x)["base"]["npv_usd_bn"]) == ["8%"]


def test_irr_edge_cases():
    assert ce.irr([-100, 10]) is None
    assert ce.irr([-100, 90]) == pytest.approx(-0.10)
    with pytest.raises(ValueError, match="more than one"):
        ce.irr([-100, 230, -132])


@pytest.mark.parametrize(
    "bad",
    [
        {"facility_phasing": (0.5, 0.4)},
        {"pue": 0.9},
        {"tax_rate": float("nan")},
        {"block_start_years": (0,)},
        {"it_life_years": 0},
        {"delay_years": 2, "delay_it_already_bought": True},
    ],
)
def test_bad_inputs_are_rejected(bad):
    with pytest.raises(ValueError):
        simple(**bad)


def test_distinct_discount_rates(inputs):
    report = ce.run(dict(inputs, discount_rates=(.08, .084)))
    # Sum the annual net flows discounted at mid-year in the cited CSV case.
    assert report["base"]["npv_usd_bn"] == pytest.approx({"8%": -4.146404, "8.4%": -4.704629})
    for case in (report, report["late_2026_prices"]):
        assert set(case["breakeven_revenue_mm_per_mw_year"]) == {"8%", "8.4%"}


@pytest.mark.parametrize("key", [
    "it_life_years", "it_generations", "amortisation_years", "block_start_years", "lng_contract_years",
])
def test_fractional_years_rejected(inputs, key):
    value = (3.5, 4) if key == "block_start_years" else 4.5
    with pytest.raises(ValueError, match=key):
        ce.run({**inputs, key: value})


def test_nonfinite_breakeven(base):
    with pytest.raises(ValueError, match="finite"):
        ce.breakeven_revenue(base, float("nan"))
    with pytest.raises(ValueError, match="finite"):
        ce._bisect(lambda x: float("nan") if x == 0 else x, -1, 1)


def test_later_contract_sensitivity_scales_current_factor(base):
    case = replace(base, later_revenue_factor=.7)
    adverse, = ce.sensitivity(case)["Later contracts, 20 % lower"]
    assert ce.cash_flows(adverse).revenue[-1] == pytest.approx(4850 * .7 * .8)


def test_irr_stays_inside_requested_interval():
    # 110 / 100 - 1 = 10%.
    assert ce.irr([-100, 110], 0, .096) is None
    assert ce.irr([-100, 110], 0, .10) == pytest.approx(.10)
