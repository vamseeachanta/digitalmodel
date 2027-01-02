# ABOUTME: Review of fdp_summary for the field_development module report (#7104).
# ABOUTME: Comparison mode names each host's basis, IRR reason and discount rate.
from dataclasses import replace

import pytest

from digitalmodel.field_development.economics import FiscalRegime
from digitalmodel.field_development.fdp_summary import render_fdp_summary
from digitalmodel.field_development.workflow import (
    FieldDevelopmentSpec,
    compare_concepts,
    evaluate_field_development,
)


@pytest.fixture
def spec():
    return FieldDevelopmentSpec(
        field_name="Test Deepwater Alpha",
        water_depth_m=1500.0,
        reservoir_size_mmbbl=300.0,
        production_capacity_bopd=80_000.0,
        oil_price_usd_per_bbl=70.0,
        discount_rate=0.10,
        fiscal_regime=FiscalRegime.US,
        field_life_years=25,
    )


def _with_metrics(res, **changes):
    econ = replace(res.economics, metrics=replace(res.economics.metrics, **changes))
    return replace(res, economics=econ)


def test_comparison_basis_names_every_host(spec):
    # Each host's basis states its own host ("Spar at 1500 m"); before, only
    # the first host's basis was printed under a table of three hosts.
    comp = compare_concepts(spec, top_n=3)
    md = render_fdp_summary(comp)
    for r in comp.results:
        assert r.economics.basis in md
        assert f"- CAPEX source ({r.evaluated_host}): {r.economics.costs.capex_source}" in md


def test_comparison_irr_cell_gives_failure_reason(spec):
    comp = compare_concepts(spec, top_n=2)
    comp.results[0] = _with_metrics(
        comp.results[0], irr=None, irr_error="IRR calculation failed: no rate gives a net present value of zero"
    )
    md = render_fdp_summary(comp)
    assert "n/a (IRR calculation failed: no rate gives a net present value of zero)" in md


def test_comparison_npv_header_states_discount_rate(spec):
    md = render_fdp_summary(compare_concepts(spec, top_n=2))
    assert "| Host | CAPEX (USD MM) | NPV at 10.0% (USD MM) | IRR | Payback (years) |" in md


def test_comparison_with_mixed_discount_rates_gives_rate_per_row(spec):
    comp = compare_concepts(spec, top_n=2)
    comp.results[1] = _with_metrics(comp.results[1], discount_rate=0.08)
    md = render_fdp_summary(comp)
    assert "| Host | Discount rate | CAPEX (USD MM) | NPV (USD MM) | IRR | Payback (years) |" in md
    assert f"| {comp.results[1].evaluated_host} | 8.0% |" in md


def test_single_result_discloses_other_zero_npv_rates(spec):
    # select_internal_rate keeps the one rate at or above zero and returns the
    # others in irr_other (#5235); the summary must not show one rate alone.
    res = _with_metrics(evaluate_field_development(spec), irr=0.125, irr_other=[-0.5], irr_error=None)
    md = render_fdp_summary(res)
    assert "| IRR | 12.5% (other rates with zero NPV: -50.0%) |" in md
