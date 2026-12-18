# ABOUTME: Tests for the FDP summary renderer.
# ABOUTME: Issue #1741/#1746.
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


def test_single_result_summary(spec):
    res = evaluate_field_development(spec)
    md = render_fdp_summary(res)
    assert "Test Deepwater Alpha" in md
    assert res.concept.selected_host.value in md
    assert "NPV at 10.0%" in md
    assert "Table 2: Cost and financial metrics." in md
    assert "Screening-level" in md


def test_comparison_summary_names_best(spec):
    comp = compare_concepts(spec, top_n=2)
    md = render_fdp_summary(comp, title="FDP")
    assert md.startswith("# FDP: Test Deepwater Alpha")
    assert f"Highest NPV: {comp.best.evaluated_host}" in md
    for r in comp.results:
        assert f"| {r.evaluated_host} |" in md


def test_empty_comparison_rejected():
    from digitalmodel.field_development.workflow import ConceptComparison

    with pytest.raises(ValueError):
        render_fdp_summary(ConceptComparison(results=[]))
