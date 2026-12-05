"""Pitting-rate selector regression cases from corrosion audit item 48."""

import pytest

from digitalmodel.cathodic_protection.corrosion_rate import pitting_rate_estimate


@pytest.mark.parametrize("selector", ["p90", "P90", " P90 "])
def test_p90_rate_and_20_year_penetration(selector):
    rate_mm_yr = pitting_rate_estimate(0.200, pitting_factor=3, confidence_level=selector)
    assert rate_mm_yr == pytest.approx(1.000)
    assert rate_mm_yr * 20 == pytest.approx(20.000)


@pytest.mark.parametrize(
    ("selector", "expected_mm_yr"),
    [("mean", 0.600), ("MEAN", 0.600), ("maximum", 2.000), ("Maximum", 2.000)],
)
def test_mean_and_maximum_rates(selector, expected_mm_yr):
    rate_mm_yr = pitting_rate_estimate(0.200, pitting_factor=3, confidence_level=selector)
    assert rate_mm_yr == pytest.approx(expected_mm_yr)


def test_omitted_selector_uses_mean():
    assert pitting_rate_estimate(0.200, pitting_factor=3) == pytest.approx(0.600)


@pytest.mark.parametrize(
    "selector",
    ["unknown", "", "   ", None, 90, []],
    ids=["unknown", "empty", "spaces", "none", "integer", "list"],
)
def test_invalid_selector_names_allowed_values(selector):
    with pytest.raises(ValueError) as exc_info:
        pitting_rate_estimate(0.200, pitting_factor=3, confidence_level=selector)
    for allowed in ("mean", "p90", "maximum"):
        assert allowed in str(exc_info.value)
    assert f"got {selector!r}" in str(exc_info.value)
