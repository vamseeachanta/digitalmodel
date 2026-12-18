"""Pitting-rate selector regression cases from corrosion audit item 48."""

import pytest

from digitalmodel.cathodic_protection.corrosion_rate import pitting_rate_estimate


@pytest.mark.parametrize("selector", ["p90", "P90", " P90 "])
def test_p90_rate_and_20_year_penetration(selector):
    rate_mm_yr = pitting_rate_estimate(0.200, pitting_factor=3, confidence_level=selector)
    assert rate_mm_yr == pytest.approx(1.000)
    assert rate_mm_yr * 20 == pytest.approx(20.000)


# 0.200 mm/yr general rate, caller factor 3: mean 0.200 x 3 = 0.600; maximum
# 0.200 x 3 x 10/3 = 2.000. The maximum endpoint (effective factor 10, the top
# of the docstring's former "8.0-10.0") is a legacy assumption: no cited basis
# is in the repository or its wiki. It is the factor_adjustment value in
# corrosion_rate.py at 7127f474, main before #4376; history before the
# 2026-11-22 lean reset is archived.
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
    # The message echoes the value received (#4349 leftover from #4376).
    assert f"got {selector!r}" in str(exc_info.value)
