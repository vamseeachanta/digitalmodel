"""#4276 item 50: power-law remaining life in the module's own convention.

Convention (documented in remaining_life and pinned by
test_power_law_exponent_1_matches_linear): rate(t) = k * t^(n-1) in inches per
year, t in years from inspection, so cumulative loss is (k / n) * t^n and n = 1
is the linear model. The margin is consumed at t = (n * margin / k)^(1/n).
"""

import math
from datetime import date

import pytest

from digitalmodel.asset_integrity.rsf_calculations import remaining_life

REF = date(2026, 12, 5)


def _years(t_current, t_minimum, k, n):
    return remaining_life(t_current, t_minimum, k, model="power_law",
                          power_law_exponent=n, reference_date=REF)["remaining_years"]


@pytest.mark.parametrize(("n", "expected"), [
    (2.0, math.sqrt(2 * 0.100 / 0.001)),      # 14.142136 years
    (1.5, (1.5 * 0.100 / 0.001) ** (1 / 1.5)),  # 28.231081 years
    (3.0, (3 * 0.100 / 0.001) ** (1 / 3)),      # 6.694330 years
])
def test_closed_form_life(n, expected):
    # Audit inputs: 0.400 in measured, 0.300 in required, k = 0.001 in/yr.
    assert _years(0.400, 0.300, 0.001, n) == pytest.approx(expected, rel=1e-12)


@pytest.mark.parametrize("n", [0.5, 1.0, 1.2, 2.0, 3.0])
def test_life_consumes_exactly_the_margin(n):
    t = _years(0.375, 0.150, 0.010, n)
    assert (0.010 / n) * t**n == pytest.approx(0.375 - 0.150, rel=1e-12)


def test_decelerating_rate_beyond_former_1000_year_cap():
    # n = 0.5: t = (0.5 * 0.1 / 0.001)^2 = 2500 years; the stepping loop stopped at 1000.
    assert _years(0.400, 0.300, 0.001, 0.5) == pytest.approx(2500.0, rel=1e-12)


def test_exponent_one_equals_linear_exactly():
    linear = remaining_life(0.375, 0.150, 0.010, reference_date=REF)
    power = remaining_life(0.375, 0.150, 0.010, model="power_law",
                           power_law_exponent=1.0, reference_date=REF)
    assert power == linear


def test_default_exponent_is_linear():
    linear = remaining_life(0.375, 0.150, 0.010, reference_date=REF)
    power = remaining_life(0.375, 0.150, 0.010, model="power_law", reference_date=REF)
    assert power == linear


def test_zero_margin_gives_zero_life():
    result = remaining_life(0.300, 0.300, 0.001, model="power_law",
                            power_law_exponent=2.0, reference_date=REF)
    assert result["remaining_years"] == 0.0
    assert result["inspection_date"] == REF.isoformat()
    assert result["already_below_minimum"] is False


def test_below_minimum_unchanged():
    result = remaining_life(0.290, 0.300, 0.001, model="power_law", power_law_exponent=2.0)
    assert result["already_below_minimum"] is True
    assert result["remaining_years"] == 0.0


@pytest.mark.parametrize("n", [0.0, -0.5, -1.0, -2.0])
def test_nonpositive_exponent_rejected(n):
    # n <= 0: the loss integral of k * t^(n-1) diverges at t = 0.
    with pytest.raises(ValueError, match="power_law_exponent"):
        _years(0.400, 0.300, 0.001, n)


@pytest.mark.parametrize("bad", [math.nan, math.inf, -math.inf])
@pytest.mark.parametrize("field", ["t_current", "t_minimum", "k", "n"])
def test_nonfinite_power_law_inputs_rejected(field, bad):
    args = {"t_current": 0.400, "t_minimum": 0.300, "k": 0.001, "n": 2.0}
    args[field] = bad
    with pytest.raises(ValueError):
        _years(**args)


def test_dates_beyond_calendar_are_none():
    # n = 0.1: t = (0.1 * 0.1 / 0.001)^10 = 1e10 years.
    result = remaining_life(0.400, 0.300, 0.001, model="power_law",
                            power_law_exponent=0.1, reference_date=REF)
    assert result["remaining_years"] == pytest.approx(1e10, rel=1e-9)
    assert result["inspection_date"] is None
    assert result["half_life_date"] is None


def test_linear_model_unchanged():
    result = remaining_life(0.375, 0.150, 0.010, reference_date=REF)
    assert result["remaining_years"] == pytest.approx(22.5)
    assert result["inspection_date"] == "2049-05-30"
