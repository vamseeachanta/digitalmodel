"""#4276 item 50: power-law remaining life in the module's own convention.

Convention (documented in remaining_life and pinned by
test_exponent_one_equals_linear_exactly): k is the rate one year after inspection
in inches/year, rate(t) = k * (t / (1 year))^(n-1). With numerical t in years
from inspection, cumulative loss in inches is (k / n) * t^n, and n = 1 is
linear. The margin is consumed at t = (n * margin / k)^(1/n).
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


def test_scaled_power_law_two_year_boundary():
    # (2**-1014 / 1024) * 2**1024 = 1.000 in, without forming 2**1024.
    assert _years(1.000, 0.000, 2**-1014, 1024) == pytest.approx(2.0, rel=1e-14)


def test_unrepresentable_power_law_life_raises_value_error():
    # (0.01 * 0.100 / 1e-7)**100 = 10000**100 = 1e400 years.
    with pytest.raises(ValueError, match="remaining_years.*finite float range"):
        _years(0.100, 0.000, 1e-7, 0.01)


def test_forward_constructed_four_year_life():
    # k = 3/32 in/yr at one year after inspection, n = 1.5.
    # Loss at four years = (k/n) * 4**1.5 = (1/16) * 8 = 0.500 in.
    assert _years(0.800, 0.300, 3/32, 1.5) == pytest.approx(4.0, rel=1e-14)


def test_forward_constructed_four_year_dates():
    result = remaining_life(0.800, 0.300, 3/32, model="power_law",
                            power_law_exponent=1.5, reference_date=REF)
    # Inherited calendar: 4 * 365 = 1460 days. half_life_date uses half
    # the remaining TIME (2 * 365 = 730 days), not half the consumed wall.
    assert (date.fromisoformat(result["inspection_date"]) - REF).days == 1460
    assert (date.fromisoformat(result["half_life_date"]) - REF).days == 730


@pytest.mark.parametrize("bad", [math.nan, math.inf, -math.inf])
@pytest.mark.parametrize("field", ["t_current", "t_minimum", "corrosion_rate_in_per_yr"])
def test_nonfinite_linear_inputs_rejected(field, bad):
    args = dict(t_current=0.400, t_minimum=0.300, corrosion_rate_in_per_yr=0.001)
    args[field] = bad
    with pytest.raises(ValueError, match=field):
        remaining_life(**args, reference_date=REF)


def test_finite_linear_life_beyond_calendar():
    result = remaining_life(1.000, 0.000, 1e-10, reference_date=REF)
    assert result["remaining_years"] == 1e10
    assert result["inspection_date"] is None
    assert result["half_life_date"] is None


@pytest.mark.parametrize("model", ["linear", "power_law"])
@pytest.mark.parametrize("field", ["t_current", "t_minimum", "corrosion_rate_in_per_yr"])
@pytest.mark.parametrize("bad", [None, "", []])
def test_empty_numeric_inputs_raise_value_error(model, field, bad):
    args = dict(t_current=0.400, t_minimum=0.300, corrosion_rate_in_per_yr=0.001)
    args[field] = bad
    with pytest.raises(ValueError, match=field):
        remaining_life(**args, model=model)


@pytest.mark.parametrize("bad", [None, "", []])
def test_empty_power_law_exponent_raise_value_error(bad):
    with pytest.raises(ValueError, match="power_law_exponent"):
        _years(0.400, 0.300, 0.001, bad)


@pytest.mark.parametrize("model", ["linear", "power_law"])
@pytest.mark.parametrize("field", ["t_current", "t_minimum"])
def test_negative_wall_rejected(model, field):
    args = dict(t_current=0.400, t_minimum=0.300, corrosion_rate_in_per_yr=0.001)
    args[field] = -0.100
    with pytest.raises(ValueError, match=field):
        remaining_life(**args, model=model)


@pytest.mark.parametrize("model", ["linear", "power_law"])
@pytest.mark.parametrize("rate", [0.0, -0.001])
def test_nonpositive_rate_rejected_for_both_models(model, rate):
    with pytest.raises(ValueError, match="corrosion_rate_in_per_yr"):
        remaining_life(0.400, 0.300, rate, model=model)


@pytest.mark.parametrize("n", [0.01, 1.0, 1024.0])
def test_zero_margin_with_extreme_exponents(n):
    result = remaining_life(0.300, 0.300, 2**-1014, model="power_law",
                            power_law_exponent=n, reference_date=REF)
    assert result["remaining_years"] == 0.0
    assert result["inspection_date"] == REF.isoformat()
    assert result["half_life_date"] == REF.isoformat()


@pytest.mark.parametrize("days, expected", [(1460.75, 1460), (1459.9999999, 1459)])
def test_fractional_day_projection_still_truncates(days, expected):
    result = remaining_life(days / 365, 0.0, 1.0, reference_date=REF)
    assert (date.fromisoformat(result["inspection_date"]) - REF).days == expected
    assert (date.fromisoformat(result["half_life_date"]) - REF).days == expected // 2


@pytest.mark.parametrize("model", ["linear", "power_law"])
def test_life_one_float_below_two_years_truncates(model):
    margin = math.nextafter(2.0, 0.0)
    result = remaining_life(margin, 0.0, 1.0, model=model, reference_date=REF)
    assert result["remaining_years"] == margin
    assert (date.fromisoformat(result["inspection_date"]) - REF).days == 729
    assert (date.fromisoformat(result["half_life_date"]) - REF).days == 364


def test_exact_one_year_at_small_exponent():
    n = 1e-18
    # At one year the loss equals k/n for every positive exponent.
    assert _years(0.5, 0.0, n / 2, n) == 1.0


def test_near_unit_ratio_at_small_exponent():
    step = 2.0**-52
    k = step**2
    n = k * (1 + step)
    # (1 + step) * (1 - step) differs from one by less than a float ULP.
    expected = math.exp(math.log1p(-step**2) / n)
    assert _years(1 - step, 0.0, k, n) == pytest.approx(expected, rel=1e-15, abs=0.0)


def test_integer_margin_preserves_near_unit_ratio():
    n = 2.0**-53
    # n * margin / k is exactly 1 + n with integer thickness inputs.
    expected = math.exp(math.log1p(n) / n)
    assert _years(2**53 + 1, 0, 1, n) == pytest.approx(expected, rel=1e-15, abs=0.0)


def test_forward_constructed_nine_year_life_and_dates():
    # At nine years, t**1.5 = 27 and (k/n) * 27 = 27/256 inches.
    result = remaining_life(
        27 / 256, 0.0, 3 / 512, model="power_law",
        power_law_exponent=1.5, reference_date=REF,
    )
    assert result["remaining_years"] == 9.0
    assert (date.fromisoformat(result["inspection_date"]) - REF).days == 3285
    assert (date.fromisoformat(result["half_life_date"]) - REF).days == 1642


@pytest.mark.parametrize("model", ["", None, "exponential"])
def test_invalid_model_rejected_at_zero_wall(model):
    with pytest.raises(ValueError, match="Unknown model"):
        remaining_life(0.0, 0.300, 0.001, model=model)


@pytest.mark.parametrize("model, n, rate", [
    ("linear", 1.0, 1e-320), ("power_law", 1.0, 1e-320),
    ("power_law", 0.001, 1e10),
])
def test_unrepresentable_life_boundaries(model, n, rate):
    with pytest.raises(ValueError, match="remaining_years.*finite float range"):
        remaining_life(1.0, 0.0, rate, model=model, power_law_exponent=n)
