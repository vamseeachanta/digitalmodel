"""Hand-worked checks of the method-of-moments Weibull fit over a threshold."""

import math

import pytest

from digitalmodel.hydrodynamics.weibull_peaks import (
    exceedances_over_threshold,
    fit_weibull_moments_over_threshold,
    population_mean_std,
    solve_weibull_shape,
    weibull_log_moment_target,
    weibull_mean,
    weibull_median,
    weibull_quantile,
    weibull_scale_from_mean,
    weibull_shape_residual,
)


def test_exponential_case_shape_one():
    # Shape 1 is the exponential: CV = 1, ln(1 + 1) = ln 2 and
    # lnG(3) - 2 lnG(2) = ln 2 - 0 = ln 2, so the residual vanishes.
    assert weibull_log_moment_target(5.0, 5.0) == pytest.approx(math.log(2.0), rel=1e-15)
    assert weibull_shape_residual(1.0, 5.0, 5.0) == pytest.approx(0.0, abs=1e-15)
    assert solve_weibull_shape(5.0, 5.0) == pytest.approx(1.0, rel=1e-10)


def test_rayleigh_case_shape_two():
    # Rayleigh (shape 2) with scale 1: mean = sqrt(pi)/2, var = 1 - pi/4.
    mean = math.sqrt(math.pi) / 2.0
    std = math.sqrt(1.0 - math.pi / 4.0)
    assert solve_weibull_shape(mean, std) == pytest.approx(2.0, rel=1e-10)
    assert weibull_scale_from_mean(mean, 2.0) == pytest.approx(1.0, rel=1e-14)


def test_median_quantile_and_mean():
    # Median of Weibull(scale 10, shape 2) above location 3: 3 + 10 sqrt(ln 2) = 11.32555...
    assert weibull_median(10.0, 2.0, 3.0) == pytest.approx(3.0 + 10.0 * math.sqrt(math.log(2.0)))
    assert weibull_quantile(0.5, 10.0, 2.0, 3.0) == pytest.approx(weibull_median(10.0, 2.0, 3.0))
    # 63.2 % quantile is location + scale for any shape.
    assert weibull_quantile(1.0 - math.exp(-1.0), 10.0, 1.7, 3.0) == pytest.approx(13.0)
    # Mean with shape 1 equals location + scale.
    assert weibull_mean(4.0, 1.0, 2.0) == pytest.approx(6.0)


def test_population_statistics_and_exceedances():
    assert exceedances_over_threshold([5.0, 7.0, 9.0], 5.0) == [0.0, 2.0, 4.0]
    mean, std = population_mean_std([2.0, 4.0, 4.0, 4.0, 5.0, 5.0, 7.0, 9.0])
    assert (mean, std) == (5.0, 2.0)


def test_fit_recovers_moments():
    values = [12.0, 15.0, 11.0, 20.0, 13.5, 16.0]
    fit = fit_weibull_moments_over_threshold(values, 10.0)
    assert weibull_shape_residual(fit.shape, fit.mean_exceedance, fit.std_exceedance) == pytest.approx(0.0, abs=1e-10)
    assert weibull_mean(fit.scale, fit.shape, fit.location) == pytest.approx(fit.mean, rel=1e-12)
    assert fit.mean == pytest.approx(sum(values) / len(values))


def test_invalid_inputs():
    with pytest.raises(ValueError):
        weibull_log_moment_target(-1.0, 1.0)
    with pytest.raises(ValueError):
        weibull_quantile(1.0, 1.0, 1.0)
    with pytest.raises(ValueError):
        solve_weibull_shape(1.0, 0.0)


def test_scale_must_be_positive():
    # scale -10, shape 2, location 3 would give a median of -5.32555, below the support
    for fn in (weibull_median, weibull_mean):
        with pytest.raises(ValueError):
            fn(-10.0, 2.0, 3.0)
        with pytest.raises(ValueError):
            fn(0.0, 2.0, 3.0)
    with pytest.raises(ValueError):
        weibull_quantile(0.5, -10.0, 2.0, 3.0)
    with pytest.raises(ValueError):
        weibull_scale_from_mean(-1.0, 2.0)


def test_fit_rejects_values_below_the_location():
    with pytest.raises(ValueError):
        fit_weibull_moments_over_threshold([9.0, 12.0, 15.0], 10.0)
    # a value exactly at the threshold is an exceedance of zero and is accepted
    fit = fit_weibull_moments_over_threshold([10.0, 12.0, 15.0], 10.0)
    assert fit.shape > 0 and fit.scale > 0
