"""Three-parameter Weibull fit of response peaks by the method of moments.

A common screening step for the most probable extreme of a simulated response
(line tension, stress) is to take the largest peaks of a time history, subtract
a threshold (location) and fit a two-parameter Weibull distribution to the
exceedances by matching their mean and standard deviation.

For a Weibull variable ``X = location + scale * E**(1/shape)`` (``E`` unit
exponential) the raw moments of the exceedance ``Y = X - location`` are

    E[Y]   = scale * Gamma(1 + 1/shape)
    E[Y^2] = scale^2 * Gamma(1 + 2/shape)

so the shape solves

    lnGamma(1 + 2/k) - 2 lnGamma(1 + 1/k) = ln(1 + (s/m)^2) = ln(m^2 + s^2) - 2 ln m

where ``m`` and ``s`` are the sample mean and population standard deviation of
the exceedances. The scale follows from the mean, and quantiles from the
inverse distribution ``x_p = location + scale * (-ln(1 - p))**(1/k)``; the
median is ``location + scale * (ln 2)**(1/k)``.

For minima (e.g. the lowest tension) apply the same functions to the negated
values and negate the result.

References:
    Johnson, Kotz and Balakrishnan, Continuous Univariate Distributions,
    Vol. 1, 2nd ed. (1994), ch. 21 (Weibull moments and method of moments).
    DNV-RP-C205 (2010), 3.5.11 (extreme value estimation from peaks).
"""

from __future__ import annotations

import math
from collections.abc import Sequence
from dataclasses import dataclass

__all__ = [
    "WeibullMomentFit",
    "exceedances_over_threshold",
    "population_mean_std",
    "weibull_log_moment_target",
    "weibull_shape_residual",
    "solve_weibull_shape",
    "weibull_scale_from_mean",
    "weibull_mean",
    "weibull_quantile",
    "weibull_median",
    "fit_weibull_moments_over_threshold",
]


def _finite(name: str, value: float) -> float:
    value = float(value)
    if not math.isfinite(value):
        raise ValueError(f"{name} must be finite, got {value}")
    return value


def _positive(name: str, value: float) -> float:
    value = _finite(name, value)
    if value <= 0:
        raise ValueError(f"{name} must be > 0, got {value}")
    return value


def exceedances_over_threshold(values: Sequence[float], threshold: float) -> list[float]:
    """Return ``value - threshold`` for each value (no filtering)."""
    threshold = _finite("threshold", threshold)
    return [_finite("value", v) - threshold for v in values]


def population_mean_std(values: Sequence[float]) -> tuple[float, float]:
    """Arithmetic mean and population (divide by n) standard deviation."""
    data = [_finite("value", v) for v in values]
    if not data:
        raise ValueError("at least one value is required")
    n = len(data)
    mean = math.fsum(data) / n
    var = math.fsum((v - mean) ** 2 for v in data) / n
    return mean, math.sqrt(var)


def weibull_log_moment_target(mean: float, std: float) -> float:
    """Right-hand side ``ln(m^2 + s^2) - 2 ln m`` = ``ln(1 + CV^2)``."""
    mean = _positive("mean", mean)
    std = _finite("std", std)
    if std < 0:
        raise ValueError("std must be >= 0")
    return math.log(mean**2 + std**2) - 2.0 * math.log(mean)


def weibull_shape_residual(shape: float, mean: float, std: float) -> float:
    """``lnG(1+2/k) - 2 lnG(1+1/k) - ln(m^2+s^2) + 2 ln m``; zero at the moment fit."""
    shape = _positive("shape", shape)
    mean = _positive("mean", mean)
    return (
        math.lgamma(1.0 + 2.0 / shape)
        - 2.0 * math.lgamma(1.0 + 1.0 / shape)
        - math.log(mean**2 + std**2)
        + 2.0 * math.log(mean)
    )


def solve_weibull_shape(
    mean: float, std: float, *, lower: float = 0.05, upper: float = 100.0, tol: float = 1e-13
) -> float:
    """Solve the moment equation for the shape by bisection.

    The left side decreases monotonically with the shape, so the root is
    unique when it lies inside ``[lower, upper]``.
    """
    std = _finite("std", std)
    if std <= 0:
        raise ValueError("std must be > 0 for a finite shape")
    f_lo = weibull_shape_residual(lower, mean, std)
    f_hi = weibull_shape_residual(upper, mean, std)
    # Cancellation in the log moments can leave a few ulps at an exact root.
    if abs(f_lo) <= 1e-14:
        return lower
    if abs(f_hi) <= 1e-14:
        return upper
    if f_lo * f_hi > 0:
        raise ValueError("shape root not bracketed; widen [lower, upper]")
    lo, hi = lower, upper
    for _ in range(300):
        mid = 0.5 * (lo + hi)
        f_mid = weibull_shape_residual(mid, mean, std)
        if f_mid == 0.0 or (hi - lo) < tol * max(1.0, mid):
            return mid
        if (f_mid > 0) == (f_lo > 0):
            lo, f_lo = mid, f_mid
        else:
            hi = mid
    return 0.5 * (lo + hi)


def weibull_scale_from_mean(mean: float, shape: float) -> float:
    """Scale ``= mean / Gamma(1 + 1/shape)`` (mean of the exceedances, > 0)."""
    _positive("shape", shape)
    return _positive("mean", mean) / math.gamma(1.0 + 1.0 / shape)


def weibull_mean(scale: float, shape: float, location: float = 0.0) -> float:
    """Mean ``location + scale * Gamma(1 + 1/shape)``."""
    _positive("shape", shape)
    return _finite("location", location) + _positive("scale", scale) * math.gamma(1.0 + 1.0 / shape)


def weibull_quantile(p: float, scale: float, shape: float, location: float = 0.0) -> float:
    """Value with non-exceedance probability ``p``."""
    p = _finite("p", p)
    if not 0.0 <= p < 1.0:
        raise ValueError("p must be in [0, 1)")
    _positive("shape", shape)
    return _finite("location", location) + _positive("scale", scale) * (-math.log1p(-p)) ** (1.0 / shape)


def weibull_median(scale: float, shape: float, location: float = 0.0) -> float:
    """Median ``location + scale * (ln 2)**(1/shape)``."""
    _positive("shape", shape)
    return _finite("location", location) + _positive("scale", scale) * math.log(2.0) ** (1.0 / shape)


@dataclass(frozen=True)
class WeibullMomentFit:
    """Result of a method-of-moments fit over a threshold."""

    location: float
    mean_exceedance: float
    std_exceedance: float
    shape: float
    scale: float
    median: float

    @property
    def mean(self) -> float:
        """Mean of the fitted three-parameter distribution."""
        return self.location + self.mean_exceedance


def fit_weibull_moments_over_threshold(
    values: Sequence[float], threshold: float
) -> WeibullMomentFit:
    """Fit ``values`` (e.g. the largest peaks) above ``threshold`` (the location).

    Every value must be at or above ``threshold``: the fitted distribution has
    no support below its location, so a lower value raises ``ValueError``.
    """
    exceed = exceedances_over_threshold(values, threshold)
    if any(e < 0.0 for e in exceed):
        raise ValueError("all values must be >= threshold (the fitted location)")
    mean, std = population_mean_std(exceed)
    shape = solve_weibull_shape(mean, std)
    scale = weibull_scale_from_mean(mean, shape)
    return WeibullMomentFit(
        location=float(threshold),
        mean_exceedance=mean,
        std_exceedance=std,
        shape=shape,
        scale=scale,
        median=weibull_median(scale, shape, threshold),
    )
