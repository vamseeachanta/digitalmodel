# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Annual-maxima GEV fits and conditional Hs/Tp IFORM screening contours.

References (all opened 2026-11-13)
----------------------------------
S1: Gilleland and Katz (2016), extRemes 2.0, JSS 72(8), section 2,
pp. 3-4, equations (2)-(4): GEV CDF, Gumbel limit and return levels.
https://doi.org/10.18637/jss.v072.i08
Paper accessed directly at https://www.jstatsoft.org/article/download/v072i08/1040
S2: SciPy 1.15.3, genextreme Notes: density and opposite shape-sign convention.
https://docs.scipy.org/doc/scipy-1.15.3/reference/generated/scipy.stats.genextreme.html
S3: Haselsteiner et al. (2021), A benchmarking exercise for environmental
contours, preprint 19 January: Table 1 (IFORM radius Phi^-1(1-alpha));
section 2.1 (conditional-model Rosenblatt mapping from normal space).
https://www.lancaster.ac.uk/~jonathan/CntCmp21.pdf
S4: Haselsteiner et al. (2019), OMAE2019-96523, Baseline results: models &
contours, Methods (p. 6), and Table 2 header (p. 8): Weibull marginal and
conditional lognormal with mu(h)=a0+a1*h**a2, sigma(h)=b0+b1*exp(b2*h).
https://ahaselsteiner.github.io/assets/pdf/OMAE2019-96523_ABechmarkingExerciseOnEstimatingExtremeEnvironmentalConditions.pdf
S4 models zero-upcrossing period; this API uses the same form for peak period
with caller-supplied coefficients fitted to that period. No coefficients from
the paper are embedded. Winterstein et al. (1993), ICOSSAR-93, originated IFORM.

GEV shape xi is -scipy's c: positive xi has a heavy upper tail. Annual maxima
must represent independent, stationary, comparable annual blocks. Small-sample
MLEs can be unstable, especially below 15 maxima. The KS statistic is descriptive
against the fitted CDF, not a calibrated significance test. IFORM's alpha is a
per-sea-state marginal exceedance probability, not total probability outside
the contour. These calculations do not qualify a site's design conditions.

Degenerate GEV fits (issue #9766), derived here from the S2 density
f = t**(-1/xi - 1) * exp(-t**(-1/xi)) / scale, t = 1 + xi * (x - loc) / scale:

- Lower-endpoint ridge (xi > 0). Hold xi, put loc on the sample minimum,
  held exactly by k values, and let scale tend to zero. Each of the k values
  contributes -log(scale) - 1; each of the other n - k values contributes
  (1/xi) * log(scale) + O(1). The log-likelihood is therefore
  log(scale) * ((n - k) / xi - k) + O(1), which grows without bound when
  xi > (n - k) / k. A fit with such a shape is not a likelihood maximum: a
  higher likelihood exists next to the degenerate limit. Tied minima (for
  example rounded values) lower the threshold from n - 1 (k = 1) into the
  range the optimizer searches. ``fit_gev`` refuses a fit with
  xi > (n - k) / k. Near-tied minima keep the likelihood bounded but can
  still pull the fit onto a large shape set by the tie spacing; such fits
  have shown xi >= 1 and carry the warning below.
- xi >= 1: the mean of the fitted GEV is infinite, because the upper tail of
  the density decays as x**(-1/xi - 1). ``fit_gev`` returns such a fit with a
  warning in ``GEVFit.warnings``.
- xi <= -1: the exponent -1/xi - 1 is zero or positive, so the density does
  not vanish at the upper endpoint loc - scale/xi. For xi < -1 it is
  unbounded there, so placing the endpoint on the sample maximum makes the
  likelihood unbounded; the fit is not a regular likelihood maximum.
  ``fit_gev`` returns it with a warning.
"""

import math
from collections.abc import Sequence
from dataclasses import dataclass, field
from fractions import Fraction

import numpy as np
from scipy.stats import genextreme, kstest, norm

from digitalmodel.common.validate import finite, finite_values
from digitalmodel.common.validate import positive as positive_value


def _finite_array(
    values: object, name: str, shape: tuple[int, ...] | None = None,
) -> np.ndarray:
    """Return a float array of finite reals, refusing booleans, text and masks."""
    result = finite_values(name, values)
    if shape is not None and result.shape != shape:
        raise ValueError(f"{name} must contain finite numbers with shape {shape}")
    return result


def _scalar(value: object, name: str, *, positive: bool = False) -> float:
    """Return a finite real scalar; booleans, text, None and complex raise ValueError."""
    check = positive_value if positive else finite
    try:
        return check(name, value)
    except TypeError as exc:
        raise ValueError(f"{name} must be a finite real number") from exc


def _period(value: float) -> float:
    period = _scalar(value, "return period")
    if period <= 1:
        raise ValueError("return period must be finite and greater than one year")
    return period


@dataclass(frozen=True)
class GEVFit:
    """GEV parameters in input units, sample count and fitted-CDF KS statistic."""

    loc: float
    scale: float
    xi: float
    n: int
    ks_statistic: float
    warnings: tuple[str, ...] = field(default_factory=tuple)

    def __post_init__(self) -> None:
        _scalar(self.loc, "location")
        _scalar(self.scale, "scale", positive=True)
        _scalar(self.xi, "xi")
        n = _scalar(self.n, "sample size")
        if n < 3 or not n.is_integer():
            raise ValueError("sample size must be an integer of at least three")
        ks = _scalar(self.ks_statistic, "KS statistic")
        if not 0 <= ks <= 1:
            raise ValueError("KS statistic must be between zero and one")
        if not isinstance(self.warnings, tuple) or not all(
            isinstance(item, str) for item in self.warnings
        ):
            raise ValueError("warnings must be a tuple of strings")


def fit_gev(annual_maxima: Sequence[float] | np.ndarray) -> GEVFit:
    """Fit GEV by maximum likelihood to at least three annual maxima (S1/S2)."""
    data = _finite_array(annual_maxima, "annual maxima")
    if data.ndim != 1 or data.size < 3:
        raise ValueError("at least three finite annual maxima are required")
    if np.all(data == data[0]):
        raise ValueError("annual maxima must have nonzero variation")
    c, loc, scale = genextreme.fit(data)
    _scalar(loc, "fitted location")
    _scalar(scale, "fitted scale", positive=True)
    _scalar(c, "fitted shape")
    if c != 0:
        # c * (x - loc) peaks at the maximum for c > 0 and the minimum for c < 0.
        x = data.max() if c > 0 else data.min()
        if Fraction(c) * (Fraction(x) - Fraction(loc)) > Fraction(scale):
            raise ValueError("annual maxima lie outside the fitted GEV support")
    xi = float(-c)
    if xi > 0:
        # Lower-endpoint ridge; derivation in the module docstring (#9766).
        n, k = data.size, int(np.count_nonzero(data == data.min()))
        if xi > (n - k) / k:
            raise ValueError(
                f"GEV fit lies on the lower-endpoint likelihood ridge: {k} of {n} "
                f"annual maxima equal the minimum and xi = {xi:.6g} exceeds "
                f"(n - k) / k = {(n - k) / k:.6g}, so the likelihood is unbounded "
                "at this shape; tied minima (for example rounded values) set "
                "this fit, not the sample"
            )
    notes: list[str] = []
    if xi >= 1:
        notes.append(
            f"fitted shape xi = {xi:.6g} >= 1: the fitted GEV has an infinite mean, "
            "and return levels grow very fast with return period; tied or "
            "near-tied minima (for example rounded values) can produce such a fit"
        )
    if xi <= -1:
        notes.append(
            f"fitted shape xi = {xi:.6g} <= -1: the density does not vanish at the "
            "upper endpoint, and for xi < -1 the likelihood is unbounded there, so "
            "the fit is not a regular likelihood maximum"
        )
    ks = kstest(data, "genextreme", args=(c, loc, scale)).statistic
    return GEVFit(
        float(loc), float(scale), xi, int(data.size), float(ks), tuple(notes)
    )


def gev_return_level(fit: GEVFit, return_period_years: float) -> float:
    """Annual quantile with exceedance probability 1/T; exact Gumbel limit (S1)."""
    period = _period(return_period_years)
    log_y = math.log(-math.log1p(-1 / period))
    try:
        if fit.xi == 0:
            level = fit.loc - fit.scale * log_y
        else:
            level = fit.loc + fit.scale * math.expm1(-fit.xi * log_y) / fit.xi
    except OverflowError as exc:
        raise ValueError("return level must be finite") from exc
    return _scalar(level, "return level")


def iform_beta(return_period_years: float, sea_state_hours: float = 3.0) -> float:
    """Normal-space radius for T years of independent sea states (S3 Table 1)."""
    period = _scalar(return_period_years, "return period", positive=True)
    hours = _scalar(sea_state_hours, "sea state hours", positive=True)
    alpha = (hours / (365.25 * 24)) / period
    if not 0 < alpha <= 0.5:
        raise ValueError("sea state duration must imply at least two sea states")
    return float(norm.isf(alpha))


def iform_contour_hs_tp(
    beta: float,
    hs_weibull: tuple[float, float, float],
    tp_lognormal: tuple[tuple[float, float, float], tuple[float, float, float]],
    n_points: int = 72,
) -> tuple[np.ndarray, np.ndarray]:
    """Map a normal circle through the conditional Rosenblatt model (S3/S4).

    Hs parameters are (shape, scale, location). Tp coefficients are
    ((a0, a1, a2), (b0, b1, b2)) for the mean and standard deviation of ln(Tp).
    Hs and Tp retain the caller's units (normally metres and seconds).
    Returns n_points + 1 points, starting at angle zero, with exact closure.
    """
    radius = _scalar(beta, "beta")
    if radius < 0:
        raise ValueError("beta must be finite and nonnegative")
    count = _scalar(n_points, "n_points")
    if count < 4 or not count.is_integer():
        raise ValueError("n_points must be an integer of at least four")
    shape, scale, location = _finite_array(hs_weibull, "Hs Weibull", (3,))
    if shape <= 0 or scale <= 0:
        raise ValueError("Weibull shape and scale must be finite and positive")
    a, b = _finite_array(tp_lognormal, "Tp lognormal coefficients", (2, 3))
    theta = np.linspace(0, 2 * np.pi, int(count) + 1)
    u1, u2 = radius * np.cos(theta), radius * np.sin(theta)
    # logsf evaluates log(Phi(-u1)) without upper-tail cancellation/underflow.
    with np.errstate(over="ignore", invalid="ignore", divide="ignore"):
        hs = location + scale * (-norm.logsf(u1)) ** (1 / shape)
        mu = a[0] + a[1] * hs ** a[2]
        sigma = b[0] + b[1] * np.exp(b[2] * hs)
    if not np.isfinite(hs).all() or np.any(hs < 0):
        raise ValueError("contour Hs must be finite and nonnegative")
    _finite_array(mu, "conditional log-period mean")
    if not np.isfinite(sigma).all() or np.any(sigma <= 0):
        raise ValueError("conditional log-period standard deviation must be finite and positive")
    with np.errstate(over="ignore", invalid="ignore", under="ignore"):
        tp = np.exp(mu + sigma * u2)
    if not np.isfinite(tp).all() or np.any(tp <= 0):
        raise ValueError("contour Tp must be finite and positive")
    hs[-1], tp[-1] = hs[0], tp[0]
    return hs, tp
