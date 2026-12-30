"""Can two inspection campaigns be compared to each other at all?

Repeat inspection is usually treated as arithmetic: measure a wall, measure it
again later, subtract. That is only valid if both numbers are on the same
scale. When campaigns differ in crew, procedure, instrument or reporting
convention -- which, in practice, they nearly always do -- the difference
between them carries a campaign offset as well as any real metal loss, and the
two are not separable without help.

This module supplies the four calculations that decide whether a differencing
programme can work, before any effort is spent on the differencing itself:

    gauge_from_short_interval   what the measurement scatter actually is,
                                read off repeat readings taken too close
                                together for real degradation
    invariance_family           a demonstration that rate and offset are
                                confounded, and by exactly how much
    reference_set_size          how many stable articles pin the offset to a
                                stated tolerance
    minimum_detectable_rate     the smallest rate a campaign can prove, given
                                that the offset is estimated and not known

The central result is negative and worth stating plainly. For a reading

    y[i][j] = baseline[i] - rate * t[j] + offset[j] + error

the substitution ``rate -> rate + k``, ``offset[j] -> offset[j] + k * t[j]``
leaves every prediction unchanged for any k. Rate and offset are confounded
along a continuous line, so no amount of data at those same campaign dates
identifies the rate. N campaigns supply N-1 independent contrasts against N-1
offsets plus a rate: always one short. The deficiency is structural, and it is
broken only by information from outside -- an offset known to be zero, or
articles known to be stable.

That is why reference articles are not a refinement. They are the thing that
makes the measurement mean anything, and :func:`reference_set_size` prices
them: the count goes as the SQUARE of the measurement scatter, so halving the
scatter quarters the control set. Registering a measurement to a fixed datum,
rather than reporting an extremum found wherever the operator happened to
look, is usually the cheapest way to halve it.

Nothing here is specific to a material, a geometry or a defect mechanism. It
applies to any repeated measurement of the same articles by different parties.
"""

from __future__ import annotations

import math
import statistics as st
from dataclasses import dataclass
from numbers import Integral
from typing import Iterable, Mapping, Sequence

import numpy as np

from digitalmodel.common import validate as _v

__all__ = [
    "GaugeEstimate",
    "InvarianceRow",
    "VarianceBudget",
    "t_quantile_95",
    "gauge_from_short_interval",
    "invariance_family",
    "reference_set_size",
    "minimum_detectable_rate",
    "variance_budget",
]

# Two-sided 95% Student t quantiles, tabulated for every degree of freedom up
# to 30. Control sets are small by nature -- the whole point is that they are
# cheap -- so the normal quantile understates every count derived from them,
# and the count goes as the square of the multiplier.
#
# The table is exhaustive rather than sparse deliberately. Interpolating a
# sparse table by rounding the degrees of freedom UP selects a SMALLER
# quantile, because t falls as df rises, and so silently under-provisions the
# very control set this function exists to size.
_T95: Mapping[int, float] = {
    1: 12.706, 2: 4.303, 3: 3.182, 4: 2.776, 5: 2.571, 6: 2.447, 7: 2.365,
    8: 2.306, 9: 2.262, 10: 2.228, 11: 2.201, 12: 2.179, 13: 2.160, 14: 2.145,
    15: 2.131, 16: 2.120, 17: 2.110, 18: 2.101, 19: 2.093, 20: 2.086,
    21: 2.080, 22: 2.074, 23: 2.069, 24: 2.064, 25: 2.060, 26: 2.056,
    27: 2.052, 28: 2.048, 29: 2.045, 30: 2.042,
}
_Z95 = 1.959964


def t_quantile_95(df: int) -> float:
    """Two-sided 95% Student t quantile.

    Exact to three decimals for one to thirty degrees of freedom, and a
    Cornish-Fisher expansion above that, where it is accurate to better than
    one part in ten thousand. Returns infinity below one degree of freedom,
    because a single article cannot estimate a variance and the caller must
    not be handed a finite number that conceals that.
    """
    if isinstance(df, (bool, np.timedelta64)) or not isinstance(df, Integral):
        raise ValueError("df must be an integer")
    if df < 1:
        return float("inf")
    if df in _T95:
        return _T95[df]
    z, v = _Z95, float(df)
    return (z
            + (z ** 3 + z) / (4.0 * v)
            + (5.0 * z ** 5 + 16.0 * z ** 3 + 3.0 * z) / (96.0 * v ** 2)
            + (3.0 * z ** 7 + 19.0 * z ** 5 + 17.0 * z ** 3 - 15.0 * z) / (384.0 * v ** 3))


@dataclass(frozen=True)
class GaugeEstimate:
    """Measurement scatter read off repeat readings on the same articles.

    ``difference_sd`` is the scatter of campaign-to-campaign DIFFERENCES, which
    is what a differencing programme actually contends with.
    ``single_measurement_sd`` divides it by root two, which additionally
    assumes the two campaigns' errors are equal in size and independent of one
    another. Shared error -- a common calibration, a common operator habit --
    breaks that assumption and makes the single-measurement figure meaningless
    while leaving the difference figure intact. Prefer the difference figure.
    """

    n: int
    mean_difference: float
    mean_ci95: tuple[float, float]
    difference_sd: float
    difference_sd_ci95: tuple[float, float] | None
    single_measurement_sd: float
    offset_established: bool
    note: str = ""

    @property
    def mean_consistent_with_zero(self) -> bool:
        return self.mean_ci95[0] <= 0.0 <= self.mean_ci95[1]


def gauge_from_short_interval(differences: Sequence[float]) -> GaugeEstimate:
    """Estimate measurement scatter from repeats taken too close to degrade.

    Articles measured twice over an interval short enough that real change is
    negligible give the scatter directly. The mean of those differences
    estimates the campaign offset -- but note that finding a non-zero mean is
    not the same as establishing one, and with the handful of articles these
    studies usually rest on, the interval will often contain zero. In that case
    the result BOUNDS an offset rather than demonstrating it, and
    ``offset_established`` says so.

    A short interval makes metal loss negligible. It does not by itself make
    the articles stable: damage, repair or handling between the two looks will
    appear here as scatter. Stability is an assumption to be justified
    separately, never a conclusion of this function.

    The scatter interval assumes independent, normally distributed differences.
    Chi-square quantiles are evaluated at the actual sample degrees of freedom,
    including sample sizes beyond the former lookup table.

    :param differences: first reading minus second, one per article, in
        whatever length unit the caller is working in.
    :raises ValueError: fewer than two articles.
    """
    values = _v.finite_values("differences", differences)
    if values.ndim != 1:
        raise ValueError("differences must be a sequence of readings")
    differences = values.tolist()
    n = len(differences)
    if n < 2:
        raise ValueError("need at least two articles to estimate scatter")
    from scipy.stats import chi2, t

    mean = st.mean(differences)
    sd = st.stdev(differences)
    df = n - 1
    # Rounding a critical value to three decimals can exclude zero.
    half = float(t.ppf(0.975, df)) * sd / math.sqrt(n)
    ci = (mean - half, mean + half)

    # NIST/SEMATECH e-Handbook, online edition accessed 2026-10-19,
    # section 1.3.5.8: SD interval s*sqrt((n-1)/q), with equal tails
    # alpha/2=0.025 and 1-alpha/2=0.975 for 95% confidence. Its chi-square
    # CDF is defined in section 1.3.6.6.6; do not round df to a table row.
    # https://www.itl.nist.gov/div898/handbook/eda/section3/eda358.htm
    # https://www.itl.nist.gov/div898/handbook/eda/section3/eda3666.htm
    q_lower = float(chi2.ppf(0.025, df))
    q_upper = float(chi2.ppf(0.975, df))
    sd_ci = (sd * math.sqrt(df / q_upper), sd * math.sqrt(df / q_lower))

    established = not (ci[0] <= 0.0 <= ci[1])
    return GaugeEstimate(
        n=n,
        mean_difference=mean,
        mean_ci95=ci,
        difference_sd=sd,
        difference_sd_ci95=sd_ci,
        single_measurement_sd=sd / math.sqrt(2.0),
        offset_established=established,
        note=("mean differs from zero" if established else
              "mean is consistent with zero: this bounds an offset, it does "
              "not establish one"),
    )


@dataclass(frozen=True)
class InvarianceRow:
    """One point on the confounded line of rate-and-offset solutions.

    ``reference_minus_campaign_offset[i]`` pairs with ``campaigns[i]`` and is
    the offset DIFFERENCE against the reference campaign, since absolute
    offsets are not knowable. Every row satisfies the observed contrasts by
    construction, which is why no goodness-of-fit field is carried: there is
    nothing to report but an identity.
    """

    assumed_rate: float
    campaigns: tuple[object, ...]
    reference_minus_campaign_offset: tuple[float, ...]


def _finite(name: str, value: object) -> float:
    """Use Python floats for arithmetic, including for fixed-width instrument data."""
    try:
        return _v.finite(name, value)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc


def invariance_family(
    contrasts: Mapping[int, float],
    elapsed: Mapping[int, float],
    rates: Iterable[float],
) -> list[InvarianceRow]:
    """Show that any rate fits, given a suitable set of campaign offsets.

    Each contrast is the mean of (reference reading minus campaign j reading),
    over articles common to both. Under the model in the module docstring,

        contrast[j] = rate * elapsed[j] + (offset[ref] - offset[j])

    so what the returned tuple holds is the DIFFERENCE
    ``offset[ref] - offset[j]``, not campaign j's offset on its own. Only
    differences are knowable: the absolute level is absorbed by the article
    baselines and never appears.

    Every row reproduces the observed contrasts exactly. That is the point --
    a table in which every row fits is a demonstration that the data does not
    choose, not a sensitivity study.

    :param contrasts: campaign key -> mean (reference minus that campaign).
    :param elapsed: campaign key -> time since the reference campaign.
    :raises ValueError: if the two mappings do not cover the same campaigns,
        or if any value is not finite.
    """
    if not isinstance(contrasts, Mapping) or not isinstance(elapsed, Mapping):
        raise ValueError("contrasts and elapsed must be mappings")
    if set(contrasts) != set(elapsed):
        raise ValueError("contrasts and elapsed must cover the same campaigns")
    contrasts = {k: _finite("contrasts", v) for k, v in contrasts.items()}
    elapsed = {k: _finite("elapsed", v) for k, v in elapsed.items()}
    if isinstance(rates, (str, bytes, bytearray)) or not isinstance(rates, Iterable):
        raise ValueError("rates must be an iterable of numbers")
    keys = sorted(contrasts)
    rows = []
    for r in rates:
        r = _finite("rates", r)
        rows.append(InvarianceRow(
            assumed_rate=r,
            campaigns=tuple(keys),
            reference_minus_campaign_offset=tuple(
                contrasts[k] - r * elapsed[k] for k in keys),
        ))
    return rows


def reference_set_size(
    difference_sd: float,
    tolerance: float,
    *,
    sd_is_estimated: bool = True,
    max_articles: int = 100_000,
) -> int:
    """Stable articles needed to pin the campaign offset to ``tolerance``.

    The offset is a mean over the reference articles, so its 95% half-width is
    ``q * sd / sqrt(m)`` and the requirement inverts to ``m >= (q*sd/tol)^2``.
    Quadratic in the scatter: halving it quarters the count.

    When ``sd`` is itself estimated from the reference articles -- the usual
    case, and the honest one -- ``q`` is a t quantile on m-1 degrees of
    freedom, so the requirement is implicit and is solved by iteration. Two
    articles is the floor: one cannot estimate a variance at all.

    Sizing on a point estimate of the scatter under-provisions whenever that
    estimate is itself uncertain. Callers with a small pilot study should size
    on the upper confidence bound of the scatter as well, and expect the two
    answers to differ by several fold.

    This assumes the reference articles are genuinely stable and that their
    errors are independent of one another. Drift biases the estimated offset
    and does not average away; correlation ``rho`` between articles inflates
    the variance to ``sd^2 * (1 + (m-1)*rho) / m``, which for positive rho puts
    a floor under the achievable precision no matter how many are carried.

    The count is found by searching for the smallest m that actually satisfies
    the constraint, and the constraint is verified before the answer is
    returned. Fixed-point iteration on ``m = (t(m-1) sd / tol)^2`` is the
    obvious approach and it is wrong: because t falls as m rises, the map can
    cycle -- for sd = tol it alternates 6, 7, 6, 7 -- and whichever value the
    loop happens to stop on may not meet the requirement at all. At
    sd = 0.5 tol it oscillates 41, 2, 41, 2 and can return 2, whose half-width
    is more than four times the tolerance asked for.

    :raises ValueError: non-positive scatter or tolerance, or a requirement
        that cannot be met within ``max_articles``.
    """
    if not isinstance(sd_is_estimated, bool):
        raise ValueError("sd_is_estimated must be boolean")
    if isinstance(max_articles, (bool, np.timedelta64)) or not isinstance(max_articles, Integral):
        raise ValueError("max_articles must be a positive integer")
    max_articles = int(max_articles)
    difference_sd = _finite("difference_sd", difference_sd)
    tolerance = _finite("tolerance", tolerance)
    if difference_sd <= 0.0:
        raise ValueError("difference_sd must be positive and finite")
    if tolerance <= 0.0:
        raise ValueError("tolerance must be positive and finite")
    if max_articles < 1:
        raise ValueError("max_articles must be at least one")

    if not sd_is_estimated:
        z = st.NormalDist().inv_cdf(0.975)
        m = max(1, math.ceil((z * difference_sd / tolerance) ** 2))
        if m > max_articles:
            raise ValueError(
                f"a tolerance of {tolerance:g} needs {m} articles, "
                f"beyond the limit of {max_articles}")
        return m

    # Use the unrounded Student quantile to decide the integer count.
    from scipy.special import stdtrit

    # Two articles is the floor: one cannot estimate a variance at all.
    for m in range(2, max_articles + 1):
        if stdtrit(m - 1, 0.975) * difference_sd / math.sqrt(m) <= tolerance:
            return m
    raise ValueError(
        f"a tolerance of {tolerance:g} at a scatter of {difference_sd:g} "
        f"cannot be met with {max_articles} articles")


def minimum_detectable_rate(
    difference_sd: float,
    n_articles: int,
    interval: float,
    *,
    n_reference: int | None = None,
    power: float = 0.80,
    two_sided: bool = True,
) -> float:
    """Smallest rate a campaign can prove, at the stated power.

    Two corrections to the calculation usually offered, both of which matter
    and both of which flatter the programme when omitted.

    A true effect sitting exactly at the significance threshold is detected
    about half the time. Reliable detection needs ``(z_alpha + z_beta)``
    standard errors for a one-sided test. For two tails this approximates
    the required shift. At 95% confidence, requiring 80% power
    increases the detectable rate by about 43% (1.96 to 2.80 standard errors).

    And estimating the offset does not make it known. With the offset taken
    from ``n_reference`` articles the corrected mean carries both variances,

        se = sd * sqrt(1/n + 1/m)

    so a campaign cannot out-run its own control set however many articles it
    pairs. Passing ``n_reference=None`` returns the idealised figure that
    assumes a perfectly known offset; it is useful only as an upper bound on
    what a programme could ever achieve.

    At or below the 5% false-positive probability, zero shift already meets
    the requested rejection probability.

    :raises ValueError: non-positive inputs, or a power outside (0, 1).
    """
    difference_sd = _finite("difference_sd", difference_sd)
    interval = _finite("interval", interval)
    power = _finite("power", power)
    if not isinstance(two_sided, bool):
        raise ValueError("two_sided must be boolean")
    if difference_sd <= 0.0 or interval <= 0.0:
        raise ValueError("difference_sd and interval must be positive")
    if not isinstance(n_articles, int) or isinstance(n_articles, bool) or n_articles < 1:
        raise ValueError("n_articles must be a positive integer")
    if not 0.0 < power < 1.0:
        raise ValueError("power must lie strictly between 0 and 1")
    var = 1.0 / n_articles
    if n_reference is not None:
        if (not isinstance(n_reference, int) or isinstance(n_reference, bool)
                or n_reference < 1):
            raise ValueError("n_reference must be a positive integer when supplied")
        var += 1.0 / n_reference
    se = difference_sd * math.sqrt(var)
    if power <= 0.05:
        return 0.0
    z = st.NormalDist().inv_cdf(0.975 if two_sided else 0.95)
    shift = z + _normal_quantile(power)
    if two_sided:
        from scipy.optimize import brentq
        from scipy.special import ndtr

        # P(-z < N(shift, 1) < z) = 1 - power. Use the central probability
        # to retain precision when the requested power approaches one.
        shift = brentq(lambda d: ndtr(z - d) - ndtr(-z - d) - (1 - power),
                       0.0, 2 * z + abs(shift))
    return shift * se / interval


def _normal_quantile(p: float) -> float:
    """Inverse standard normal, Acklam's rational approximation."""
    a = [-3.969683028665376e+01, 2.209460984245205e+02, -2.759285104469687e+02,
         1.383577518672690e+02, -3.066479806614716e+01, 2.506628277459239e+00]
    b = [-5.447609879822406e+01, 1.615858368580409e+02, -1.556989798598866e+02,
         6.680131188771972e+01, -1.328068155288572e+01]
    c = [-7.784894002430293e-03, -3.223964580411365e-01, -2.400758277161838e+00,
         -2.549732539343734e+00, 4.374664141464968e+00, 2.938163982698783e+00]
    d = [7.784695709041462e-03, 3.224671290700398e-01, 2.445134137142996e+00,
         3.754408661907416e+00]
    lo, hi = 0.02425, 1.0 - 0.02425
    if p < lo:
        q = math.sqrt(-2.0 * math.log(p))
        return (((((c[0]*q+c[1])*q+c[2])*q+c[3])*q+c[4])*q+c[5]) / \
               ((((d[0]*q+d[1])*q+d[2])*q+d[3])*q+1.0)
    if p > hi:
        q = math.sqrt(-2.0 * math.log(1.0 - p))
        return -(((((c[0]*q+c[1])*q+c[2])*q+c[3])*q+c[4])*q+c[5]) / \
                ((((d[0]*q+d[1])*q+d[2])*q+d[3])*q+1.0)
    q = p - 0.5
    r = q * q
    return (((((a[0]*r+a[1])*r+a[2])*r+a[3])*r+a[4])*r+a[5])*q / \
           (((((b[0]*r+b[1])*r+b[2])*r+b[3])*r+b[4])*r+1.0)


@dataclass(frozen=True)
class VarianceBudget:
    """How much of the observed difference scatter the gauge accounts for."""

    observed_difference_sd: float
    gauge_difference_sd: float
    residual_sd: float
    gauge_fraction_of_variance: float
    estimates_consistent: bool


def variance_budget(observed_sd: float, gauge_sd: float) -> VarianceBudget:
    """Split observed difference scatter into gauge and everything else.

    Subtracting variances assumes the two components are additive and
    uncorrelated. The residual then carries real article-to-article variation
    in rate TOGETHER WITH any reproducibility effect -- crew, procedure and
    instrument alike.

    Note what that does not license. A dominant residual does not show that
    better equipment cannot help, because instrument reproducibility sits
    inside the residual and not inside the gauge term: a short-interval repeat
    by one crew measures repeatability, not reproducibility. Separating them
    needs a study that varies crew and instrument deliberately.

    A residual of zero is returned where the gauge exceeds the observed
    scatter. That is not a finding that the gauge explains everything; it means
    the two estimates are mutually inconsistent, which ``estimates_consistent``
    reports, and usually indicates the gauge estimate is itself too noisy to
    subtract.

    :raises ValueError: negative or non-finite standard deviations.
    """
    observed_sd = _finite("observed_sd", observed_sd)
    gauge_sd = _finite("gauge_sd", gauge_sd)
    if observed_sd < 0.0 or gauge_sd < 0.0:
        raise ValueError("standard deviations must be non-negative")
    resid_var = max(0.0, observed_sd ** 2 - gauge_sd ** 2)
    frac = (float("nan") if observed_sd == 0.0
            else min(1.0, gauge_sd ** 2 / observed_sd ** 2))
    return VarianceBudget(
        observed_difference_sd=observed_sd,
        gauge_difference_sd=gauge_sd,
        residual_sd=math.sqrt(resid_var),
        gauge_fraction_of_variance=frac,
        estimates_consistent=gauge_sd <= observed_sd,
    )
