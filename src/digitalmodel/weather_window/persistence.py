"""Calm-spell persistence from an Hs distribution, no time series (issue 7835).

Two steps, as ported from a legacy operability workbook:

1. Fit a 2-parameter Weibull, ``F(h) = 1 - exp(-(h/lam)^k)``, to a binned
   Hs histogram by the method of moments.
2. Apply the Kuwashima and Hogben persistence model for the mean duration of
   a calm spell (Hs below a working limit ``h_t``) and the distribution of
   calm durations.

Units: Hs in m; durations in hours internally, reported in days by default
(``unit="days"``, hours / 24).

Step 1 (bin midpoints ``y_i``, probabilities ``w_i`` renormalised to sum 1):
``M1 = sum w y``, ``M2 = sum w y^2``, ``U = sqrt(M2/M1^2 - 1)``;
``k = 1/(0.767366 U + 0.53138 U^2 - 0.335115 U^3 + 0.00432 U^4 + 0.032051 U^5)``
(legacy workbook curve fit of the exact Weibull CoV; source unconfirmed);
``lam = M1 / Gamma(1 + 1/k)``. Check ``cov_ok = (CV(k) - U)/U < 0.05`` with
``CV(k) = sqrt(Gamma(1+2/k) - Gamma(1+1/k)^2) / Gamma(1+1/k)``. The workbook
tests the signed difference and so does this port; an absolute test would be
stricter.

Step 2: ``C = Gamma(1 + 1/k)^k``, ``A = 35/sqrt(C)`` [h], ``beta = 0.6 C^0.287``;
``P = F(h_t)``; mean calm duration
``tau_l = P/(1 - P) A (-ln(1 - P))^(-beta)`` [h]. Duration distribution with
``h_bar = lam Gamma(1 + 1/k)``: ``alpha_g = 0.267 k (h_t/h_bar)^0.4``,
``alpha_l = 0.267 k (h_t/h_bar)^(-0.4)``, ``C_x = Gamma(1 + 1/alpha_x)^alpha_x``
(normalises each to a mean of 1) and
``P(tau_calm < x tau_l) = 1 - exp(-C_l x^alpha_l)``. Mean storm duration from
the identity ``tau_g = tau_l (1 - P)/P`` (not shown in the workbook).

References: Kuwashima, S. and Hogben, N. (1984), "The estimation of
persistence statistics from cumulative probabilities of wave height", NMI
report R183; and (1986), "The estimation of wave height and wind speed
persistence statistics from cumulative probability distributions", Coastal
Engineering 9, pp. 563-590. Neither primary source has been read.

The attribution to Kato and Nobuoka (1996), Proc. 25th ICCE, Chapter 63,
pp. 794-807 (article 5267), is assumed pending verification. Agreement
with Eqs. (1), (5) and (6)-(8) is not established. The assumed reading of
Eqs. (4a,b) uses ``A = 35 gamma^-0.5`` and ``beta = 0.6 gamma^0.287`` with
``gamma`` the Weibull shape, where the workbook uses ``C = Gamma(1 + 1/k)^k``
in place of ``gamma``. ``basis="workbook"`` (default, the golden cases) keeps
the workbook form; ``basis="shape"`` uses the assumed reading. Which one the
1986 paper prints is not established; the primary paper is needed. At golden
case 1 the shape basis gives 2.824 days against 4.465 days (ratio 0.633);
:func:`kh_constant_basis_spread` reports the pair. No OrcaFlex or pandas
dependency.
"""

from __future__ import annotations

import math
from collections.abc import Sequence
from dataclasses import dataclass

__all__ = [
    "KHDurationShapes",
    "hs_persistence",
    "kh_calm_duration_cdf",
    "kh_coefficients",
    "kh_constant_basis_spread",
    "kh_duration_shapes",
    "kh_mean_calm_duration",
    "kh_mean_calm_duration_from_p",
    "kh_mean_storm_duration",
    "weibull_cdf",
    "weibull_cov",
    "weibull_from_binned_histogram",
    "weibull_hs_quantile",
]

#: Legacy workbook polynomial for 1/k in powers U, U^2 ... U^5 (source unconfirmed).
_COV_POLY = (0.767366, 0.53138, -0.335115, 0.00432, 0.032051)
#: Workbook tolerance on the signed CoV check.
COV_TOL = 0.05
_HOURS = {"hours": 1.0, "days": 24.0}
#: Constant bases for A and beta: the workbook's C, or the Weibull shape gamma
#: (attribution to Kato and Nobuoka 1996, Eqs. 4a,b assumed).
BASES = ("workbook", "shape")


def _finite(name: str, value: float) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)) or not math.isfinite(value):
        raise ValueError(f"{name} must be a finite number, got {value!r}")
    return float(value)


def _positive(name: str, value: float) -> float:
    v = _finite(name, value)
    if v <= 0.0:
        raise ValueError(f"{name} must be > 0, got {value!r}")
    return v


def _open_p(p: float) -> float:
    v = _finite("P", p)
    if not 0.0 < v < 1.0:
        raise ValueError(f"P must be in (0, 1), got {p!r}; the persistence model is singular at 0 and 1")
    return v


def _divisor(unit: str) -> float:
    try:
        return _HOURS[unit]
    except KeyError:
        raise ValueError(f"unit must be 'hours' or 'days', got {unit!r}") from None


def weibull_cov(k: float) -> float:
    """Exact coefficient of variation of a 2-parameter Weibull of shape ``k``."""
    k = _positive("k", k)
    g1 = math.gamma(1.0 + 1.0 / k)
    return math.sqrt(math.gamma(1.0 + 2.0 / k) - g1 * g1) / g1


def weibull_cdf(h: float, k: float, lam: float) -> float:
    """Non-exceedance probability ``1 - exp(-(h/lam)^k)`` for Hs ``h`` [m] >= 0."""
    h = _finite("h", h)
    if h < 0.0:
        raise ValueError(f"h must be >= 0, got {h!r}")
    return -math.expm1(-((h / _positive("lam", lam)) ** _positive("k", k)))


def weibull_hs_quantile(k: float, lam: float, p: float) -> float:
    """Hs [m] with non-exceedance ``p``: ``lam (-ln(1 - p))^(1/k)``, p in [0, 1)."""
    p = _finite("P", p)
    if not 0.0 <= p < 1.0:
        raise ValueError(f"P must be in [0, 1), got {p!r}")
    return _positive("lam", lam) * (-math.log1p(-p)) ** (1.0 / _positive("k", k))


def weibull_from_binned_histogram(
    bin_edges_m: Sequence[float],
    probabilities: Sequence[float],
    presence: float = 1.0,
) -> tuple[float, float, float, bool]:
    """Method-of-moments Weibull fit to a binned Hs histogram.

    Args:
        bin_edges_m: contiguous, strictly increasing bin edges [m]; one more
            than ``probabilities``.
        probabilities: probability (or count) of each bin, >= 0, renormalised.
        presence: fraction of time the sea state applies (workbook: 1).

    Returns:
        ``(k, lam, mean, cov_ok)``: shape [-], scale [m], mean Hs [m]
        (``presence lam Gamma(1 + 1/k)``) and the signed 5 % CoV check.
    """
    edges = [_finite("bin_edges_m", e) for e in bin_edges_m]
    probs = [_finite("probabilities", p) for p in probabilities]
    if len(edges) != len(probs) + 1 or not probs:
        raise ValueError("bin_edges_m must have one more entry than probabilities")
    if any(b <= a for a, b in zip(edges, edges[1:])):
        raise ValueError("bin_edges_m must be contiguous and strictly increasing")
    if edges[0] < 0.0:
        raise ValueError("bin_edges_m must be nonnegative")
    presence = _finite("presence", presence)
    if not 0.0 <= presence <= 1.0:
        raise ValueError("presence must be between 0 and 1")
    if any(p < 0.0 for p in probs):
        raise ValueError("probabilities must be >= 0")
    total = sum(probs)
    if total <= 0.0:
        raise ValueError("probabilities sum to 0; histogram is empty")
    mids = [(a + b) / 2.0 for a, b in zip(edges, edges[1:])]
    m1 = sum(p * y for p, y in zip(probs, mids)) / total
    m2 = sum(p * y * y for p, y in zip(probs, mids)) / total
    if m1 <= 0.0 or m2 / (m1 * m1) - 1.0 <= 0.0:
        raise ValueError("histogram has zero mean or zero spread; Weibull fit undefined")
    u = math.sqrt(m2 / (m1 * m1) - 1.0)
    k = 1.0 / sum(c * u ** (i + 1) for i, c in enumerate(_COV_POLY))
    g1 = math.gamma(1.0 + 1.0 / k)
    lam = m1 / g1
    mean = presence * lam * g1
    cov_ok = (weibull_cov(k) - u) / u < COV_TOL
    return k, lam, mean, bool(cov_ok)


def kh_coefficients(k: float, basis: str = "workbook") -> tuple[float, float, float]:
    """Kuwashima-Hogben ``(C, A_h, beta)`` with ``C = Gamma(1+1/k)^k``.

    ``basis="workbook"``: ``A = 35/sqrt(C)`` [h], ``beta = 0.6 C^0.287``.
    ``basis="shape"``: ``A = 35 k^-0.5`` [h], ``beta = 0.6 k^0.287``
    (attribution to Kato and Nobuoka 1996, Eqs. 4a,b assumed). See the module docstring.
    """
    k = _positive("k", k)
    if basis not in BASES:
        raise ValueError(f"basis must be one of {BASES}, got {basis!r}")
    c = math.gamma(1.0 + 1.0 / k) ** k
    g = c if basis == "workbook" else k
    return c, 35.0 / math.sqrt(g), 0.6 * g**0.287


def _threshold_exponent(k: float, lam: float, h_t: float) -> float:
    """Compute -log(Q) before rounding the non-exceedance probability P."""
    t = (_positive("h_t", h_t) / _positive("lam", lam)) ** _positive("k", k)
    if t == 0:
        raise ValueError("P underflowed at this threshold")
    return t


def _calm_duration(k: float, t: float, unit: str, basis: str) -> float:
    _, a, beta = kh_coefficients(k, basis)
    # log(expm1(t)) = t + log(1 - exp(-t)). Neither the odds nor the
    # storm duration needs to fit in a float for their product to fit.
    log_odds = t + math.log(-math.expm1(-t))
    return math.exp(math.log(a / _divisor(unit)) + log_odds - beta * math.log(t))


def kh_mean_calm_duration_from_p(k: float, p: float, unit: str = "days", basis: str = "workbook") -> float:
    """Mean calm duration ``P/(1-P) A (-ln(1-P))^(-beta)`` for non-exceedance ``P``."""
    return _calm_duration(k, -math.log1p(-_open_p(p)), unit, basis)


def kh_mean_calm_duration(k: float, lam: float, h_t: float, unit: str = "days", basis: str = "workbook") -> float:
    """Mean duration of a calm spell with Hs below ``h_t`` [m]."""
    return _calm_duration(k, _threshold_exponent(k, lam, h_t), unit, basis)


def kh_mean_storm_duration(k: float, lam: float, h_t: float, unit: str = "days", basis: str = "workbook") -> float:
    """Mean duration above ``h_t``: ``tau_l (1 - P)/P`` (identity; not in the workbook)."""
    t = _threshold_exponent(k, lam, h_t)
    _, a, beta = kh_coefficients(k, basis)
    return a / _divisor(unit) * t ** (-beta)


def kh_constant_basis_spread(k: float, lam: float, h_t: float) -> dict:
    """Mean calm duration [days] on both constant bases and their ratio (shape / workbook)."""
    t = _threshold_exponent(k, lam, h_t)
    tau = {b: _calm_duration(k, t, "days", b) for b in BASES}
    return {
        "P_below": -math.expm1(-t),
        "tau_calm_mean_days": tau,
        "ratio_shape_over_workbook": tau["shape"] / tau["workbook"],
        "reference": "workbook: C-based A and beta; shape: Kato and Nobuoka (1996) Eqs. 4a,b assumed; "
        "the 1986 primary form is not established",
    }


@dataclass(frozen=True)
class KHDurationShapes:
    """Duration-distribution shapes and constants (each distribution has mean 1)."""

    h_bar: float  #: mean Hs [m]
    alpha_g: float  #: storm-side shape [-]
    alpha_l: float  #: calm-side shape [-]
    C_g: float  #: storm-side constant [-]
    C_l: float  #: calm-side constant [-]


def kh_duration_shapes(k: float, lam: float, h_t: float) -> KHDurationShapes:
    """Shapes ``0.267 k (h_t/h_bar)^(+/-0.4)`` and constants ``Gamma(1+1/alpha)^alpha``."""
    k = _positive("k", k)
    h_t = _positive("h_t", h_t)
    h_bar = _positive("lam", lam) * math.gamma(1.0 + 1.0 / k)
    ratio = h_t / h_bar
    ag = 0.267 * k * ratio**0.4
    al = 0.267 * k * ratio**-0.4
    return KHDurationShapes(
        h_bar=h_bar,
        alpha_g=ag,
        alpha_l=al,
        C_g=math.gamma(1.0 + 1.0 / ag) ** ag,
        C_l=math.gamma(1.0 + 1.0 / al) ** al,
    )


def kh_calm_duration_cdf(k: float, lam: float, h_t: float, x: float | Sequence[float]):
    """``P(tau_calm < x tau_l) = 1 - exp(-C_l x^alpha_l)`` at normalised duration(s) ``x`` >= 0."""
    d = kh_duration_shapes(k, lam, h_t)

    def one(xi: float) -> float:
        xi = _finite("x", xi)
        if xi < 0.0:
            raise ValueError(f"x must be >= 0, got {xi!r}")
        return -math.expm1(-d.C_l * xi**d.alpha_l)

    if isinstance(x, (int, float)):
        return one(x)
    return [one(xi) for xi in x]


def hs_persistence(k: float, lam: float, h_t: float, x: Sequence[float] = (0.5, 1.0, 1.5)) -> dict:
    """Read-only screen: mean calm and storm durations [days], ``P_below`` and the calm-duration CDF."""
    t = _threshold_exponent(k, lam, h_t)
    return {
        "P_below": -math.expm1(-t),
        "tau_calm_mean_days": _calm_duration(k, t, "days", "workbook"),
        "tau_storm_mean_days": kh_mean_storm_duration(k, lam, h_t),
        "x": [float(xi) for xi in x],
        "calm_duration_cdf": kh_calm_duration_cdf(k, lam, h_t, list(x)),
        "reference": "Kuwashima and Hogben (1986), attribution assumed, constants unconfirmed",
    }
