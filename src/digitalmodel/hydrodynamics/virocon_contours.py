"""Optional virocon 2.4.0 fits and synthetic or site-specific Hs–Tp contours.

Check fit diagnostics and independence of sea states before using site data.
"""

import math
from typing import NamedTuple

import numpy as np
from scipy.ndimage import binary_erosion
from scipy.stats import lognorm, norm, weibull_min

from digitalmodel.common.validate import finite_values, non_negative_values, positive

from .extreme_value import iform_contour_hs_tp


class Contour(NamedTuple):
    """Paired Hs (m) and Tp (s) with the per-state exceedance probability."""

    hs: np.ndarray
    tp: np.ndarray
    alpha: float
    exceedance: str


def fit_hs_tp_joint_model(hs, tp, *, weibull_method="MoM"):
    """Fit paired finite vectors Hs >= 0 m and Tp > 0 s by MoM or mle for Hs.

    Fit the predefined period dependence to peak periods directly. The fit
    needs at least three 0.5 m bins with 50 observations each and varying Tp.
    Return (shape, scale, location), (mu coefficients, sigma coefficients)
    for iform_contour_hs_tp. Site suitability requires separate review.
    """
    hs = non_negative_values("hs", hs)
    tp = finite_values("tp", tp)
    if hs.ndim != 1 or hs.shape != tp.shape or not hs.size or np.any(tp <= 0):
        raise ValueError("hs and positive tp must be nonempty paired vectors")
    if not isinstance(weibull_method, str) or weibull_method not in ("MoM", "mle"):
        raise ValueError("weibull_method must be MoM or mle")

    from virocon import GlobalHierarchicalModel
    from virocon.predefined import get_DNVGL_Hs_Tz

    descriptions, _, _ = get_DNVGL_Hs_Tz()
    bins = descriptions[0]["intervals"]
    # Group only occupied bins. The default slicer allocates one mask per
    # interval up to max(hs), including empty intervals across large gaps.
    q = finite_values("hs bin index", hs / bins.width)
    edge = np.rint(q)
    index = np.floor(np.where(np.isclose(q, edge, rtol=1e-9, atol=0), edge, q))
    keys, counts = np.unique(index, return_counts=True)
    selected = keys[counts >= bins.min_n_points]
    if len(selected) < bins.min_n_intervals:
        raise ValueError("too few populated hs intervals for fitting")
    periods = [tp[index == k] for k in selected]
    if any(np.ptp(values) == 0 for values in periods):
        raise ValueError("tp must vary within each populated hs interval")
    lower = selected * bins.width
    w, ln = GlobalHierarchicalModel(descriptions).distributions
    try:
        w.fit(hs, method=weibull_method)
        bounds = list(zip(lower, lower + bins.width))
        ln.fit(periods, lower + bins.width / 2, bounds, method="mle")
    except RuntimeError as exc:
        raise ValueError(f"hs and tp fit failed: {exc}") from exc
    params = ln.conditional_parameters
    coeffs = tuple(tuple(params[k].parameters.values()) for k in ("mu", "sigma"))
    weibull = (w.beta, w.alpha, w.gamma)
    finite_values("fit", (weibull, *coeffs))
    positive("fitted shape", w.beta)
    positive("fitted scale", w.alpha)
    return weibull, coeffs


def contour_hs_tp(return_period_years, hs_weibull, tp_lognormal, sea_state_hours=3, *, method="IFORM"):
    """Return paired contour coordinates for at least two independent states.

    Period and duration must be finite and positive. Supply the finite triples
    from fit_hs_tp_joint_model, with positive shape, scale and conditional sigma.
    IFORM uses marginal exceedance. ISORM and highest_density use total
    probability outside. IFORM and ISORM return closed curves. Highest density
    returns unordered boundary cells on a finite grid, including separate modes.
    The grid needs finite conditional parameters down to zero height and
    sufficient resolution and extent to enclose the requested probability.
    """
    years = positive("return_period_years", return_period_years)
    hours = positive("sea_state_hours", sea_state_hours)
    alpha = hours / (365.25 * 24) / years
    if math.isclose(alpha, 0.5, rel_tol=1e-9):
        alpha = 0.5
    if not 0 < alpha <= 0.5:
        raise ValueError("return period must cover at least two sea states")
    if not isinstance(method, str) or method not in ("IFORM", "ISORM", "highest_density"):
        raise ValueError("method must be IFORM, ISORM or highest_density")
    if method != "highest_density":
        # In two dimensions the ISORM radius has survival exp(-r²/2).
        marginal = method == "IFORM"
        radius = norm.isf(alpha) if marginal else math.sqrt(-2 * math.log(alpha))
        hs, tp = iform_contour_hs_tp(radius, hs_weibull, tp_lognormal)
        return Contour(hs, tp, alpha, "marginal" if marginal else "total")

    from virocon import HighestDensityContour

    # Retain virocon's 0.2**2 tail allowance and 400 grid steps per axis.
    # A wider IFORM fixes the grid limits without Monte Carlo sampling.
    if 1 - alpha == 1:
        raise ValueError("alpha too small for a highest-density grid")
    outer = iform_contour_hs_tp(norm.isf(0.04 * alpha), hs_weibull, tp_lognormal)
    h, t = (np.arange(401) * (x.max() / 400) for x in outer)
    shape, scale, loc = finite_values("hs_weibull", hs_weibull)
    a, b = finite_values("tp_lognormal", tp_lognormal)
    mu = finite_values("conditional mean", a[0] + a[1] * h**a[2])
    sigma = b[0] + b[1] * np.exp(b[2] * h)
    if np.any(sigma <= 0) or not np.isfinite(sigma).all():
        raise ValueError("tp_lognormal sigma must be finite and positive on the grid")
    # Integrate each cell by CDF differences as in virocon. Keep all boundary
    # cells because nearest-neighbour sorting can discard disconnected points.
    heights = weibull_min(shape, loc=loc, scale=scale)
    periods = lognorm(sigma[:, None], scale=np.exp(mu[:, None]))
    dh, dt = h[1] / 2, t[1] / 2
    mass = (heights.cdf(h + dh) - heights.cdf(h - dh))[:, None] * (
        periods.cdf(t + dt) - periods.cdf(t - dt))
    if not np.isfinite(mass).all() or mass.sum() < 1 - alpha or mass.max() > 1 - alpha:
        raise ValueError("highest-density grid cannot resolve the requested probability")
    region, _ = HighestDensityContour.cumsum_biggest_until(mass, 1 - alpha)
    if region[-1].any() or region[:, -1].any():
        raise ValueError("highest-density region reaches the grid limit")
    i, j = np.nonzero(region - binary_erosion(region, np.ones((3, 3))))
    return Contour(h[i], t[j], alpha, "total")
