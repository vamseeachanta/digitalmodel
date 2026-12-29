"""Wind resource layer: statistics of a measured wind series.

Weibull fits, direction sectors and the joint speed and direction frequency
table that the farm energy calculation integrates over.
"""

from __future__ import annotations

from dataclasses import dataclass
from math import gamma

import numpy as np
from scipy.optimize import brentq

from digitalmodel.common import validate as _v


@dataclass(frozen=True)
class Weibull:
    """Two-parameter Weibull distribution of wind speed."""

    k: float  # shape
    A: float  # scale, m/s

    def __post_init__(self) -> None:
        _v.positive("k", self.k)
        _v.positive("A", self.A)

    @property
    def mean(self) -> float:
        return self.A * gamma(1.0 + 1.0 / self.k)

    def pdf(self, u):
        u = np.asarray(u, dtype=float)
        x = np.clip(u, 0.0, None) / self.A
        return (self.k / self.A) * x ** (self.k - 1.0) * np.exp(-(x**self.k))

    def cdf(self, u):
        u = np.asarray(u, dtype=float)
        return 1.0 - np.exp(-((np.clip(u, 0.0, None) / self.A) ** self.k))

    def scaled(self, factor: float) -> "Weibull":
        """Same shape, scale multiplied (a power law shear factor)."""
        return Weibull(self.k, self.A * factor)


def _clean(speeds) -> np.ndarray:
    """Wind speeds as a flat float array: finite, non-negative, at least two.

    NaN, infinity, a negative speed, a boolean, a masked entry, a time value,
    complex input and text are refused (``validate.non_negative_values``);
    drop missing records before the fit.
    """
    u = _v.non_negative_values("speeds", speeds).ravel()
    if u.size < 2:
        raise ValueError("need at least two finite wind speeds")
    return u


def fit_weibull_moments(speeds) -> Weibull:
    """Method of moments: match the mean and standard deviation exactly."""
    u = _clean(speeds)
    if u.min() < 0 or u.std() == 0:
        raise ValueError("wind speeds must be non-negative with nonzero variance")
    cv = u.std(ddof=0) / u.mean()
    lo, hi = 0.2, 20.0

    def f(k):
        return gamma(1 + 2 / k) / gamma(1 + 1 / k) ** 2 - 1.0 - cv**2

    while f(hi) > 0:
        hi *= 2
    while f(lo) < 0:
        lo /= 2
    for _ in range(200):  # bisection; f decreases with k
        mid = 0.5 * (lo + hi)
        if f(mid) > 0.0:
            lo = mid
        else:
            hi = mid
    k = 0.5 * (lo + hi)
    return Weibull(k=k, A=u.mean() / gamma(1.0 + 1.0 / k))


def fit_weibull_mle(speeds) -> Weibull:
    """Fit finite, non-negative real wind speeds (m/s) by maximum likelihood.

    Drop zeros after validation. At least two distinct positive speeds must
    remain. Solve the likelihood equation on the positive shape branch.
    """
    u = _clean(speeds)
    u = u[u > 0.0]
    if u.size < 2 or u.min() == u.max():
        raise ValueError("speeds must include at least two distinct positive wind speeds")

    # Log distances from the maximum keep every weight in [0, 1]. Use
    # log1p for close speeds and separate logs for ratios that could underflow.
    peak = u.max()
    log_peak = np.log(peak)
    distance = log_peak - np.log(u)
    close = u > peak / 2
    distance[close] = -np.log1p((u[close] - peak) / peak)
    mean = distance.mean()

    # Multiply the score by k to remove the pole at zero. At k = n / mean
    # the score is positive: sum(weights) >= 1 and z exp(-z) <= 1/e for
    # each z = k * distance, so the score is at least n - 1 - (n-1)/e.
    k = brentq(
        lambda k: k * (mean - np.average(distance, weights=np.exp(-k * distance))) - 1,
        0.0, u.size / mean, xtol=1e-15,
    )
    scale = np.exp(log_peak + np.log(np.exp(-k * distance).mean()) / k)
    return Weibull(k=k, A=scale)


def sector_index(direction_deg, n_sectors: int = 12) -> np.ndarray:
    """Sector number 0..n-1, sector 0 centred on north."""
    # A NaN in an array cast to a large negative integer: a wrong sector (#7852).
    d = _v.finite_values("direction_deg", direction_deg)
    _v.positive("n_sectors", n_sectors)
    width = 360.0 / n_sectors
    d = np.mod(d + width / 2.0, 360.0)
    return np.floor(d / width).astype(int) % n_sectors


def sector_frequencies(direction_deg, n_sectors: int = 12) -> np.ndarray:
    """Fraction of records in each direction sector (sums to 1)."""
    _v.finite("direction_deg", direction_deg) if not hasattr(direction_deg, "__len__") else None
    _v.positive("n_sectors", n_sectors)
    d = np.asarray(direction_deg, dtype=float)
    d = d[np.isfinite(d)]
    counts = np.bincount(sector_index(d, n_sectors), minlength=n_sectors)
    return counts / counts.sum()


def joint_frequency(speed, direction_deg, speed_edges, n_sectors: int = 12) -> np.ndarray:
    """Joint frequency table [sector, speed bin] from paired records (sums to 1)."""
    u = np.asarray(speed, dtype=float)
    d = np.asarray(direction_deg, dtype=float)
    ok = np.isfinite(u) & np.isfinite(d)
    u, d = u[ok], d[ok]
    s = sector_index(d, n_sectors)
    edges = np.asarray(speed_edges, dtype=float)
    if edges.ndim != 1 or edges.size < 2 or not np.all(edges[1:] > edges[:-1]):
        raise ValueError("speed_edges must be strictly increasing")
    if np.any((u < edges[0]) | (u > edges[-1])):
        raise ValueError("speed outside speed_edges")
    # Interior edges start a bin. The last bin includes the upper endpoint.
    b = np.searchsorted(edges[1:-1], u, side="right")
    table = np.zeros((n_sectors, len(speed_edges) - 1))
    np.add.at(table, (s, b), 1.0)
    return table / table.sum()
