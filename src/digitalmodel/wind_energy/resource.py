"""Wind resource layer: statistics of a measured wind series.

Weibull fits, direction sectors and the joint speed and direction frequency
table that the farm energy calculation integrates over.
"""

from __future__ import annotations

from collections.abc import Sequence
from dataclasses import dataclass
from math import gamma

import numpy as np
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
        # Beyond x**k = 1000 the tail is negligible. Avoid forming either
        # power there, even for very concentrated measured distributions.
        with np.errstate(divide="ignore"):
            log_x = np.log(x)
        tail = self.k * log_x > np.log(1000.0)
        log_x = np.where(tail, 0.0, log_x)
        log_power = 0.0 if self.k == 1 else (self.k - 1.0) * log_x
        density = (self.k / self.A) * np.exp(log_power - np.exp(self.k * log_x))
        return np.where(tail, 0.0, density)

    def cdf(self, u):
        u = np.asarray(u, dtype=float)
        # Once (u/A)**k reaches 40, the CDF rounds to one in float64.
        with np.errstate(divide="ignore"):
            log_power = self.k * np.log(np.clip(u, 0.0, None) / self.A)
        return -np.expm1(-np.exp(np.minimum(log_power, np.log(40.0))))

    def scaled(self, factor: float) -> "Weibull":
        """Same shape, scale multiplied (a power law shear factor)."""
        return Weibull(self.k, self.A * factor)


def _rows(speeds) -> np.ndarray:
    """Read unmasked real speed rows, preserving missing records for `_clean`.

    Validate each array or pandas frame before combining it with other rows.
    Otherwise NumPy can turn a time column into integer ticks or lose a mask.
    """
    if isinstance(speeds, (bytearray, memoryview)):
        # Keep the buffer as a single byte string so it cannot become uint8 speeds.
        speeds = bytes(speeds)
    elif isinstance(speeds, Sequence) and not isinstance(speeds, (str, bytes)):
        speeds = [
            _rows(row) if isinstance(row, Sequence) or getattr(row, "ndim", 0) else row
            for row in speeds
        ]
    return _v.real_values("speeds", speeds)


def _clean(speeds) -> np.ndarray:
    """Flatten real speeds in m/s from sequences, NumPy arrays or pandas objects.

    Accept real observations, including NumPy integers, with None or NaN
    marking missing entries. At least two finite speeds must remain.
    Reject masked entries, booleans, time values, text, complex numbers
    and infinities. An array with no masked entries is ordinary data.
    """
    u = _rows(speeds)
    u = _v.finite_values("speeds", u[~np.isnan(u)])
    if u.size < 2:
        raise ValueError("need at least two finite wind speeds")
    return u


def fit_weibull_moments(speeds) -> Weibull:
    """Method of moments: match the mean and standard deviation exactly."""
    u = _clean(speeds)
    # A rounded sample mean can give identical readings a nonzero std.
    if u.min() == u.max():
        raise ValueError("identical wind speeds have no finite Weibull shape factor")
    cv = u.std(ddof=0) / u.mean()
    lo, hi = 0.2, 20.0

    def f(k):
        return gamma(1 + 2 / k) / gamma(1 + 1 / k) ** 2 - 1.0 - cv**2

    for _ in range(200):  # bisection; f decreases with k
        mid = 0.5 * (lo + hi)
        if f(mid) > 0.0:
            lo = mid
        else:
            hi = mid
    k = 0.5 * (lo + hi)
    return Weibull(k=k, A=u.mean() / gamma(1.0 + 1.0 / k))


def fit_weibull_mle(speeds) -> Weibull:
    """Maximum likelihood fit (Newton iteration on k). Zero speeds are dropped.

    Accept non-negative speeds in m/s as described by :func:`_clean`.
    At least two distinct positive speeds must remain. For identical
    positive speeds the shape equation reduces to g(k) = -1/k, which has no
    finite root, so such a record raises ValueError.

    For a record with at least two different positive speeds the shape
    equation has exactly one root on k > 0: g tends to -inf as k -> 0+, tends
    to ln(max u) - mean(ln u) > 0 as k -> inf, and its slope (a weighted
    variance of ln u plus 1/k**2) is positive. A Newton step that would reach
    k <= 0 is halved until k stays positive, so a wide record cannot settle
    on the negative root (#9094). Powers are taken of ``u / max(u)``, which
    leaves the ratios s1/s0 and s2/s0 unchanged and bounds the powers by one.
    """
    u = _v.non_negative_values("speeds", _clean(speeds))
    u = u[u > 0.0]
    if u.size < 2:
        raise ValueError("need at least two positive wind speeds")
    if np.all(u == u[0]):
        raise ValueError("identical wind speeds have no finite Weibull shape factor")
    k = fit_weibull_moments(u).k
    u_max = u.max()
    x = u / u_max
    lnu = np.log(u)
    for _ in range(100):
        xk = x**k
        s0, s1, s2 = xk.sum(), (xk * lnu).sum(), (xk * lnu**2).sum()
        g = s1 / s0 - 1.0 / k - lnu.mean()
        dg = (s2 * s0 - s1**2) / s0**2 + 1.0 / k**2
        step = g / dg
        while k - step <= 0.0:
            step *= 0.5
        k -= step
        if abs(step) < 1e-10:
            break
    A = u_max * ((x**k).mean()) ** (1.0 / k)
    return Weibull(k=k, A=A)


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
