"""Wind resource layer: statistics of a measured wind series.

Weibull fits, direction sectors and the joint speed and direction frequency
table that the farm energy calculation integrates over.
"""

from __future__ import annotations

from dataclasses import dataclass
from math import gamma

import numpy as np
from digitalmodel.common import validate as _v


@dataclass(frozen=True)
class Weibull:
    """Two-parameter Weibull distribution of wind speed."""

    k: float  # shape
    A: float  # scale, m/s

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


def _is_missing(cell) -> bool:
    """True for a missing record: None or a float NaN (never a bool or time value)."""
    if cell is None:
        return True
    return isinstance(cell, (float, np.floating)) and cell != cell


def _clean(speeds) -> np.ndarray:
    """Finite speeds of a record, with missing entries (NaN, None) dropped.

    Accepted input: a sequence or a 1-D or wider array of real numbers (Python
    or NumPy integers, including ``int32``, and floats), in which None and NaN
    mark a missing entry; an object-dtype array is filtered cell by cell the
    same way as a list. The kept entries are checked by
    :func:`digitalmodel.common.validate.finite_values`, so booleans, masked
    entries (a masked array, or a list holding masked rows or
    ``np.ma.masked``), infinities, time values (``timedelta64``,
    ``datetime64``, ``datetime``), complex values and text are refused, not
    cast. At least two finite entries must remain.
    """
    if isinstance(speeds, (list, tuple)) and any(np.ma.isMaskedArray(row) for row in speeds):
        # The object cast below would drop each row's mask and read the hidden
        # value, so a masked entry in any row is refused here, before the cast.
        # A row with nothing masked is read as plain data (its NaN is dropped
        # as missing and its values go through finite_values below).
        if any(np.ma.getmaskarray(row).any() for row in speeds if np.ma.isMaskedArray(row)):
            raise ValueError("speeds must not hold masked entries")
        speeds = [np.ma.getdata(row) if np.ma.isMaskedArray(row) else row for row in speeds]
    if np.ma.isMaskedArray(speeds) or (hasattr(speeds, "dtype") and speeds.dtype.kind not in "fO"):
        kept = speeds  # a masked, boolean, time or text array is refused whole
    else:
        cells = np.asarray(speeds) if hasattr(speeds, "dtype") else np.asarray(speeds, dtype=object)
        cells = cells.ravel()
        if cells.dtype.kind == "f":
            kept = cells[~np.isnan(cells)]
        else:
            kept = cells[np.array([not _is_missing(c) for c in cells], dtype=bool)]
    u = _v.finite_values("speeds", kept).ravel()
    if u.size < 2:
        raise ValueError("need at least two finite wind speeds")
    return u


def fit_weibull_moments(speeds) -> Weibull:
    """Method of moments: match the mean and standard deviation exactly."""
    u = _clean(speeds)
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

    Accepted input: what :func:`_clean` accepts, with at least two positive
    speeds that are not all equal. A negative speed is refused. For identical
    positive speeds the shape equation reduces to g(k) = -1/k, which has no
    finite root, so such a record raises ValueError.

    For a record with at least two different positive speeds the shape
    equation has exactly one root on k > 0: g tends to -inf as k -> 0+, tends
    to ln(max u) - mean(ln u) > 0 as k -> inf, and its slope (a weighted
    variance of ln u plus 1/k**2) is positive. A Newton step that would reach
    k <= 0 is halved until k stays positive, so a wide record cannot settle
    on the negative root (#9094). Powers are taken of ``u / max(u)``, which
    leaves the ratios s1/s0 and s2/s0 unchanged and keeps ``u**k`` finite.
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
    b = np.clip(np.digitize(u, speed_edges) - 1, 0, len(speed_edges) - 2)
    table = np.zeros((n_sectors, len(speed_edges) - 1))
    np.add.at(table, (s, b), 1.0)
    return table / table.sum()
