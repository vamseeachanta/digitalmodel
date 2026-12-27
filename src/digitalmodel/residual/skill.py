"""Forecast-skill metrics for the residual spine (twin B #1374).

Generic float-array metrics shared by the drilling-riser adapter and, later, the
motion-forecast learning loop (#1360): RMSE, correlation, and a skill gain with a
SIGNIFICANCE margin — an improvement counts only when it exceeds the data's own
noise floor, so a within-noise "gain" is not mistaken for a real one.
"""
from __future__ import annotations

import numpy as np


def _observations(values):
    # Mixed Python lists lose booleans on conversion to a numeric ndarray.
    if isinstance(values, np.ndarray) and values.dtype.kind in "iuf":
        return np.ma.asarray(values)
    data = np.ma.asarray(values, dtype=object)
    boolean = np.fromiter((isinstance(v, (bool, np.bool_)) for v in data.data.flat),
                          dtype=bool, count=data.size)
    return np.ma.masked_where(boolean.reshape(data.shape), data)


def _pairs(a, b):
    """Flatten corresponding observations after removing either side's gaps."""
    a, b = _observations(a), _observations(b)
    if a.shape != b.shape:
        raise ValueError(f"observation shape mismatch: {a.shape} vs {b.shape}")
    keep = ~(np.ma.getmaskarray(a) | np.ma.getmaskarray(b))
    return a.data[keep].astype(float), b.data[keep].astype(float)


def rmse(a, b) -> float:
    """Root-mean-square error between two equal-length float sequences."""
    a, b = _pairs(a, b)
    if a.size == 0:
        return float("nan")
    return float(np.sqrt(np.mean((a - b) ** 2)))


def correlation(a, b) -> float:
    """Pearson correlation; ``nan`` when either series is constant."""
    a, b = _pairs(a, b)
    if a.size < 2 or np.ptp(a) == 0 or np.ptp(b) == 0:
        return float("nan")
    return float(np.corrcoef(a, b)[0, 1])


def skill_gain(rmse_before: float, rmse_after: float) -> float:
    """RMSE reduction (positive = the correction improved the fit).

    An RMSE is finite and >= 0; any other value raises ``ValueError``.
    """
    for name, value in (("rmse_before", rmse_before), ("rmse_after", rmse_after)):
        if isinstance(value, (bool, np.bool_)) or not np.isfinite(value) or value < 0:
            raise ValueError(f"{name} must be finite and >= 0, got {value}")
    return float(rmse_before) - float(rmse_after)


def is_significant(rmse_before: float, rmse_after: float, noise_sigma: float) -> bool:
    """True when the RMSE reduction clears the data's noise floor.

    A correction fit to noisy pairs can show ``rmse_after < rmse_before`` by chance;
    requiring the gain to exceed ``noise_sigma`` guards against reading noise as
    skill (the T2 correctness finding that "skill_gain > 0" is vacuous).

    An RMSE is finite and >= 0; any other value raises ``ValueError``.
    """
    gain = skill_gain(rmse_before, rmse_after)
    if isinstance(noise_sigma, (bool, np.bool_)) or not np.isfinite(noise_sigma) or noise_sigma < 0:
        return False
    return bool(gain > noise_sigma)
