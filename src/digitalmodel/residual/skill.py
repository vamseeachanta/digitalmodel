"""Forecast-skill metrics for the residual spine (twin B #1374).

Generic float-array metrics shared by the drilling-riser adapter and, later, the
motion-forecast learning loop (#1360): RMSE, correlation, and a skill gain with a
SIGNIFICANCE margin — an improvement counts only when it exceeds the data's own
noise floor, so a within-noise "gain" is not mistaken for a real one.
"""
from __future__ import annotations

import numpy as np
import pandas as pd

from digitalmodel.common.validate import finite_values, real


def _observations(values):
    """Read rectangular arrays of finite real observations.

    Mask booleans and masked entries. Represent nulls and nonfinite values
    as NaN so fitting can drop incomplete pairs and metrics can report NaN.
    """
    # Stacking raw rows as objects can turn nanosecond times into integers
    # and discard nested masks. Validate each row in its original dtype first.
    if isinstance(values, (list, tuple)) and any(
        isinstance(row, (list, tuple, np.ndarray)) for row in values
    ):
        return np.ma.stack([_observations(row) for row in values])

    data = np.ma.asarray(values, dtype=None if isinstance(values, np.ndarray) else object)
    if data.dtype.kind in "mM":
        raise TypeError("observation must be real, got a time array")
    mask = np.ma.getmaskarray(data).copy()
    numbers = np.full(data.shape, np.nan)
    if data.dtype.kind in "iuf":
        valid = ~mask & np.isfinite(data.data)
        numbers[valid] = finite_values("observation", data.data[valid])
    else:
        for index, value in np.ndenumerate(data.data):
            if mask[index] or isinstance(value, (bool, np.bool_)) or np.ma.is_masked(value):
                mask[index] = True
            elif value is not None and value is not pd.NA:
                number = real("observation", value)
                if np.isfinite(number):
                    numbers[index] = number
    return np.ma.array(numbers, mask=mask)


def _pairs(a, b):
    """Pair equal-shaped real arrays, excluding masks and booleans but retaining NaNs."""
    a, b = _observations(a), _observations(b)
    if a.shape != b.shape:
        raise ValueError(f"observation shape mismatch: {a.shape} vs {b.shape}")
    keep = ~(np.ma.getmaskarray(a) | np.ma.getmaskarray(b))
    return a.data[keep], b.data[keep]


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
