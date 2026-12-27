"""Baseline-correction helpers for strong-motion records."""

from __future__ import annotations

from numbers import Integral

import numpy as np

from digitalmodel.common.validate import finite_values


def _require_integer(value: object, name: str) -> int:
    """Return ``value`` as an int; refuse bools, durations, floats and other non-integers.

    NumPy derives ``timedelta64`` from ``signedinteger``, so it passes
    ``numbers.Integral``; a duration has a unit and is not a count, so refuse it.
    """

    if isinstance(value, (bool, np.bool_, np.timedelta64)) or not isinstance(value, Integral):
        raise ValueError(f"{name} must be an integer, got {value!r}")
    return int(value)


def pre_event_mean(
    acceleration_m_s2: list[float] | np.ndarray,
    *,
    samples: int,
) -> tuple[np.ndarray, float]:
    """Remove the mean of the first ``samples`` acceleration values."""

    values = finite_values("acceleration_m_s2", acceleration_m_s2)
    if values.ndim != 1:
        raise ValueError("acceleration_m_s2 must be 1-D")
    samples = _require_integer(samples, "pre_event_mean samples")
    if samples <= 0:
        raise ValueError("pre_event_mean samples must be positive")
    if samples > values.size:
        raise ValueError("pre_event_mean samples exceeds record length")
    offset_m_s2 = float(np.mean(values[:samples]))
    return values - offset_m_s2, offset_m_s2


def polynomial_detrend(
    time_s: list[float] | np.ndarray,
    acceleration_m_s2: list[float] | np.ndarray,
    *,
    order: int,
) -> tuple[np.ndarray, np.ndarray]:
    """Subtract a fitted polynomial trend from acceleration."""

    time = finite_values("time_s", time_s)
    values = finite_values("acceleration_m_s2", acceleration_m_s2)
    if time.ndim != 1 or values.shape != time.shape:
        raise ValueError("time_s and acceleration_m_s2 must be 1-D and have the same length")
    order = _require_integer(order, "polynomial order")
    if order < 0:
        raise ValueError("polynomial order must be non-negative")
    if values.size <= order:
        raise ValueError("record length must exceed polynomial order")
    # Evaluate in local time, but retain descending powers of seconds for callers.
    if order == 0:
        coefficients = np.array([values.mean()])
        return values - coefficients[0], coefficients
    if np.unique(time).size <= order:
        raise ValueError("not enough distinct time_s for polynomial order")
    fit = np.polynomial.Polynomial.fit(time, values, order)
    trend = fit(time)
    coefficients = fit.convert().coef[::-1]
    return values - trend, coefficients
