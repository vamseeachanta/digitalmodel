"""Baseline-correction helpers for strong-motion records."""

from __future__ import annotations

from numbers import Integral

import numpy as np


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

    values = np.asarray(acceleration_m_s2, dtype=float)
    if not np.all(np.isfinite(values)):
        raise ValueError("acceleration_m_s2 must be finite (no NaN or inf)")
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

    time = np.asarray(time_s, dtype=float)
    values = np.asarray(acceleration_m_s2, dtype=float)
    if time.size != values.size:
        raise ValueError("time_s and acceleration_m_s2 must have the same length")
    if not np.all(np.isfinite(time)):
        raise ValueError("time_s must be finite (no NaN or inf)")
    if not np.all(np.isfinite(values)):
        raise ValueError("acceleration_m_s2 must be finite (no NaN or inf)")
    order = _require_integer(order, "polynomial order")
    if order < 0:
        raise ValueError("polynomial order must be non-negative")
    if values.size <= order:
        raise ValueError("record length must exceed polynomial order")
    coefficients = np.polyfit(time, values, order)
    trend = np.polyval(coefficients, time)
    return values - trend, coefficients
