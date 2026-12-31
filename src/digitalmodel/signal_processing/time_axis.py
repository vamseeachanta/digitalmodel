"""Time columns as float seconds, shared by the signal-processing readers."""

from datetime import date

import numpy as np
import pandas as pd

from digitalmodel.common.validate import finite_values, non_negative


def uniform_step(times: np.ndarray, *, atol: float = 0.0) -> float | None:
    """Mean step for a vector of finite real seconds, else None.

    Require at least two increasing, uniformly spaced stamps. The absolute
    tolerance must be a finite non-negative number of seconds.
    """
    atol = non_negative("atol", atol)
    try:
        times = finite_values("time", times)
    except ValueError:
        return None
    if times.ndim != 1 or times.size < 2:
        return None
    steps = np.diff(times)
    if not np.isfinite(steps).all() or np.any(steps <= 0):
        return None
    mean = (times[-1] - times[0]) / steps.size
    precision = 4 * np.spacing(np.max(np.abs(times)))
    if np.allclose(steps, mean, rtol=1e-6, atol=max(atol, precision)):
        return mean

    # Decimal CSV clocks round each stamp by at most half a tick. Steps
    # therefore span at most one tick, and the error relative to the line
    # through the rounded endpoints cannot accumulate beyond one tick.
    for places in range(4, 10):
        tick = 10.0 ** -places
        if np.ptp(steps) > tick + 2 * precision:
            break
        if np.all(np.abs(times - np.round(times, places)) <= precision):
            expected = np.linspace(times[0], times[-1], times.size)
            if np.all(np.abs(times - expected) <= tick + precision):
                return mean
            break
    return None


def elapsed_seconds(values, name: str) -> np.ndarray:
    """Return a time column as float seconds.

    Accepted domain:

    - real numbers (seconds), returned unchanged;
    - ``datetime64`` values, naive or zone-aware, and an object column of
      ``datetime``, ``date`` or ``pd.Timestamp`` values (an Excel ``Time``
      column, a column of calendar dates), returned as seconds after the
      first sample;
    - ``timedelta64`` values, returned as their length in seconds.

    Refused with ``ValueError`` or ``TypeError``: NaN, NaT, None, booleans,
    complex values, text, masked entries and a mix of times and numbers.
    Numbers are checked by ``digitalmodel.common.validate.finite_values``.
    An empty column gives an empty array.
    """
    values = pd.Series(values)
    if not len(values):
        return np.array([], dtype=float)
    if values.dtype.kind == "O" and all(isinstance(item, (date, pd.Timestamp)) for item in values):
        values = pd.to_datetime(values, errors="raise")
    if values.dtype.kind in "Mm":
        if values.isna().any():
            raise ValueError(f"{name} has a missing time")
        if values.dtype.kind == "M":
            values = values - values.iloc[0]
        return values.dt.total_seconds().to_numpy(dtype=float)
    return finite_values(name, values)
