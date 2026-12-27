"""Time columns as float seconds, shared by the signal-processing readers."""

from datetime import date

import numpy as np
import pandas as pd

from digitalmodel.common.validate import finite_values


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
