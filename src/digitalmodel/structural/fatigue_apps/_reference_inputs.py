"""Shared CSV and time basis for the reference-load processors."""

import csv
import re

import numpy as np
import pandas as pd

from digitalmodel.common.validate import finite_values

# A time header in seconds: "time", "Time (s)", "time [s]", "time_s", "Time s".
_TIME_HEADER = re.compile(r"time(?:\s*\(s\)|\s*\[s\]|[\s_]s)?", re.IGNORECASE)


class TimestampError(ValueError):
    """A history whose timestamps cannot fix its duration; never read as missing."""


def read_unique_csv(path, encoding=None):
    """Read a CSV after refusing repeated header names.

    pandas renames a repeated header (``x`` and ``x.1``) before any check on the
    frame can see it, so the raw header row is compared first.
    """
    with open(path, newline="", encoding=encoding) as handle:
        header = next(csv.reader(handle), [])
    names = [name.strip() for name in header]
    repeated = sorted({name for name in names if names.count(name) > 1})
    if repeated:
        raise ValueError(f"Repeated CSV column headers {repeated} in {path}")
    return pd.read_csv(path, encoding=encoding)


def time_column(frame, path=""):
    """Return the one column named as time in seconds.

    A leading CSV index or any other first column is not taken as time.
    """
    matches = [col for col in frame.columns if _TIME_HEADER.fullmatch(str(col).strip())]
    if len(matches) != 1:
        found = "no" if not matches else f"ambiguous {matches} as"
        raise TimestampError(f"{path}: {found} timestamp column in seconds "
                             f"(expected one of time, Time (s), time [s], time_s)")
    return matches[0]


def condition_rows(path):
    """Read the documented CSV headers or their original display labels."""
    columns = {
        "condition_id": "Row", "wind_speed": "Wind Speed (m/s)", "wind_direction": "Wind Dir (°)",
        "hs": "Hs (m)", "tp": "Tp (s)", "wave_direction": "Wave Dir (°)",
        "occurrence_pct": "Occurrence (%)",
    }
    frame = read_unique_csv(path).rename(columns={v: k for k, v in columns.items()})
    missing = columns.keys() - set(frame.columns)
    if missing or frame.columns.has_duplicates:
        raise ValueError(f"Expected unique fatigue condition columns, missing {sorted(missing)}")
    values = frame[list(columns)].to_numpy(dtype=float)
    if not len(values) or not np.isfinite(values).all():
        raise ValueError("Expected finite fatigue conditions")
    for key, speed, wind, hs, tp, wave, occurrence in values:
        if not key.is_integer():
            raise ValueError("condition_id must be an integer")
        yield int(key), speed, wind, hs, tp, wave, occurrence


def elapsed_seconds(wind_time, wave_time):
    """Adding samples by index requires a common increasing time grid."""
    try:
        wind = finite_values("wind timestamp", wind_time)
        wave = finite_values("wave timestamp", wave_time)
    except (TypeError, ValueError) as exc:
        raise TimestampError(f"wind and wave timestamps must be finite seconds: {exc}") from exc
    if (wind.ndim != 1 or len(wind) < 2 or not np.array_equal(wind, wave)
            or not (np.diff(wind) > 0).all()):
        raise TimestampError("wind and wave timestamps must match and increase strictly")
    return float(wind[-1] - wind[0])
