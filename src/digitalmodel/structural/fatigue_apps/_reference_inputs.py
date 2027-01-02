"""Shared CSV and time basis for the reference-load processors."""

import re

import numpy as np

from digitalmodel.common.validate import finite, finite_values, in_range, non_negative, positive
from digitalmodel.structural.fatigue_apps._reference_csv import read_unique_csv

# A time header in seconds: "time", "Time (s)", "time [s]", "time_s", "Time s".
_TIME_HEADER = re.compile(r"time(?:\s*\(s\)|\s*\[s\]|[\s_]s)?", re.IGNORECASE)


class TimestampError(ValueError):
    """A history whose timestamps cannot fix its duration; never read as missing."""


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


def _validate_condition(condition):
    """Check finite directions, nonnegative wind and waves, period and occurrence."""
    if not hasattr(condition, "occurrence"):
        raise TypeError("Expected a fatigue condition or sea state")
    in_range("occurrence", condition.occurrence, 0, 100)
    non_negative("wind_speed", condition.wind_speed)
    non_negative("hs", condition.hs)
    if condition.hs > 0:
        positive("tp", condition.tp)
    else:
        non_negative("tp", condition.tp)
    finite("wind_dir", condition.wind_dir)
    finite("wave_dir", condition.wave_dir)


def condition_rows(path):
    """Read a nonblank CSV path with seven finite fields and integer IDs.

    Each field must have exactly one heading across both spellings, ignoring
    surrounding whitespace.
    """
    columns = {
        "condition_id": "Row", "wind_speed": "Wind Speed (m/s)", "wind_direction": "Wind Dir (°)",
        "hs": "Hs (m)", "tp": "Tp (s)", "wave_direction": "Wave Dir (°)",
        "occurrence_pct": "Occurrence (%)",
    }
    frame = read_unique_csv(path)
    frame.columns = frame.columns.str.strip()
    frame.rename(columns={v: k for k, v in columns.items()}, inplace=True)
    missing = columns.keys() - set(frame.columns)
    if frame.columns.has_duplicates:
        repeated = frame.columns[frame.columns.duplicated()].tolist()
        raise ValueError(f"Expected unique fatigue condition columns, repeated {repeated}")
    if missing:
        raise ValueError(f"Missing fatigue condition columns: {sorted(missing)}")
    values = finite_values("fatigue conditions", frame[list(columns)].to_numpy())
    if not len(values):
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
