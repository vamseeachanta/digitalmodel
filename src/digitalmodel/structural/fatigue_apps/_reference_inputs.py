"""Shared CSV and time basis for the reference-load processors."""

import numpy as np
import pandas as pd


def condition_rows(path):
    """Read the documented CSV headers or their original display labels."""
    columns = {
        "condition_id": "Row", "wind_speed": "Wind Speed (m/s)", "wind_direction": "Wind Dir (°)",
        "hs": "Hs (m)", "tp": "Tp (s)", "wave_direction": "Wave Dir (°)",
        "occurrence_pct": "Occurrence (%)",
    }
    frame = pd.read_csv(path).rename(columns={v: k for k, v in columns.items()})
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
    wind = np.asarray(wind_time, dtype=float)
    wave = np.asarray(wave_time, dtype=float)
    if (len(wind) < 2 or not np.array_equal(wind, wave)
            or not np.isfinite(wind).all() or not (np.diff(wind) > 0).all()):
        raise ValueError("wind and wave timestamps must match and increase strictly")
    return float(wind[-1] - wind[0])
