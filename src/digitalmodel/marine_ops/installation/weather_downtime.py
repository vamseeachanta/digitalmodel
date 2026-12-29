"""Historical, hourly Hs replay. Every interval is [timestamp, timestamp + 1 hour)."""
from __future__ import annotations

from collections.abc import Sequence
from dataclasses import dataclass
from numbers import Integral, Real

import numpy as np
import pandas as pd


@dataclass(frozen=True)
class Activity:
    """ASSUMED or externally qualified limit in metres; equality is unworkable."""
    name: str
    hours: int
    hs_limit_m: float
    interruptible: bool = False

    def __post_init__(self):
        if not isinstance(self.name, str) or not self.name.strip():
            raise ValueError("activity name is required")
        if isinstance(self.hours, bool) or not isinstance(self.hours, Integral) or self.hours < 1:
            raise ValueError("hours must be a positive integer")
        object.__setattr__(self, "hours", int(self.hours))
        if (isinstance(self.hs_limit_m, bool) or not isinstance(self.hs_limit_m, Real)
                or not np.isfinite(self.hs_limit_m) or self.hs_limit_m <= 0):
            raise ValueError("hs_limit_m must be finite and positive")
        if not isinstance(self.interruptible, bool):
            raise ValueError("interruptible must be a boolean")


@dataclass(frozen=True)
class CampaignResult:
    finish: pd.Timestamp
    wait_hours: dict[str, int]


class HourlyCampaign:
    """Pre-index eligible hours or full window starts once for repeated replays.

    A missing timestamp or NaN breaks a window. The grid spans the supplied
    endpoints. Supply explicit NaNs for any leading or trailing missing hours.
    Naive timestamps denote UTC. No weather beyond the last hour is assumed.
    """

    def __init__(self, hs: pd.Series, activities: Sequence[Activity]):
        index = hs.index
        if (not isinstance(index, pd.DatetimeIndex) or index.empty or index.hasnans
                or not index.is_unique or not index.is_monotonic_increasing):
            raise ValueError("expected unique, increasing hourly timestamps")
        index = index.tz_localize("UTC") if index.tz is None else index.tz_convert("UTC")
        if not index.equals(index.floor("h")):
            raise ValueError("timestamps must lie on UTC hour boundaries")
        self._grid = pd.date_range(index[0], index[-1], freq="h")
        if any(isinstance(value, (bool, np.bool_)) for value in hs):
            raise ValueError("Hs must be a measurement, not a boolean")
        series = hs.set_axis(index).reindex(self._grid)
        values = series.to_numpy(dtype=float, na_value=np.nan)
        if np.isinf(values).any() or (values < 0).any():
            raise ValueError("Hs must be nonnegative metres or missing")
        if not activities or len({a.name for a in activities}) != len(activities):
            raise ValueError("provide activities with distinct names")
        self._steps = []
        for activity in activities:
            # Strict: work stops when the recorded Hs reaches the limit.
            workable = values < activity.hs_limit_m
            if activity.interruptible:
                eligible = np.flatnonzero(workable)
            else:
                # A window is eligible if the prefix count of bad hours is unchanged.
                bad = np.r_[0, np.cumsum(~workable)]
                length = activity.hours
                eligible = np.flatnonzero(bad[length:] == bad[:-length])
            self._steps.append((activity, eligible))

    def simulate(self, start: pd.Timestamp) -> CampaignResult | None:
        """Advance in sequence. None means the record ends before completion."""
        start = pd.Timestamp(start)
        start = start.tz_localize("UTC") if start.tz is None else start.tz_convert("UTC")
        if start not in self._grid:
            raise ValueError("start must be an hour boundary within the series")
        cursor = self._grid.get_loc(start)
        wait = {}
        for activity, eligible in self._steps:
            first = eligible.searchsorted(cursor)
            if activity.interruptible:
                last = first + activity.hours - 1
                if last >= len(eligible):
                    return None
                end = int(eligible[last]) + 1
            else:
                if first >= len(eligible):
                    return None
                end = int(eligible[first]) + activity.hours
            wait[activity.name] = end - cursor - activity.hours
            cursor = end
        return CampaignResult(self._grid[0] + pd.Timedelta(hours=cursor), wait)


def find_persistence_window(hs: pd.Series, start: pd.Timestamp, window_hours: int,
                            hs_limit_m: float) -> pd.Timestamp | None:
    """First start at or after start with the entire window strictly below limit."""
    window = Activity("window", window_hours, hs_limit_m)
    result = HourlyCampaign(hs, [window]).simulate(start)
    if result is None:
        return None
    return result.finish - pd.Timedelta(hours=window_hours)


def downtime_by_start_month(wait_hours: pd.Series) -> dict[int, dict]:
    """Pool UTC starts across years. Exclude NaN (right censored) from quantiles."""
    index = wait_hours.index
    if not isinstance(index, pd.DatetimeIndex) or index.hasnans or not index.is_unique:
        raise ValueError("expected distinct dated campaign starts")
    if index.tz is not None:
        index = index.tz_convert("UTC")
    if np.isinf(wait_hours).any() or (wait_hours < 0).any():
        raise ValueError("downtime must be nonnegative hours or missing")
    summary = {}
    for month, group in wait_hours.groupby(index.month):
        days = group.dropna() / 24
        entry = {"attempted": len(group), "completed": len(days)}
        for p in (50, 80, 90):
            entry[f"p{p}_days"] = float(days.quantile(p / 100)) if len(days) else None
        entry["mean_days"] = float(days.mean()) if len(days) else None
        summary[int(month)] = entry
    return summary
