# ABOUTME: Offshore O&M vessel access workability (Hs, Tp, wind limits) and
# ABOUTME: expected standby / downtime cost trade-off across vessel types.
"""O&M access workability and standby-cost trade-off (#5947, first slice).

Each vessel type (CTV, SOV, jack-up, ...) has access limits on significant
wave height (required), and optionally on peak period and wind speed. A metocean hour is
*workable* for a vessel when every limit it sets is met (equality passes, via
:func:`digitalmodel.common.limits.within_limit_each`). A NaN or negative
(missing, such as -99) reading is not workable and stays in the record.

With workable fraction ``p`` the expected calendar time of a task needing
``task_hours`` of workable time is ``task_hours / p`` (screening estimate that
ignores window persistence); standby is the difference. Cost per vessel:

* ``vessel_cost   = calendar_hours / 24 x day_rate``
* ``downtime_cost = calendar_hours x downtime_cost_per_hour`` (lost generation)

``p = 0`` gives infinite hours and cost with ``feasible = False``. Costs share
one caller-chosen currency unit.

Window persistence (#5947, second slice). The fraction ``p`` ignores how workable
hours are grouped. :func:`access_windows` counts the spells of consecutive workable
rows (every limit met in each row) and the hours inside spells at least
``task_hours`` long, the usable windows for a task that cannot be split. Passing
``time_step_hours`` to :func:`om_tradeoff` adds those columns to the table.

Forecast uncertainty: ``alpha`` (0 < alpha <= 1, default 1) multiplies the Hs
limit, so an hour is workable on Hs when ``Hs <= alpha x hs_max_m``. This is the
form of the DNV-ST-N001 alpha factor for weather-restricted operations; the
caller supplies the value, and no table of alpha values is embedded here.
"""

from __future__ import annotations

import math
from dataclasses import dataclass
from typing import Optional, Sequence

import numpy as np
import pandas as pd

from digitalmodel.common import validate as _v
from digitalmodel.common.limits import within_limit_each

# Metocean column for each limit (Hs required; Tp and wind optional).
LIMIT_COLUMNS = {"hs_max_m": "hs_m", "tp_max_s": "tp_s", "wind_max_ms": "wind_speed_ms"}


@dataclass(frozen=True)
class AccessLimits:
    """Access limits and charter day rate of one vessel type."""

    vessel: str
    hs_max_m: float
    day_rate: float
    tp_max_s: Optional[float] = None
    wind_max_ms: Optional[float] = None

    def __post_init__(self) -> None:
        # Hs is required: a None Hs limit would skip the Hs check and pass
        # every hour, even with all Hs readings missing. Tp and wind are optional.
        object.__setattr__(self, "hs_max_m", _v.positive("hs_max_m", self.hs_max_m))
        for name in ("tp_max_s", "wind_max_ms"):
            value = getattr(self, name)
            if value is not None:
                object.__setattr__(self, name, _v.positive(name, value))
        object.__setattr__(self, "day_rate", _v.non_negative("day_rate", self.day_rate))


def _alpha(alpha: float) -> float:
    value = _v.positive("alpha", alpha)
    if value > 1:
        raise ValueError(f"alpha must be at most 1, got {value}")
    return value


def workable_hours(metocean: pd.DataFrame, limits: AccessLimits, *, alpha: float = 1.0) -> np.ndarray:
    """Boolean per metocean row: every limit of ``limits`` met (Hs against alpha x limit)."""
    if len(metocean) == 0:
        raise ValueError("metocean series has no rows")
    factor = _alpha(alpha)
    ok = np.ones(len(metocean), dtype=bool)
    for field, column in LIMIT_COLUMNS.items():
        limit = getattr(limits, field)
        if limit is None:
            continue
        if column not in metocean.columns:
            raise ValueError(
                f"{limits.vessel}: metocean is missing column {column!r} for {field}"
            )
        if field == "hs_max_m":
            limit = factor * limit
        if any(isinstance(value, (bool, np.bool_)) for value in metocean[column]):
            raise ValueError(f"{column} contains a boolean measurement")
        values = pd.to_numeric(metocean[column], errors="coerce").to_numpy(dtype=float)
        ok &= (values >= 0) & within_limit_each(values, limit)
    return ok


def access_workability(metocean: pd.DataFrame, limits: AccessLimits, *, alpha: float = 1.0) -> float:
    """Fraction (0-1) of metocean rows workable for ``limits``."""
    return float(workable_hours(metocean, limits, alpha=alpha).mean())


def access_windows(
    metocean: pd.DataFrame,
    limits: AccessLimits,
    *,
    time_step_hours: float,
    task_hours: float,
    alpha: float = 1.0,
) -> dict:
    """Spells of consecutive workable rows and the usable ones for a task of ``task_hours``.

    Each row stands for ``time_step_hours``. A window is usable when its duration is at
    least ``task_hours`` (equality passes). Returns the window durations in time order,
    their count and longest, the usable count and the percentage of record hours inside
    usable windows (``usable_window_pct``).
    """
    step = _v.positive("time_step_hours", time_step_hours)
    task = _v.positive("task_hours", task_hours)
    ok = workable_hours(metocean, limits, alpha=alpha)
    windows, run = [], 0
    for flag in ok:
        if flag:
            run += 1
        elif run:
            windows.append(run * step)
            run = 0
    if run:
        windows.append(run * step)
    usable = [w for w in windows if within_limit_each(np.array([task]), w)[0]]
    record = len(ok) * step
    return {
        "vessel": limits.vessel,
        "windows_hours": windows,
        "window_count": len(windows),
        "longest_window_hours": max(windows, default=0.0),
        "usable_window_count": len(usable),
        "usable_window_pct": 100.0 * sum(usable) / record,
    }


def om_tradeoff(
    metocean: pd.DataFrame,
    vessels: Sequence[AccessLimits],
    *,
    task_hours: float,
    downtime_cost_per_hour: float = 0.0,
    time_step_hours: Optional[float] = None,
    alpha: float = 1.0,
) -> pd.DataFrame:
    """Per-vessel workability, expected standby and cost, cheapest first.

    With ``time_step_hours`` the table also gives the window columns of
    :func:`access_windows` (usable windows for an unsplit task of ``task_hours``).
    """
    task = _v.positive("task_hours", task_hours)
    downtime = _v.non_negative("downtime_cost_per_hour", downtime_cost_per_hour)
    if not vessels:
        raise ValueError("vessels must not be empty")
    rows = []
    for limits in vessels:
        p = access_workability(metocean, limits, alpha=alpha)
        calendar = task / p if p > 0 else math.inf
        # inf x 0 is NaN, so an infeasible vessel's costs are set to inf.
        vessel_cost = calendar / 24.0 * limits.day_rate if p > 0 else math.inf
        downtime_cost = calendar * downtime if p > 0 else math.inf
        rows.append(
            {
                "vessel": limits.vessel,
                "workability_pct": 100.0 * p,
                "calendar_hours": calendar,
                "standby_hours": calendar - task,
                "vessel_cost": vessel_cost,
                "downtime_cost": downtime_cost,
                "total_cost": vessel_cost + downtime_cost,
                "feasible": p > 0,
            }
        )
        if time_step_hours is not None:
            win = access_windows(metocean, limits, time_step_hours=time_step_hours,
                                 task_hours=task, alpha=alpha)
            rows[-1].update({k: win[k] for k in ("window_count", "longest_window_hours",
                                                 "usable_window_count", "usable_window_pct")})
    out = pd.DataFrame(rows)
    return out.sort_values("total_cost", kind="mergesort").reset_index(drop=True)
