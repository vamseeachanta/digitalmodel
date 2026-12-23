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
one caller-chosen currency unit. DNV-ST-N001 alpha factors are not applied.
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


def access_workability(metocean: pd.DataFrame, limits: AccessLimits) -> float:
    """Fraction (0-1) of metocean rows workable for ``limits``."""
    if len(metocean) == 0:
        raise ValueError("metocean series has no rows")
    ok = np.ones(len(metocean), dtype=bool)
    for field, column in LIMIT_COLUMNS.items():
        limit = getattr(limits, field)
        if limit is None:
            continue
        if column not in metocean.columns:
            raise ValueError(
                f"{limits.vessel}: metocean is missing column {column!r} for {field}"
            )
        values = pd.to_numeric(metocean[column], errors="coerce").to_numpy(dtype=float)
        ok &= (values >= 0) & within_limit_each(values, limit)
    return float(ok.mean())


def om_tradeoff(
    metocean: pd.DataFrame,
    vessels: Sequence[AccessLimits],
    *,
    task_hours: float,
    downtime_cost_per_hour: float = 0.0,
) -> pd.DataFrame:
    """Per-vessel workability, expected standby and cost, cheapest first."""
    task = _v.positive("task_hours", task_hours)
    downtime = _v.non_negative("downtime_cost_per_hour", downtime_cost_per_hour)
    if not vessels:
        raise ValueError("vessels must not be empty")
    rows = []
    for limits in vessels:
        p = access_workability(metocean, limits)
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
    out = pd.DataFrame(rows)
    return out.sort_values("total_cost", kind="mergesort").reset_index(drop=True)
