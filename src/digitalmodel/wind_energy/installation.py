"""Installation layer: campaign duration from a measured sea-state series.

Each unit operation (one monopile, one turbine, one cable section) is a list
of steps; each step needs a continuous window with Hs (and, for crane lifts,
wind) at or below the vessel limit.
The campaign walks the hourly series from a start date, waits for each window
in turn and repeats the year if it runs past the end. The elapsed time,
including waiting on weather, sets the vessel days that the cost layer
prices.

Workability statistics reuse :func:`digitalmodel.weather_window.workflow.assess_weather_window`.
"""

from __future__ import annotations

from dataclasses import dataclass

import numpy as np

from digitalmodel.weather_window.workflow import assess_weather_window


@dataclass
class Operation:
    """A repeated installation operation.

    ``steps_hours`` are the weather-limited steps for one unit; each step needs
    its own continuous window (as in NREL's ORBIT, where every task is checked
    against the vessel limits). ``port_transit_hours_per_unit`` covers loading
    and transit, which are not checked against the site sea state here.
    """

    name: str
    units: int
    steps_hours: list[float]
    hs_limit_m: float
    vessel: str
    port_transit_hours_per_unit: float = 0.0
    wind_limit_ms: float | None = None

    @property
    def hours_per_unit(self) -> float:
        return float(sum(self.steps_hours))


def fill_short_gaps(hs, max_gap_hours: int = 6) -> np.ndarray:
    """Linear fill of gaps up to ``max_gap_hours``; longer gaps stay missing."""
    hs = np.asarray(hs, dtype=float).copy()
    bad = ~np.isfinite(hs)
    if not bad.any():
        return hs
    idx = np.arange(hs.size)
    filled = np.interp(idx, idx[~bad], hs[~bad])
    # measure gap lengths
    run_start = None
    for i in range(hs.size + 1):
        is_bad = i < hs.size and bad[i]
        if is_bad and run_start is None:
            run_start = i
        elif not is_bad and run_start is not None:
            if i - run_start <= max_gap_hours:
                hs[run_start:i] = filled[run_start:i]
            run_start = None
    return hs


def _workable_run(ok: np.ndarray) -> np.ndarray:
    """Consecutive workable hours starting at each index (series repeated twice)."""
    run = np.zeros(ok.size, dtype=int)
    count = 0
    for i in range(ok.size - 1, -1, -1):
        count = count + 1 if ok[i] else 0
        run[i] = count
    return run


def simulate_operation(hs, op: Operation, start_hour: int = 0, wind=None) -> dict:
    """Elapsed hours for ``op.units`` sequential weather-limited operations.

    ``wind`` (optional, m/s at the working height) is checked against
    ``op.wind_limit_ms``. Missing records count as not workable.
    """
    hs = np.asarray(hs, dtype=float)
    n = hs.size
    ok = np.isfinite(hs) & (hs <= op.hs_limit_m)
    if op.wind_limit_ms is not None and wind is not None:
        w = np.asarray(wind, dtype=float)
        ok &= np.isfinite(w) & (w <= op.wind_limit_ms)
    run = _workable_run(np.concatenate([ok] * 3))  # campaigns may run into later years
    t = start_hour
    waiting = 0
    port = int(np.ceil(op.port_transit_hours_per_unit))
    for _ in range(op.units):
        for step in op.steps_hours:
            need = max(int(np.ceil(step)), 1)
            cand = np.flatnonzero(run[t:] >= need)
            if cand.size == 0:
                raise ValueError(f"no {need} h window for {op.name}")
            s = t + int(cand[0])
            waiting += s - t
            t = s + need
        t += port
        if t >= 2 * n:
            raise ValueError(f"campaign {op.name} runs beyond two years")
    elapsed = t - start_hour
    longest = max(int(np.ceil(x)) for x in op.steps_hours)
    stats = assess_weather_window(list(np.where(ok, 0.0, 1.0)), 0.5, float(longest), time_step_hours=1.0)
    return {
        "operation": op.name,
        "vessel": op.vessel,
        "units": op.units,
        "working_hours": int(op.units * sum(max(int(np.ceil(x)), 1) for x in op.steps_hours)),
        "port_transit_hours": op.units * port,
        "waiting_hours": int(waiting),
        "elapsed_days": elapsed / 24.0,
        # hours in weather windows at least the longest step / record hours
        "workability_pct": float(stats["workability_pct"]),
        # all hours within the Hs and wind limits / record hours
        "calm_hours_pct": float(stats["calm_hours_pct"]),
        "viable_windows_per_year": int(stats["num_viable_windows"]),
        "longest_step_hours": longest,
        "hs_limit_m": op.hs_limit_m,
        "wind_limit_ms": op.wind_limit_ms,
    }
