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

import math
from dataclasses import dataclass

import numpy as np

from digitalmodel.weather_window.workflow import assess_weather_window
from digitalmodel.common.limits import within_limit_each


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

    A wind limit requires one wind speed (m/s at the working height) per
    wave record. Missing and negative speeds count as unworkable.
    """
    hs = np.asarray(hs, dtype=float)
    n = hs.size
    ok = np.isfinite(hs) & (hs >= 0) & within_limit_each(hs, op.hs_limit_m)
    if op.wind_limit_ms is not None:
        w = np.asarray(wind, dtype=float)
        if wind is None or w.shape != hs.shape:
            raise ValueError("wind must have one speed per wave record when wind_limit_ms is set")
        ok &= np.isfinite(w) & (w >= 0) & within_limit_each(w, op.wind_limit_ms)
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


def scour_rock_mass_t(diameter_m: float, d: dict) -> float:
    """Rock mass (t, rounded up) of the scour protection around one monopile.

    As ORBIT ``ScourProtectionDesign`` (orbit-nrel 1.3.1,
    ``ORBIT/phases/design/scour_protection_design.py``), which cites
    DNV-OS-J101 (May 2014): a layer of ``thickness_m`` from the pile wall to
    r = D / 2 + S / tan(phi), with scour depth S = ``scour_depth_over_d`` x D.
    """
    r_pile = diameter_m / 2.0
    r = r_pile + d["scour_depth_over_d"] * diameter_m / math.tan(math.radians(d["friction_angle_deg"]))
    volume = math.pi * d["thickness_m"] * (r**2 - r_pile**2)
    return float(math.ceil(d["rock_density_kg_m3"] * volume / 1000.0))


def scour_port_hours_per_pile(rock_t: float, d: dict) -> float:
    """Loading and transit hours per pile for the rock vessel.

    The vessel fills up at each call, so it serves floor(capacity / rock mass)
    piles per trip (ORBIT ``install_scour_protection``). Sailing between piles
    is left out (about 0.3 h at 6 km/h and 7 rotor diameters).
    """
    piles = math.floor(d["vessel_capacity_t"] / rock_t)
    if piles < 1:
        raise ValueError(f"rock mass {rock_t:.0f} t exceeds the vessel capacity {d['vessel_capacity_t']} t")
    return (d["load_hours"] + 2.0 * d["port_distance_km"] / d["transit_km_per_h"]) / piles
