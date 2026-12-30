"""Lookup tables: weather windows and scatter-diagram workability (P14 module 28).

Each cell calls the module code and repeats no formula:

* :class:`digitalmodel.orcaflex.weather_window.OperabilityInput`, workability
  from an Hs-Tp scatter diagram with an Hs limit and an optional Tp limit
  (bins at their upper edges, result rounded to 0.1 %);
* :func:`digitalmodel.marine_ops.installation.operability.weather_window_operability`,
  the function the Deckhand tool ``scatter_workability`` is ported from (one Hs
  limit, or one Hs limit per Tp column; unrounded);
* :func:`digitalmodel.weather_window.workflow.assess_weather_window`, the
  function the Deckhand tool ``weather_window`` is ported from: persistence
  windows of an Hs series, usable-window workability and calm hours;
* :meth:`digitalmodel.orcaflex.weather_window.WoWEstimate.replay_wow_hours`,
  the mean wait to the next full window;
* :func:`digitalmodel.marine_ops.installation.weather_downtime.find_persistence_window`,
  the first start of a full window (strictly below the limit);
* :func:`digitalmodel.weather_window.om_workability.access_windows` and
  :func:`~digitalmodel.weather_window.om_workability.access_workability`,
  persistence with an Hs limit, a Tp limit and the forecast factor alpha.

Data (public): NDBC station 46042, 2019, one Hs and Tp (dominant period)
reading per hour, 8760 hours of which 95 are missing (see
``scripts/lookup/prepare_weather_data.py``). The sample scatter diagram is
built from the same hours (0.5 m by 1 s bins, counted at their upper edges),
so scatter workability and time-domain workability can be compared cell by
cell. The module's own synthetic default scatter diagram is the second
scatter table.

Contingency enters twice, as the modules define it: the contingency time T_C
is added to the planned operation time T_POP (the operation reference period
T_R = T_POP + T_C), and the forecast factor alpha multiplies the Hs limit.

Tables (see ``docs/lookup/weather/README.md``): ``scatter_ndbc``,
``scatter_default``, ``persistence``, ``access`` and ``persistence_tool`` (a
300-point, 3-hourly excerpt that the Deckhand tool accepts).
"""

from __future__ import annotations

import bisect
import csv
import math
import re
from functools import lru_cache
from numbers import Integral
from pathlib import Path
from typing import Mapping, Optional, Sequence

import numpy as np
import pandas as pd

from digitalmodel.common import validate
from digitalmodel.common.limits import within_limit, within_limit_each
from digitalmodel.lookup.invariants import Invariant, Monotone, NoNaN, RowRule, Violation
from digitalmodel.lookup.table import LookupResult, Table, _num, lookup, sweep
from digitalmodel.marine_ops.installation.models import OperabilityResult
from digitalmodel.marine_ops.installation.operability import weather_window_operability
from digitalmodel.marine_ops.installation.weather_downtime import find_persistence_window
from digitalmodel.orcaflex.weather_window import OperabilityInput, ScatterDiagram, WoWEstimate
from digitalmodel.weather_window.om_workability import (
    AccessLimits,
    access_windows,
    access_workability,
)
from digitalmodel.weather_window.workflow import assess_weather_window

__all__ = [
    "TABLES",
    "AXES",
    "MAX_CELLS",
    "SERIES_CSV",
    "HS_EDGES",
    "TP_EDGES",
    "TARGET_PCT",
    "TOOL_EXCERPT",
    "load_series",
    "scatter_from_series",
    "scatter",
    "scatter_cell",
    "persistence_cell",
    "access_cell",
    "tool_cell",
    "build_table",
    "build_all",
    "SumOnly",
    "invariants",
    "PROBES",
    "KNOWN_CAUSES",
    "KNOWN_BREAKS",
    "range_probes",
    "lookup_weather",
]

TABLES = ("scatter_ndbc", "scatter_default", "persistence", "access", "persistence_tool")

SERIES_CSV = Path(__file__).resolve().parents[3] / "docs" / "lookup" / "weather" / "ndbc_46042_2019_hourly.csv"

#: Upper bin edges of the NDBC scatter diagram: Hs 0.5 to 8.0 m, Tp 4 to 22 s.
HS_EDGES = tuple(0.5 * k for k in range(1, 17))
TP_EDGES = tuple(float(k) for k in range(4, 23))

#: Workability target of the scatter tables' pass flag (%), fixed so that the
#: tool refines where a pass turns to a fail.
TARGET_PCT = 80.0

#: The ``persistence_tool`` series: 300 readings, every third hour from this
#: hour index (2019-03-28 16:00 UTC), inside a 1496-hour stretch with no
#: missing hour.
TOOL_EXCERPT = {"start_index": 2080, "points": 300, "step_hours": 3}

#: A Tp limit above every reading, used for "no Tp limit" in the access table.
TP_NONE = 30.0


def _probe(x: float) -> list:
    """A bin edge and a value 1e-8 below it (outside the 1e-9 limit tolerance)."""
    return [x * (1.0 - 1e-8), x]


def _edges_with_probes(edges: Sequence[float]) -> list:
    out = []
    for e in edges:
        out.extend(_probe(e))
    return out


AXES = {
    # scatter tables: every bin edge with a probe just below it, plus the ends
    "s_hs_limit_m": [0.1, 0.25, *_edges_with_probes(HS_EDGES), 9.0],
    "s_tp_limit_s": [3.0, *_edges_with_probes(TP_EDGES), 25.0],
    # persistence table
    "hs_limit_m": [0.5, 0.75, 1.0, 1.25, 1.5, 1.75, 2.0, 2.25, 2.5, 2.75, 3.0, 3.5, 4.0, 4.5,
                   5.0, 6.0, 8.0],
    "duration_h": [1.0, 2.0, 3.0, 4.0, 6.0, 8.0, 12.0, 18.0, 24.0, 36.0, 48.0, 72.0, 96.0,
                   120.0, 168.0],
    "contingency_h": [0.0, 1.0, 2.0, 4.0, 6.0, 12.0, 24.0, 48.0],
    # access table
    "a_hs_limit_m": [0.5, 1.0, 1.5, 2.0, 2.5, 3.0, 3.5, 4.0, 5.0, 6.0, 8.0],
    "a_tp_limit_s": [4.0, 6.0, 8.0, 10.0, 12.0, 14.0, 16.0, 18.0, 22.0, TP_NONE],
    "task_h": [1.0, 3.0, 6.0, 12.0, 24.0, 48.0, 72.0, 120.0, 168.0],
    "alpha": [0.5, 0.6, 0.7, 0.8, 0.9, 1.0],
    # persistence_tool table (3-hourly excerpt)
    "t_hs_limit_m": [0.75, 1.0, 1.25, 1.5, 1.75, 2.0, 2.25, 2.5, 3.0, 3.5, 4.0, 5.0],
    "t_duration_h": [1.0, 3.0, 6.0, 9.0, 12.0, 18.0, 24.0, 36.0, 48.0, 72.0, 96.0],
    "t_contingency_h": [0.0, 3.0, 6.0, 12.0, 24.0],
}

MAX_CELLS = {"scatter_ndbc": 20_000, "scatter_default": 20_000, "persistence": 16_000,
             "access": 30_000, "persistence_tool": 6_000}

_GRID_KEYS = {
    "scatter_ndbc": ("s_hs_limit_m", "s_tp_limit_s"),
    "scatter_default": ("s_hs_limit_m", "s_tp_limit_s"),
    "persistence": ("hs_limit_m", "duration_h", "contingency_h"),
    "access": ("a_hs_limit_m", "a_tp_limit_s", "task_h", "alpha"),
    "persistence_tool": ("t_hs_limit_m", "t_duration_h", "t_contingency_h"),
}
_RENAME = {"s_hs_limit_m": "hs_limit_m", "s_tp_limit_s": "tp_limit_s",
           "a_hs_limit_m": "hs_limit_m", "a_tp_limit_s": "tp_limit_s",
           "t_hs_limit_m": "hs_limit_m", "t_duration_h": "duration_h",
           "t_contingency_h": "contingency_h"}


def _axis(name: str, value) -> float:
    """Check the original scalar before the sweep or a cell converts it."""
    try:
        if name == "contingency_h":
            return validate.non_negative(name, value)
        if name == "alpha":
            return validate.in_range(name, value, 0, 1, low_inclusive=False)
        return validate.positive(name, value)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc


def _sequence(name, values):
    if (isinstance(values, (str, bytes, bytearray)) or not hasattr(values, "__iter__")
            or isinstance(values, np.ndarray) and values.ndim == 0):
        raise ValueError(f"{name} needs a numeric sequence")
    return values


def _edges(name, values):
    edges = [_axis(name, v) for v in _sequence(name, values)]
    if not edges or any(a >= b for a, b in zip(edges, edges[1:])):
        raise ValueError(f"{name} must be nonempty and strictly increasing")
    return edges


def _reading(name, value):
    if isinstance(value, (float, np.floating)) and math.isnan(value):
        return math.nan
    return _axis(name, value)


# ---------------------------------------------------------------------------
# Data
# ---------------------------------------------------------------------------
@lru_cache(maxsize=1)
def _default_series():
    return _read_series(SERIES_CSV)


def load_series(path: str | Path | None = None) -> tuple:
    """Return times, Hs and Tp from the bundled series or a CSV path. Blanks become NaN."""
    if path is None:
        return _default_series()
    return _read_series(path)


def _read_series(path: str | Path) -> tuple:
    """Read an hourly ASCII CSV from a nonempty string or Path.

    Require one column each for time_utc, hs_m and tp_s and at least one row.
    ISO timestamps must be consecutive UTC hours. Hs and Tp must be positive
    finite numbers or empty fields for missing readings.
    """
    if not isinstance(path, (str, Path)) or not path:
        raise ValueError("path must name an hourly CSV")
    with open(path, newline="", encoding="ascii") as fh:
        try:
            return _parse_series(csv.DictReader(fh, strict=True))
        except csv.Error as exc:
            # strict parsing stops an unterminated quote from eating later hours.
            raise ValueError(f"hourly CSV is malformed: {exc}") from exc


def _parse_series(reader) -> tuple:
    times, hs, tp = [], [], []
    # DictReader keeps only the last value for a repeated column name.
    headers = reader.fieldnames or []
    for name in ("time_utc", "hs_m", "tp_s"):
        if headers.count(name) != 1:
            raise ValueError(f"hourly CSV requires exactly one {name} column")
    for row in reader:
        # DictReader files surplus fields under None, e.g. an unquoted "1,8".
        if None in row:
            raise ValueError("hourly CSV row has more fields than the header")
        stamp = row.get("time_utc")
        # A parser can supply today's date or midnight for an incomplete stamp.
        if not stamp or not re.fullmatch(
            r"\d{4}-\d{2}-\d{2}[T ]\d{2}:\d{2}(?::\d{2}(?:\.\d{1,9})?)?"
            r"(?:Z|[+-]\d{2}:?[0-5]\d)?", stamp
        ):
            raise ValueError("time_utc requires an explicit date and time")
        times.append(stamp)
        for name, values in (("hs_m", hs), ("tp_s", tp)):
            raw = row.get(name)
            if raw is None:
                raise ValueError(f"hourly CSV lacks {name}")
            values.append(math.nan if raw == "" else _axis(name, float(raw)))
    if not times:
        raise ValueError("hourly CSV has no readings")
    stamps = pd.to_datetime(times, utc=True, format="ISO8601", errors="coerce")
    if stamps.hasnans or not (stamps[1:] - stamps[:-1] == pd.Timedelta(hours=1)).all():
        raise ValueError("time_utc must give consecutive hourly timestamps")
    return tuple(times), tuple(hs), tuple(tp)


def scatter_from_series(hs: Sequence[float], tp: Sequence[float],
                        hs_edges: Sequence[float] = HS_EDGES,
                        tp_edges: Sequence[float] = TP_EDGES) -> list:
    """Counts (hours) per bin, rows Hs and columns Tp, each bin (lower edge, upper edge].

    The first bin of each axis starts at 0. Missing hours are not counted. A
    reading above the last edge is refused.
    """
    hs_edges = _edges("hs_edges", hs_edges)
    tp_edges = _edges("tp_edges", tp_edges)
    hs, tp = _sequence("hs", hs), _sequence("tp", tp)
    if not len(hs) or len(hs) != len(tp):
        raise ValueError("hs and tp need equal, nonzero lengths")
    counts = [[0.0] * len(tp_edges) for _ in hs_edges]
    for h, t in zip(hs, tp):
        h, t = _reading("hs", h), _reading("tp", t)
        if math.isnan(h) or math.isnan(t):
            continue
        i, j = bisect.bisect_left(hs_edges, h), bisect.bisect_left(tp_edges, t)
        if i >= len(hs_edges) or j >= len(tp_edges):
            raise ValueError(f"reading Hs {h}, Tp {t} is above the last bin edge")
        counts[i][j] += 1.0
    return counts


@lru_cache(maxsize=2)
def scatter(name: str = "ndbc") -> tuple:
    """(Hs edges, Tp edges, counts) of the sample scatter ``ndbc`` or ``default``."""
    if name == "ndbc":
        _t, hs, tp = load_series()
        counts = scatter_from_series(hs, tp)
        return HS_EDGES, TP_EDGES, tuple(tuple(r) for r in counts)
    if name == "default":
        sd = ScatterDiagram()
        return (tuple(sd.hs_bins), tuple(float(t) for t in sd.tp_bins),
                tuple(tuple(r) for r in sd.get_occurrences().tolist()))
    raise ValueError("scatter name must be 'ndbc' or 'default'")


@lru_cache(maxsize=1)
def _metocean() -> pd.DataFrame:
    _t, hs, tp = load_series()
    return pd.DataFrame({"hs_m": hs, "tp_s": tp})


@lru_cache(maxsize=1)
def _hs_series() -> pd.Series:
    times, hs, _tp = load_series()
    return pd.Series(hs, index=pd.DatetimeIndex(times))


def _tool_series() -> list:
    _t, hs, _tp = load_series()
    s, n, k = TOOL_EXCERPT["start_index"], TOOL_EXCERPT["points"], TOOL_EXCERPT["step_hours"]
    out = list(hs[s:s + n * k:k])
    if len(out) != n or any(math.isnan(x) for x in out):
        raise ValueError("the tool excerpt must have no missing reading")
    return out


# ---------------------------------------------------------------------------
# Cells
# ---------------------------------------------------------------------------
def per_tp_limits(tp_bins: Sequence[float], hs_limit_m: float, tp_limit_s: float) -> list:
    """Hs limit per Tp column: ``hs_limit_m`` where Tp is within ``tp_limit_s``, else 0."""
    hs, tp = _axis("hs_limit_m", hs_limit_m), _axis("tp_limit_s", tp_limit_s)
    return [hs if within_limit(t, tp) else 0.0 for t in _edges("tp_bins", tp_bins)]


def scatter_cell(hs_limit_m: float, tp_limit_s: float, *, scatter_name: str = "ndbc") -> dict:
    """One cell of a scatter table.

    ``op_pct`` and ``op_hs_only_pct``: ``OperabilityInput.calculate_operability``
    with and without the Tp limit (rounded to 0.1 %), given the scatter as
    counts; ``op_prob_pct`` and ``op_prob_hs_only_pct``: the same with the
    scatter given as probabilities (counts / total). ``op_dm_pct`` and
    ``op_dm_hs_only_pct``: ``weather_window_operability`` with one Hs limit per
    Tp column (0 above the Tp limit) and with one Hs limit (unrounded, the
    Deckhand tool's function). For the NDBC table, ``td_pct`` and
    ``td_hs_only_pct`` are the time-domain fraction of record hours workable
    (``access_workability``) with and without the Tp limit; ``td_valid_pct``
    rescales ``op_dm_pct`` to record hours (the scatter has no missing hours).
    """
    hs_lim, tp_lim = _axis("hs_limit_m", hs_limit_m), _axis("tp_limit_s", tp_limit_s)
    hs_bins, tp_bins, counts = scatter(scatter_name)
    sd = ScatterDiagram(hs_bins=list(hs_bins), tp_bins=list(tp_bins),
                        occurrences=[list(r) for r in counts])
    op = OperabilityInput(hs_limit=hs_lim, tp_limit=tp_lim, scatter=sd).calculate_operability()
    op_hs = OperabilityInput(hs_limit=hs_lim, scatter=sd).calculate_operability()
    arr_hs, arr_tp, arr = np.array(hs_bins), np.array(tp_bins), np.array(counts)
    # The same scatter as probabilities (counts / total), the other documented form.
    sd_p = ScatterDiagram(hs_bins=list(hs_bins), tp_bins=list(tp_bins),
                          occurrences=(arr / arr.sum()).tolist())
    op_p = OperabilityInput(hs_limit=hs_lim, tp_limit=tp_lim, scatter=sd_p).calculate_operability()
    op_p_hs = OperabilityInput(hs_limit=hs_lim, scatter=sd_p).calculate_operability()
    limits = per_tp_limits(tp_bins, hs_lim, tp_lim)
    curve = OperabilityResult(hs_lim, np.array(limits), "given", 0.0, {"tp_range_s": arr_tp})
    fixed = OperabilityResult(hs_lim, np.array([]), "given", 0.0, {})
    out = {
        "op_pct": op["operability_pct"],
        "op_hs_only_pct": op_hs["operability_pct"],
        "op_prob_pct": op_p["operability_pct"],
        "op_prob_hs_only_pct": op_p_hs["operability_pct"],
        "op_dm_pct": float(weather_window_operability(curve, arr_hs, arr_tp, arr)),
        "op_dm_hs_only_pct": float(weather_window_operability(fixed, arr_hs, arr_tp, arr)),
    }
    if scatter_name == "ndbc":
        lim = AccessLimits("cell", hs_lim, 0.0, tp_max_s=tp_lim)
        lim_hs = AccessLimits("cell", hs_lim, 0.0)
        valid = sum(sum(r) for r in counts) / len(_metocean())
        out.update({
            "td_pct": 100.0 * access_workability(_metocean(), lim),
            "td_hs_only_pct": 100.0 * access_workability(_metocean(), lim_hs),
            "td_valid_pct": out["op_dm_pct"] * valid,
        })
    out["meets_target"] = within_limit(TARGET_PCT, out["op_dm_pct"])
    return out


def _wait(hs: np.ndarray, hs_limit: float, required: float, step: float) -> float:
    # Replay uses literal <= and ceil. Match the inclusive screen at roundoff
    # boundaries and require at least one sample for every positive duration.
    hs = np.where((hs > hs_limit) & within_limit_each(hs, hs_limit), hs_limit, hs)
    lower = max(1, math.floor(required / step)) * step
    duration = lower if within_limit(required, lower) else required
    wow = WoWEstimate(operation_duration_hours=duration, operability_pct=100.0,
                      contingency_factor=1.0)
    return wow.replay_wow_hours(hs, hs_limit, step)["base_wow_hours"]


def _window_cell(series: list, hs_limit_m: float, duration_h: float, contingency_h: float,
                 step: float) -> dict:
    hs_lim = _axis("hs_limit_m", hs_limit_m)
    required = _axis("duration_h", duration_h) + _axis("contingency_h", contingency_h)
    validate.finite("required_h", required)
    r = assess_weather_window(series, hs_lim, required, step)
    first = next((w["start_hours"] for w in r["windows"]
                  if within_limit(required, w["duration_hours"])), math.nan)
    return {
        "required_h": required,
        "workability_pct": r["workability_pct"],
        "calm_hours_pct": r["calm_hours_pct"],
        "longest_window_h": r["longest_window_hours"],
        "num_windows": float(r["num_windows"]),
        "num_viable_windows": float(r["num_viable_windows"]),
        "mean_window_h": r["mean_window_hours"],
        "first_window_start_h": first,
        "mean_wait_h": (_wait(np.asarray(series, dtype=float), hs_lim, required, step)
                        if r["operation_fits_window"] else math.nan),
        "fits": bool(r["operation_fits_window"]),
    }


def persistence_cell(hs_limit_m: float, duration_h: float, contingency_h: float) -> dict:
    """One cell of the ``persistence`` table (hourly NDBC series).

    The required window is T_POP + T_C = ``duration_h + contingency_h``.
    ``assess_weather_window`` gives workability, calm hours and the windows;
    ``replay_wow_hours`` the mean wait (NaN with no full window);
    ``find_persistence_window`` from the first hour gives
    ``first_window_start_strict_h`` with ``ceil(required)`` hours strictly
    below the limit (NaN when none).
    """
    series = _hs_series()
    out = _window_cell(list(load_series()[1]), hs_limit_m, duration_h, contingency_h, 1.0)
    start = find_persistence_window(series, series.index[0], math.ceil(out["required_h"]),
                                    float(hs_limit_m))
    out["first_window_start_strict_h"] = (
        math.nan if start is None else (start - series.index[0].tz_localize("UTC")) / pd.Timedelta(hours=1))
    out["fits_strict"] = start is not None
    return out


def tool_cell(hs_limit_m: float, duration_h: float, contingency_h: float) -> dict:
    """One cell of ``persistence_tool``: the 300-point 3-hourly excerpt (:data:`TOOL_EXCERPT`)."""
    return _window_cell(_tool_series(), hs_limit_m, duration_h, contingency_h,
                        float(TOOL_EXCERPT["step_hours"]))


def access_cell(hs_limit_m: float, tp_limit_s: float, task_h: float, alpha: float) -> dict:
    """One cell of the ``access`` table: ``access_windows`` and ``access_workability``.

    An hour is workable when Hs <= alpha x ``hs_limit_m`` and Tp <= ``tp_limit_s``
    (equality passes). :data:`TP_NONE` is above every Tp reading.
    """
    alpha = _axis("alpha", alpha)
    lim = AccessLimits("cell", _axis("hs_limit_m", hs_limit_m), 0.0, tp_max_s=_axis("tp_limit_s", tp_limit_s))
    w = access_windows(_metocean(), lim, time_step_hours=1.0, task_hours=_axis("task_h", task_h),
                       alpha=alpha)
    return {
        "usable_window_pct": w["usable_window_pct"],
        "usable_window_count": float(w["usable_window_count"]),
        "window_count": float(w["window_count"]),
        "longest_window_h": float(w["longest_window_hours"]),
        "workable_pct": 100.0 * access_workability(_metocean(), lim, alpha=alpha),
        "has_usable": w["usable_window_count"] > 0,
    }


# ---------------------------------------------------------------------------
# Building
# ---------------------------------------------------------------------------
def _grid(name: str, overrides: Optional[Mapping[str, Sequence[float]]] = None) -> dict:
    if overrides is not None and not isinstance(overrides, Mapping):
        raise ValueError("grid must map axis names to values")
    over = {} if overrides is None else dict(overrides)
    out = {}
    for key in _GRID_KEYS[name]:
        axis = _RENAME.get(key, key)
        values = _sequence(axis, over.pop(axis, AXES[key]))
        out[axis] = [_axis(axis, x) for x in values]
    if over:
        raise ValueError(f"unknown grid axes for {name}: {list(over)}")
    return out


def build_table(name: str, grid: Optional[Mapping[str, Sequence[float]]] = None, *,
                refine: bool = True, max_cells: Optional[int] = None) -> Table:
    """Sweep one of :data:`TABLES`. ``grid`` overrides axis values by name.

    Refinement inserts midpoints where a flag flips (target met, a window
    fits) or an output changes more than its tolerance between neighbours:
    time-domain workability by 1 % (``scatter_ndbc``), workability by 2 %
    (``persistence``, ``persistence_tool``, ``access``). The scatter tables are
    step functions of the limits with every bin edge probed; the default
    scatter table is not refined.
    """
    if name not in TABLES:
        raise ValueError(f"name must be one of {TABLES}, got {name!r}")
    cap = MAX_CELLS[name] if max_cells is None else max_cells
    if not isinstance(cap, Integral) or isinstance(cap, bool) or cap <= 0:
        raise ValueError("max_cells must be a positive integer")
    if not isinstance(refine, (bool, np.bool_)):
        raise ValueError("refine must be boolean")
    g = _grid(name, grid)
    if name == "scatter_ndbc":
        func, fixed, flags, tol = scatter_cell, {"scatter_name": "ndbc"}, ("meets_target",), {"td_pct": 1.0}
        fn = "orcaflex.weather_window.OperabilityInput; marine_ops.installation.operability.weather_window_operability; weather_window.om_workability.access_workability"
    elif name == "scatter_default":
        func, fixed, flags, tol = scatter_cell, {"scatter_name": "default"}, ("meets_target",), {}
        fn = "orcaflex.weather_window.OperabilityInput; marine_ops.installation.operability.weather_window_operability"
    elif name == "persistence":
        func, fixed, flags, tol = persistence_cell, {}, ("fits", "fits_strict"), {"workability_pct": 2.0}
        fn = "weather_window.workflow.assess_weather_window; orcaflex.weather_window.WoWEstimate.replay_wow_hours; marine_ops.installation.weather_downtime.find_persistence_window"
    elif name == "access":
        func, fixed, flags, tol = access_cell, {}, ("has_usable",), {"usable_window_pct": 2.0}
        fn = "weather_window.om_workability.access_windows; access_workability"
    else:
        func, fixed, flags, tol = tool_cell, {}, ("fits",), {"workability_pct": 2.0}
        fn = "weather_window.workflow.assess_weather_window (300-point excerpt); orcaflex.weather_window.WoWEstimate.replay_wow_hours"
    use_refine = refine and name != "scatter_default"
    # Probe pairs are 1e-8 x edge apart; min_step keeps refinement off them.
    table = sweep(func, g, fixed, flags=flags, refine_tol=tol, refine=use_refine,
                  max_cells=cap, min_step=1e-7)
    table.meta.update({"table": name, "function": "digitalmodel." + fn})
    if name.startswith("scatter"):
        table.meta["target_pct"] = TARGET_PCT
    if name == "persistence_tool":
        table.meta["excerpt"] = dict(TOOL_EXCERPT)
    return table


def build_all(refine: bool = True, max_cells: Optional[Mapping[str, int]] = None,
              grid: Optional[Mapping[str, Sequence[float]]] = None) -> dict:
    """All tables, keyed by name."""
    if grid is not None and not isinstance(grid, Mapping):
        raise ValueError("grid must map axis names to values")
    if max_cells is not None and not isinstance(max_cells, Mapping):
        raise ValueError("max_cells must map table names to cell limits")
    caps = dict(MAX_CELLS)
    if max_cells is not None:
        caps.update(max_cells)
    axes = {_RENAME.get(k, k) for k in AXES}
    if caps.keys() - set(TABLES) or (grid is not None and set(grid) - axes):
        raise ValueError("unknown table in max_cells or unknown grid axis")
    out = {}
    for name in TABLES:
        keys = {_RENAME.get(k, k) for k in _GRID_KEYS[name]}
        g = {a: v for a, v in (grid or {}).items() if a in keys}
        out[name] = build_table(name, g, refine=refine, max_cells=caps[name])
    return out


# ---------------------------------------------------------------------------
# Invariants
# ---------------------------------------------------------------------------
class SumOnly(Invariant):
    """``outputs`` depend on duration and contingency only through their sum.

    Cells with the same Hs limit and the same T_POP + T_C must agree exactly.
    """

    def __init__(self, outputs: Sequence[str], name: str = "outputs depend on T_POP + T_C only"):
        if isinstance(outputs, str) or not outputs or any(not isinstance(c, str) or not c for c in outputs):
            raise ValueError("outputs must list at least one column name")
        self.outputs, self.name = list(outputs), name

    def evaluate(self, table: Table) -> tuple[list, int]:
        groups: dict = {}
        for r in table:
            groups.setdefault((r["hs_limit_m"], r["duration_h"] + r["contingency_h"]), []).append(r)
        out, n = [], 0
        for rows in groups.values():
            first = rows[0]
            for r in rows[1:]:
                n += 1
                bad = [c for c in self.outputs
                       if not (_num(r[c]) == _num(first[c])
                               or (math.isnan(_num(r[c])) and math.isnan(_num(first[c]))))]
                if bad:
                    out.append(Violation(self.name, [table.inputs_of(first), table.inputs_of(r)],
                                         f"differ in {bad}"))
        return out, n


def _pct_range(col: str) -> RowRule:
    def ok(r) -> bool:
        x = _num(r[col])
        return math.isfinite(x) and 0.0 <= x <= 100.0
    return RowRule(f"{col} in [0, 100]", ok, lambda r: f"{col} {r[col]!r}")


def _rounding_rule(rounded: str, exact: str) -> RowRule:
    # OperabilityInput rounds the probability to 4 decimals, then the % to 1.
    return RowRule(f"{rounded} = {exact} within the 0.1 % rounding",
                   lambda r: abs(r[rounded] - r[exact]) <= 0.05 + 0.005 + 1e-9,
                   lambda r: f"{r[rounded]!r} vs {r[exact]!r}")


def _window_invariants(table_name: str) -> list:
    out = [
        NoNaN(["workability_pct", "calm_hours_pct", "longest_window_h", "num_windows",
               "num_viable_windows"]),
        _pct_range("workability_pct"),
        _pct_range("calm_hours_pct"),
        RowRule("workability <= calm hours",
                lambda r: r["workability_pct"] <= r["calm_hours_pct"] * (1 + 1e-12),
                lambda r: f"{r['workability_pct']!r} > {r['calm_hours_pct']!r}"),
        Monotone("workability_pct", "hs_limit_m", "non_decreasing",
                 name="higher Hs limit never lowers workability"),
        Monotone("calm_hours_pct", "hs_limit_m", "non_decreasing",
                 name="higher Hs limit never lowers calm hours"),
        Monotone("longest_window_h", "hs_limit_m", "non_decreasing",
                 name="higher Hs limit never shortens the longest window"),
    ]
    for ax, label in (("duration_h", "longer operation"), ("contingency_h", "more contingency")):
        out += [
            Monotone("workability_pct", ax, "non_increasing",
                     name=f"{label} never raises workability"),
            Monotone("num_viable_windows", ax, "non_increasing",
                     name=f"{label} never raises the number of usable windows"),
            Monotone("calm_hours_pct", ax, "non_increasing", name=f"calm hours independent of {ax} (down)"),
            Monotone("calm_hours_pct", ax, "non_decreasing", name=f"calm hours independent of {ax} (up)"),
            Monotone("first_window_start_h", ax, "non_decreasing",
                     name=f"{label} never brings the first usable window earlier"),
            Monotone("mean_wait_h", ax, "non_decreasing", name=f"{label} never shortens the mean wait"),
        ]
    out.append(Monotone("mean_wait_h", "hs_limit_m", "non_increasing",
                        name="higher Hs limit never lengthens the mean wait"))
    out += [
        RowRule("fits = (longest window >= T_POP + T_C)",
                lambda r: r["fits"] == within_limit(r["required_h"], r["longest_window_h"]),
                lambda r: f"fits {r['fits']!r}, longest {r['longest_window_h']!r}, required {r['required_h']!r}"),
        RowRule("usable windows <= windows", lambda r: r["num_viable_windows"] <= r["num_windows"],
                lambda r: f"{r['num_viable_windows']!r} > {r['num_windows']!r}"),
        RowRule("mean wait NaN exactly when no window fits",
                lambda r: math.isnan(r["mean_wait_h"]) == (not r["fits"]),
                lambda r: f"wait {r['mean_wait_h']!r}, fits {r['fits']!r}"),
        SumOnly(["workability_pct", "num_viable_windows", "first_window_start_h", "mean_wait_h"]),
    ]
    if table_name == "persistence":
        out += [
            RowRule("a strictly-below window is also an at-or-below window",
                    lambda r: (not r["fits_strict"]) or r["fits"],
                    lambda r: f"strict {r['fits_strict']!r}, inclusive {r['fits']!r}"),
            RowRule("strict first start not before the inclusive first start",
                    lambda r: (not r["fits_strict"])
                    or r["first_window_start_strict_h"] >= r["first_window_start_h"],
                    lambda r: f"{r['first_window_start_strict_h']!r} < {r['first_window_start_h']!r}"),
            Monotone("first_window_start_strict_h", "hs_limit_m", "non_increasing",
                     name="higher Hs limit never delays the first strict window"),
            Monotone("first_window_start_strict_h", "duration_h", "non_decreasing",
                     name="longer operation never brings the first strict window earlier"),
        ]
    return out


def invariants(name: str) -> list:
    """The declared invariants of table ``name``."""
    if name in ("scatter_ndbc", "scatter_default"):
        out = [NoNaN()]
        for col in ("op_pct", "op_hs_only_pct", "op_prob_pct", "op_prob_hs_only_pct",
                    "op_dm_pct", "op_dm_hs_only_pct"):
            out += [
                _pct_range(col),
                Monotone(col, "hs_limit_m", "non_decreasing",
                         name=f"higher Hs limit never lowers {col}"),
                Monotone(col, "tp_limit_s", "non_decreasing",
                         name=f"higher Tp limit never lowers {col}"),
            ]
        out += [
            _rounding_rule("op_pct", "op_dm_pct"),
            _rounding_rule("op_hs_only_pct", "op_dm_hs_only_pct"),
            _rounding_rule("op_prob_pct", "op_dm_pct"),
            _rounding_rule("op_prob_hs_only_pct", "op_dm_hs_only_pct"),
            RowRule("Tp limit never raises workability",
                    lambda r: r["op_dm_pct"] <= r["op_dm_hs_only_pct"] * (1 + 1e-12),
                    lambda r: f"{r['op_dm_pct']!r} > {r['op_dm_hs_only_pct']!r}"),
            Monotone("op_dm_hs_only_pct", "tp_limit_s", "non_increasing",
                     name="Hs-only workability independent of the Tp limit"),
        ]
        if name == "scatter_ndbc":
            out += [
                _pct_range("td_pct"),
                Monotone("td_pct", "hs_limit_m", "non_decreasing", name="higher Hs limit never lowers td_pct"),
                Monotone("td_pct", "tp_limit_s", "non_decreasing", name="higher Tp limit never lowers td_pct"),
                RowRule("scatter (upper bin edges) never above the time domain",
                        lambda r: r["td_valid_pct"] <= r["td_pct"] * (1 + 1e-12) + 1e-12,
                        lambda r: f"{r['td_valid_pct']!r} > {r['td_pct']!r}"),
                RowRule("scatter = time domain at bin edges",
                        lambda r: not (_on_edge(r["hs_limit_m"], HS_EDGES) and _on_edge(r["tp_limit_s"], TP_EDGES))
                        or abs(r["td_valid_pct"] - r["td_pct"]) <= 1e-9,
                        lambda r: f"{r['td_valid_pct']!r} vs {r['td_pct']!r}"),
            ]
        return out
    if name in ("persistence", "persistence_tool"):
        return _window_invariants(name)
    if name == "access":
        out = [NoNaN(), _pct_range("usable_window_pct"), _pct_range("workable_pct")]
        for ax in ("hs_limit_m", "tp_limit_s", "alpha"):
            out += [
                Monotone("usable_window_pct", ax, "non_decreasing",
                         name=f"higher {ax} never lowers usable-window workability"),
                Monotone("workable_pct", ax, "non_decreasing",
                         name=f"higher {ax} never lowers workable hours"),
                Monotone("longest_window_h", ax, "non_decreasing",
                         name=f"higher {ax} never shortens the longest window"),
            ]
        out += [
            Monotone("usable_window_pct", "task_h", "non_increasing",
                     name="longer task never raises usable-window workability"),
            Monotone("usable_window_count", "task_h", "non_increasing",
                     name="longer task never raises the number of usable windows"),
            Monotone("workable_pct", "task_h", "non_increasing", name="workable hours independent of task (down)"),
            Monotone("workable_pct", "task_h", "non_decreasing", name="workable hours independent of task (up)"),
            RowRule("usable-window workability <= workable hours",
                    lambda r: r["usable_window_pct"] <= r["workable_pct"] * (1 + 1e-12),
                    lambda r: f"{r['usable_window_pct']!r} > {r['workable_pct']!r}"),
            RowRule("usable windows <= windows", lambda r: r["usable_window_count"] <= r["window_count"],
                    lambda r: f"{r['usable_window_count']!r} > {r['window_count']!r}"),
            RowRule("has_usable = (longest window >= task)",
                    lambda r: r["has_usable"] == within_limit(r["task_h"], r["longest_window_h"]),
                    lambda r: f"{r['has_usable']!r}, longest {r['longest_window_h']!r}, task {r['task_h']!r}"),
        ]
        return out
    raise ValueError(f"name must be one of {TABLES}, got {name!r}")


def _on_edge(x: float, edges: Sequence[float]) -> bool:
    return any(x == e for e in edges)


# ---------------------------------------------------------------------------
# Unusual inputs
# ---------------------------------------------------------------------------
_NAN = float("nan")

#: (function, input, value, expected) for unusual inputs. ``expected`` is
#: "refuse" (a ValueError or a validation error) for an input that has no
#: meaning, or "accept". :func:`range_probes` records what happened.
PROBES = (
    ("assess_weather_window", "hs_limit", _NAN, "refuse"),
    ("assess_weather_window", "hs_limit", 0.0, "refuse"),
    ("assess_weather_window", "hs_limit", True, "refuse"),
    ("assess_weather_window", "required_duration_hours", _NAN, "refuse"),
    ("assess_weather_window", "required_duration_hours", 0.0, "refuse"),
    ("assess_weather_window", "required_duration_hours", np.int64(12), "accept"),
    ("assess_weather_window", "time_step_hours", 0.0, "refuse"),
    ("assess_weather_window", "time_step_hours", np.int64(3), "accept"),
    ("assess_weather_window", "hs_timeseries", [1.0, math.inf, 1.0, 1.0], "refuse"),
    ("assess_weather_window", "hs_timeseries", [np.int64(1), np.int64(1), np.int64(3)], "accept"),
    ("assess_weather_window", "required_workability_pct", _NAN, "refuse"),
    ("weather_window_operability", "hs_limit_m", _NAN, "refuse"),
    ("weather_window_operability", "scatter_hs", [1.0, _NAN], "refuse"),
    ("weather_window_operability", "scatter_counts", [[5.0, 0.0], [-3.0, 0.0]], "refuse"),
    ("weather_window_operability", "scatter_counts", [[np.int64(5), np.int64(1)], [np.int64(2), np.int64(0)]], "accept"),
    ("OperabilityInput", "hs_limit", _NAN, "refuse"),
    ("OperabilityInput", "tp_limit", _NAN, "refuse"),
    ("OperabilityInput", "occurrences", [[5.0, 0.0], [-3.0, 0.0]], "refuse"),
    ("OperabilityInput", "occurrences", [[5.0, 0.0]], "refuse"),
    ("access_windows", "task_hours", _NAN, "refuse"),
    ("access_windows", "task_hours", True, "refuse"),
    ("access_windows", "alpha", 0.0, "refuse"),
    ("access_windows", "alpha", np.int64(1), "accept"),
    ("replay_wow_hours", "hs_limit", _NAN, "refuse"),
    ("replay_wow_hours", "time_step_hours", 0.0, "refuse"),
)

#: Issue that records why a probe gives the unexpected outcome, keyed by
#: (function, input, repr(value)).
KNOWN_CAUSES = {
    ("OperabilityInput", "occurrences", "[[5.0, 0.0]]"): 6411,
}

#: Issue that records the cause of each invariant that the tables break.
KNOWN_BREAKS = {
    "longer operation never shortens the mean wait": 6410,
    "more contingency never shortens the mean wait": 6410,
    "higher Hs limit never lengthens the mean wait": 6410,
}

_SCATTER_HS, _SCATTER_TP = [1.0, 2.0], [6.0, 8.0]
_SCATTER_COUNTS = [[12.0, 3.0], [1.0, 7.0]]


def _probe_call(func: str, name: str, value):
    series = [1.0, 1.0, 2.5, 1.0, 1.5, 1.0, 1.0, 3.0]
    if func == "assess_weather_window":
        kw = dict(hs_timeseries=series, hs_limit=1.5, required_duration_hours=6.0,
                  time_step_hours=3.0, required_workability_pct=None)
        kw[name] = value
        return assess_weather_window(**kw)["workability_pct"]
    if func == "weather_window_operability":
        kw = dict(hs_limit_m=1.5, scatter_hs=_SCATTER_HS, scatter_counts=_SCATTER_COUNTS)
        kw[name] = value
        res = OperabilityResult(kw["hs_limit_m"], np.array([]), "given", 0.0, {})
        return weather_window_operability(res, np.array(kw["scatter_hs"], dtype=float),
                                          np.array(_SCATTER_TP), np.array(kw["scatter_counts"]))
    if func == "OperabilityInput":
        kw = dict(hs_limit=1.5, tp_limit=None, occurrences=_SCATTER_COUNTS)
        kw[name] = value
        sd = ScatterDiagram(hs_bins=_SCATTER_HS, tp_bins=_SCATTER_TP, occurrences=kw["occurrences"])
        return OperabilityInput(hs_limit=kw["hs_limit"], tp_limit=kw["tp_limit"],
                                scatter=sd).calculate_operability()["operability_pct"]
    if func == "access_windows":
        kw = dict(time_step_hours=1.0, task_hours=2.0, alpha=1.0)
        kw[name] = value
        met = pd.DataFrame({"hs_m": series})
        return access_windows(met, AccessLimits("p", 1.5, 0.0), **kw)["usable_window_pct"]
    if func == "replay_wow_hours":
        kw = dict(hs_limit=1.5, time_step_hours=3.0)
        kw[name] = value
        return WoWEstimate(operation_duration_hours=6.0).replay_wow_hours(series, **kw)["base_wow_hours"]
    raise ValueError(func)


def range_probes() -> list:
    """Call each :data:`PROBES` entry; record whether it was refused and what it returned."""
    out = []
    for func, name, value, expected in PROBES:
        try:
            got = _probe_call(func, name, value)
            refused, error = False, None
        except (ValueError, TypeError) as exc:  # pydantic ValidationError is a ValueError
            got, refused, error = None, True, type(exc).__name__
        out.append({"function": func, "input": name, "value": repr(value), "expected": expected,
                    "refused": refused, "error": error,
                    "result": None if got is None else float(got),
                    "as_expected": refused == (expected == "refuse")})
    return out


# ---------------------------------------------------------------------------
# Lookup
# ---------------------------------------------------------------------------
def lookup_weather(table: Table, outputs: Optional[Sequence[str]] = None, **point: float) -> LookupResult:
    """Look up named columns (all by default) in a weather table.

    Coordinates are finite real scalars, including NumPy numbers. Limits and
    durations are positive, contingency is nonnegative and 0 < alpha <= 1.
    Read scatter tables at bin edges. Use the direct cell for window counts
    between weather limits, for mean window length between height limits
    and whenever result.trusted is false.
    """
    if not isinstance(table, Table):
        raise ValueError("lookup_weather needs a weather table")
    if outputs is not None and (
        not isinstance(outputs, Sequence) or isinstance(outputs, (str, bytes, bytearray))
        or any(not isinstance(col, str) or not col for col in outputs)
    ):
        raise ValueError("outputs must be a sequence of column names")
    clean = dict(point)  # lookup also checks unknown and fixed inputs
    for a in table.inputs:
        if a not in point:
            raise KeyError(f"point lacks swept input {a!r}; the table needs {table.inputs}")
        clean[a] = _axis(a, point[a])
    result = lookup(table, clean, outputs)
    # A common pass flag does not guarantee a common start or window count.
    # At fixed weather limits, workable hours also step with task length.
    if result.trusted:
        exact = {a for a in table.inputs if clean[a] in table.axes[a]}
        # Relaxing a limit can join runs or create new ones. Neither their
        # count nor their mean length is monotone as the height limit rises.
        nonmonotone = {"num_viable_windows", "num_windows", "usable_window_count",
                       "window_count", "mean_window_h"}
        steps = nonmonotone | {"first_window_start_h", "first_window_start_strict_h",
                               "longest_window_h", "mean_wait_h"}
        fixed_limits = set(table.inputs) - exact <= {"duration_h", "contingency_h", "task_h"}
        if fixed_limits:
            steps.update(("workability_pct", "usable_window_pct"))
        if "scatter_name" in table.fixed:
            steps.update(c for c in result.values if c.startswith("op_") or c == "td_valid_pct")
        rows = [table[table.index[table.key(c)]] for c in result.cell
                if all(c[a] == clean[a] for a in exact)]
        for col in result.values:
            if (col in nonmonotone and not fixed_limits) or (
                col in steps and len({r[col] for r in rows}) > 1
            ):
                result.flag_boundary.append(col)
    return result
