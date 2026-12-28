# ABOUTME: Weather-window (workability) screening for marine operations.
# ABOUTME: Persistence of an Hs series vs an operational limit + window-fit verdict.
"""Durable workflow: weather-window (workability) screening.

A marine operation can run only while the sea state is at or below its
operational limit (Hs limit). This workflow screens a metocean Hs time series
against that limit using persistence analysis:

- **workability** (``workability_pct``) — the percentage of record hours that
  lie in continuous windows at least as long as the operation's required
  duration (usable windows only);
- **calm hours** (``calm_hours_pct``) — the percentage of record hours with
  Hs at or below the limit, regardless of window length;
- **weather-window durations** — the continuous spells at or below the limit
  (mean / median / p10 / p90 / max), reused from the tested
  ``digitalmodel.orcaflex.weather_window.analyse_persistence``;
- **window fit** — whether any continuous window is long enough for the
  operation's required duration, and how many such viable windows occur.

The screen passes when at least one weather window is long enough for the
operation (and, if specified, ``workability_pct`` meets the required
threshold). Window fit and both percentages use unrounded window durations.

References: DNV-OS-H101 / DNV-ST-N001 (Marine Operations); DNV-RP-H103;
Noble Denton 0027/ND; API RP 2MET.
"""

from __future__ import annotations

import json
import math
from numbers import Real
from pathlib import Path
from typing import Any

from digitalmodel.common import validate
from digitalmodel.common.limits import within_limit


def _positive(**values: float) -> None:
    """Accept Python or NumPy real scalars that are finite and > 0 (#6413).

    Booleans (including ``numpy.bool_``), None, text and sequences raise
    TypeError; NaN, infinity, zero and negatives raise ValueError.
    """
    for name, value in values.items():
        validate.positive(name, value)


def _validate_windows(windows: list[float], record_hours: float) -> None:
    _positive(record_hours=record_hours)
    if any(isinstance(hours, bool) or not isinstance(hours, Real)
           or not math.isfinite(hours) or hours < 0 for hours in windows):
        raise ValueError("windows must contain finite durations >= 0")
    if not within_limit(math.fsum(windows), record_hours):
        raise ValueError("windows exceed record_hours")


def _reading(hs: Any) -> float:
    """One Hs reading as a float: a real number (NumPy scalars included), not
    a boolean and not infinite. NaN and negatives (-99) pass as missing."""
    if isinstance(hs, bool) or not isinstance(hs, Real):
        raise ValueError(f"Hs readings must be real numbers, got {hs!r}")
    value = float(hs)
    if math.isinf(value):
        raise ValueError("Hs readings must not be infinite (#6414)")
    return value


def window_spans(
    hs_timeseries: list[float], hs_limit: float, time_step_hours: float
) -> list[dict[str, float]]:
    """Each window in time order: ``start_hours`` from the start of the record
    and ``duration_hours`` (consecutive samples at or below the limit times the
    step), from one pass over the series.

    Short runs and runs that touch either end of the record are included; the
    list is empty when no sample qualifies. A missing reading (negative, such
    as -99, or NaN) ends a window and stays in the record (#5369). An infinite
    reading, a boolean or a non-number raises ``ValueError`` (#6414).
    """
    _positive(hs_limit=hs_limit)
    time_step_hours = validate.positive("time_step_hours", time_step_hours)
    readings = [_reading(hs) for hs in hs_timeseries]
    windows: list[dict[str, float]] = []
    run, start = 0, 0
    for index, hs in enumerate(readings):
        if hs >= 0 and within_limit(hs, hs_limit):
            if run == 0:
                start = index
            run += 1
        else:
            if run > 0:
                windows.append({"start_hours": start * time_step_hours,
                                "duration_hours": run * time_step_hours})
            run = 0
    if run > 0:
        windows.append({"start_hours": start * time_step_hours,
                        "duration_hours": run * time_step_hours})
    return windows


def window_lengths_hours(
    hs_timeseries: list[float], hs_limit: float, time_step_hours: float
) -> list[float]:
    """Durations in hours. Missing readings break a spell and stay in the record."""
    return [w["duration_hours"] for w in window_spans(hs_timeseries, hs_limit, time_step_hours)]


WORKABILITY_BASIS = (
    "workability_pct = 100 x hours in continuous windows at least the required "
    "duration / record hours; calm_hours_pct = 100 x hours with Hs at or below "
    "the limit / record hours; required_workability_pct is judged on workability_pct"
)


def calm_hours_pct(windows: list[float], record_hours: float) -> float:
    """Percentage of record hours at or below the limit, any window length."""
    _validate_windows(windows, record_hours)
    return 100.0 * math.fsum(windows) / record_hours


def window_workability(
    windows: list[float], required_duration_hours: float, record_hours: float
) -> tuple[int, float]:
    """Count of usable windows and percentage of record hours inside them.

    A window is usable when its unrounded duration is at least
    ``required_duration_hours``.
    """
    _validate_windows(windows, record_hours)
    _positive(required_duration_hours=required_duration_hours)
    usable = [hours for hours in windows if within_limit(required_duration_hours, hours)]
    return len(usable), 100.0 * math.fsum(usable) / record_hours


def assess_weather_window(
    hs_timeseries: list[float],
    hs_limit: float,
    required_duration_hours: float,
    time_step_hours: float = 3.0,
    required_workability_pct: float | None = None,
) -> dict[str, Any]:
    """Usable-window workability, calm hours, persistence stats and window fit.

    ``workability_pct`` counts only hours inside windows at least
    ``required_duration_hours`` long; ``calm_hours_pct`` counts every hour at or
    below ``hs_limit``. The optional ``required_workability_pct`` target is
    judged on ``workability_pct``. Decisions use unrounded durations; the
    mean/p10/p90 statistics are the persistence helper's rounded values.
    """
    import numpy as np

    from digitalmodel.orcaflex.weather_window import analyse_persistence

    if not hs_timeseries:
        raise ValueError("hs_timeseries must be a non-empty list")
    if required_workability_pct is not None:
        # A boolean target was read as 1 % or 0 % and could pass the screen (#7123).
        required_workability_pct = validate.in_range(
            "required_workability_pct", required_workability_pct, 0, 100)

    time_step_hours = validate.positive("time_step_hours", time_step_hours)
    spans = window_spans(hs_timeseries, hs_limit, time_step_hours)
    windows = [span["duration_hours"] for span in spans]
    # The persistence helper counts anything below the limit, including -99.
    heights = np.asarray(hs_timeseries, dtype=float)
    persistence = analyse_persistence(
        np.where(heights < 0, np.nan, heights), hs_limit, time_step_hours
    )
    total_hours = len(hs_timeseries) * time_step_hours
    num_viable, workability_pct = window_workability(
        windows, required_duration_hours, total_hours
    )
    calm_pct = calm_hours_pct(windows, total_hours)
    has_window = num_viable > 0
    workability_ok = (
        required_workability_pct is None
        or within_limit(required_workability_pct, workability_pct)
    )
    status = "pass" if has_window and workability_ok else "fail"

    return {
        "standard": "DNV-OS-H101 / Noble Denton 0027 (weather windows)",
        "hs_limit_m": hs_limit,
        "required_duration_hours": required_duration_hours,
        "time_step_hours": time_step_hours,
        "record_hours": total_hours,
        "workability_pct": workability_pct,
        "calm_hours_pct": calm_pct,
        "workability_basis": WORKABILITY_BASIS,
        "required_workability_pct": required_workability_pct,
        "longest_window_hours": max(windows, default=0.0),
        "windows": spans,
        "mean_window_hours": persistence.mean_window_hours,
        "p10_window_hours": persistence.p10_window_hours,
        "p90_window_hours": persistence.p90_window_hours,
        "num_windows": persistence.num_windows,
        "num_viable_windows": num_viable,
        "operation_fits_window": has_window,
        "screening_status": status,
    }


def router(cfg: dict) -> dict:
    settings = cfg.get("weather_window") or {}
    operation = settings["operation"]
    metocean = settings["metocean"]

    result = assess_weather_window(
        hs_timeseries=metocean["hs_timeseries_m"],
        hs_limit=operation["hs_limit_m"],
        required_duration_hours=operation["required_duration_hours"],
        time_step_hours=metocean.get("time_step_hours", 3.0),
        required_workability_pct=operation.get("required_workability_pct"),
    )

    payload = {
        **settings,
        "result": result,
        "screening_status": result["screening_status"],
    }
    payload["summary_json"] = str(
        _write_summary(cfg, settings.get("outputs", {}), payload)
    )
    cfg["weather_window"] = payload
    cfg["screening_status"] = result["screening_status"]
    return cfg


def _write_summary(cfg: dict, output_cfg: dict, payload: dict[str, Any]) -> Path:
    directory = Path(output_cfg.get("directory", "results/weather_window"))
    if not directory.is_absolute():
        directory = Path(cfg.get("_config_dir_path", Path.cwd())) / directory
    directory.mkdir(parents=True, exist_ok=True)
    summary_path = directory / output_cfg.get(
        "summary_json", "weather_window_summary.json"
    )
    summary_path.write_text(json.dumps(payload, indent=2), encoding="utf-8")
    return summary_path
