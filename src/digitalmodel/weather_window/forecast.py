# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Screen a wave forecast for a weather window long enough for an operation.

The forecast comes from a client with the ``query_by_date`` interface of
``OpenMeteoClient``, and the screening from ``workflow.assess_weather_window``.

Example:
    from datetime import datetime, timedelta, timezone
    from digitalmodel.data_systems.data_procurement.metocean.api_clients import OpenMeteoClient

    start = datetime.now(timezone.utc)
    with OpenMeteoClient() as client:
        result = assess_forecast_window(
            client, {"lat": 29.0, "lon": -88.0}, start, start + timedelta(days=7),
            hs_limit=1.5, required_duration_hours=24.0)
    print(result["screening_status"], result["first_viable_window_start"])

A forecast is uncertain and the uncertainty grows with lead time. The Hs limit the
caller gives must already include any reduction for that (an alpha factor). None is
applied here.
"""
from __future__ import annotations

from datetime import datetime, timezone
from typing import Any

from digitalmodel.common.limits import within_limit
from digitalmodel.weather_window.workflow import _reading, assess_weather_window


def _utc(time: datetime) -> datetime:
    """Return a naive UTC time; a time without a zone is taken as UTC."""
    return time if time.tzinfo is None else time.astimezone(timezone.utc).replace(tzinfo=None)


def _first_viable_start(
    times: list[datetime], heights: list[float], hs_limit: float, steps_needed: float
) -> datetime | None:
    """Return the start of the first unbroken spell with at least ``steps_needed`` samples."""
    length = 0
    for index, height in enumerate(heights):
        length = length + 1 if height >= 0 and within_limit(height, hs_limit) else 0
        if length and within_limit(steps_needed, length):
            return times[index - length + 1]
    return None


def assess_forecast_window(
    client: Any,
    location: dict[str, float],
    start: datetime,
    end: datetime,
    *,
    hs_limit: float,
    required_duration_hours: float,
    required_workability_pct: float | None = None,
) -> dict[str, Any]:
    """Screen forecast significant wave height between two times.

    Args:
        client: Forecast client with ``query_by_date``.
        location: ``lat`` and ``lon`` in degrees.
        start: First time to use; a time without a zone is taken as UTC.
        end: Last time to use.
        hs_limit: Operational limit on significant wave height, in m.
        required_duration_hours: Unbroken time the operation needs.
        required_workability_pct: Optional minimum ``workability_pct``: the share
            of hours inside windows at least ``required_duration_hours`` long.

    Returns:
        The ``assess_weather_window`` result, the forecast grid point and period, and
        ``first_viable_window_start`` in UTC, or None when no window is long enough.

    Raises:
        ValueError: The period holds fewer than two samples, or samples are missing.
    """
    start, end = _utc(start), _utc(end)
    if end <= start:
        raise ValueError("end must be after start")
    # The provider returns whole days; keep only the period asked for.
    records, times = [], []
    for record in client.query_by_date(start, end, location, parameters=["wave_height"]):
        stamp = _utc(record["timestamp"])
        if start <= stamp <= end:
            records.append(record)
            times.append(stamp)
    if len(records) < 2:
        raise ValueError("the forecast holds fewer than two samples in this period")
    step = times[1] - times[0]
    if step.total_seconds() <= 0 or any(b - a != step for a, b in zip(times, times[1:])):
        raise ValueError("forecast times must increase by a constant step")
    if times[0] - start >= step or end - times[-1] >= step:
        raise ValueError("incomplete forecast coverage at requested boundaries")
    step_hours = step.total_seconds() / 3600.0
    # Check each sample before use: float() would turn True or "1.0" into a calm hour.
    heights = [_reading(record["wave_height"]) for record in records]
    result = assess_weather_window(
        heights, hs_limit, required_duration_hours, step_hours, required_workability_pct)
    first = _first_viable_start(times, heights, hs_limit, required_duration_hours / step_hours)
    return {
        **result,
        "first_viable_window_start": first.isoformat() if first else None,
        "forecast": {
            "latitude": records[0]["latitude"], "longitude": records[0]["longitude"],
            "first_time_utc": times[0].isoformat(), "last_time_utc": times[-1].isoformat(),
        },
    }
