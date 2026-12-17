# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Optional statistical analysis of timestamped metocean procurement records.

Thin adapters over MET Norway's metocean-stats 1.2.0 (MIT licence), pinned in
the ``metocean`` extra. Each adapter validates its inputs, calls the backend
and returns plain Python types:

- ``hours_below_threshold``: ``stats.general.nb_hours_below_threshold``
  https://github.com/MET-OM/metocean-stats/blob/3f99e50bf08cbf0ec47370c0a8eee349b0226b85/metocean_stats/stats/general.py
- ``annual_maxima_return_levels``: ``stats.extreme.return_levels_annual_max``
- ``pot_return_levels``: ``stats.extreme.return_levels_pot``
  https://github.com/MET-OM/metocean-stats/blob/3f99e50bf08cbf0ec47370c0a8eee349b0226b85/metocean_stats/stats/extreme.py

The extreme-value adapters reject inputs on which the 1.2.0 functions fail
silently: a return period of one year (replaced by 1.6 years in the backend)
and an unknown distribution name (printed, then an UnboundLocalError). The
adoption decision and the upstream issue texts are in
docs/domains/metocean/metocean-stats-adoption.md.

Counting basis: NIST/SEMATECH e-Handbook (2012), section 1.3.3.14, frequency:
https://www.itl.nist.gov/div898/handbook/eda/section3/histogra.htm
Time units: BIPM SI Brochure, ninth edition (2019), table 8:
https://www.bipm.org/documents/20126/41483022/SI-Brochure-9.pdf
"""

from collections.abc import Iterable, Mapping
from datetime import datetime, timezone
from math import isfinite
from numbers import Real
from typing import Any


def _finite_number(value: object, label: str) -> float:
    """Reject missing, nonnumeric and nonfinite quantities without coercion."""
    if isinstance(value, bool) or not isinstance(value, Real):
        raise ValueError(f"{label} must be a finite numeric value")
    try:
        number = float(value)
    except (OverflowError, ValueError) as exc:
        raise ValueError(f"{label} must be a finite numeric value") from exc
    if not isfinite(number):
        raise ValueError(f"{label} must be a finite numeric value")
    return number


def _backend(module: str):
    """Import ``metocean_stats.stats.<module>`` or explain the optional extra."""
    try:
        if module == "general":
            from metocean_stats.stats import general as backend
        else:
            from metocean_stats.stats import extreme as backend
        return backend
    except ModuleNotFoundError as exc:
        if exc.name != "metocean_stats":
            raise
        raise ImportError(
            "Install digitalmodel[metocean] for metocean statistics"
        ) from exc


def hours_below_threshold(
    records: Iterable[Mapping[str, object]],
    *,
    parameter: str,
    thresholds: Iterable[float],
) -> dict[float, dict[int, float]]:
    """Return observed hours by threshold and UTC sample year.

    Each observation represents one full sample interval, including the last.
    A sample on a year boundary is assigned to its timestamp's UTC year; its
    represented interval is not split across years. Naive datetimes mean UTC.
    This is exposure counting, not a duration-qualified weather window or an
    annual extrapolation. Values and thresholds must use the same caller-defined
    units; no physical limits or unit conversions are inferred.

    Args:
        records: Complete, strictly increasing, regularly spaced records with
            datetime ``timestamp`` entries and finite numeric parameter values.
            Consumes the iterable once and retains the selected series in memory.
        parameter: Record field to analyse, such as ``wave_height``.
        thresholds: Nonempty, distinct finite numeric upper bounds. Equality is
            excluded, matching the backend's strict less-than comparison.

    Returns:
        Mapping of threshold to observed sample year to hours below that threshold.

    Raises:
        ValueError: Invalid values, timestamps, thresholds or sampling interval.
        ImportError: The optional statistical backend is unavailable.
    """
    if not isinstance(parameter, str) or not parameter:
        raise ValueError("parameter must be a nonempty field name")
    bounds = [_finite_number(value, "threshold") for value in thresholds]
    if not bounds or len(set(bounds)) != len(bounds):
        raise ValueError("thresholds must be nonempty and distinct")

    timestamps = []
    values = []
    awareness = set()
    for record in records:
        timestamp = record.get("timestamp")
        # NaT is datetime-like in pandas; a missing time is never an observation.
        if not isinstance(timestamp, datetime) or timestamp != timestamp:
            raise ValueError("timestamp must be a valid datetime")
        aware = timestamp.utcoffset() is not None
        awareness.add(aware)
        if len(awareness) > 1:
            raise ValueError("mixed naive and timezone-aware timestamps")
        timestamps.append(
            timestamp.astimezone(timezone.utc)
            if aware
            else timestamp.replace(tzinfo=timezone.utc)
        )
        values.append(_finite_number(record.get(parameter), parameter))

    # Two timestamps are the minimum needed to infer one sampling interval.
    if len(timestamps) < 2:
        raise ValueError("at least two observations are required")
    intervals = [end - start for start, end in zip(timestamps, timestamps[1:])]
    interval = intervals[0]
    if interval.total_seconds() <= 0 or any(dt != interval for dt in intervals):
        raise ValueError("timestamps must be strictly increasing and regular")

    import pandas as pd

    nb_hours_below_threshold = _backend("general").nb_hours_below_threshold

    frame = pd.DataFrame({parameter: values}, index=pd.DatetimeIndex(timestamps))
    # H(year, bound) = dt_hours * count(value < bound), delegated to the backend.
    # The backend's seconds/hour conversion is BIPM (2019), table 8, as cited above.
    hours = nb_hours_below_threshold(frame, parameter, bounds)
    years = frame.index.year.unique()
    return {
        bound: {int(year): float(value) for year, value in zip(years, row)}
        for bound, row in zip(bounds, hours)
    }


_AM_DISTRIBUTIONS = ("GEV", "GUM")
_POT_DISTRIBUTIONS = ("GP", "EXP", "Weibull_2P")


def _dated_frame(series: Any, name: str):
    """Validate a dated series; calendar years are UTC, naive times mean UTC."""
    import numpy as np
    import pandas as pd

    if not isinstance(series, pd.Series) or not isinstance(series.index, pd.DatetimeIndex):
        raise ValueError("series must be a pandas Series with a DatetimeIndex")
    if series.empty or not series.index.is_monotonic_increasing or not series.index.is_unique:
        raise ValueError("series must be nonempty with strictly increasing timestamps")
    values = series.to_numpy(dtype=float)
    if not np.isfinite(values).all():
        raise ValueError("series must be finite")
    index = series.index
    if index.tz is not None:
        index = index.tz_convert("UTC").tz_localize(None)
    return pd.DataFrame({name: values}, index=index)


def _return_periods(return_periods: Iterable[float]) -> list[float]:
    periods = [_finite_number(t, "return period") for t in return_periods]
    if not periods or any(t <= 1 for t in periods):
        raise ValueError("return periods must be nonempty and greater than one year")
    return periods


def _finite_levels(periods, levels):
    """Reject failed fits rather than returning non-finite design values."""
    result = {t: float(level) for t, level in zip(periods, levels)}
    if len(result) != len(set(periods)) or not all(isfinite(v) for v in result.values()):
        raise ValueError("return levels must be finite for every requested period")
    return result


def annual_maxima_return_levels(
    series: Any,
    return_periods: Iterable[float] = (10, 50, 100),
    *,
    distribution: str = "GUM",
) -> dict[float, float]:
    """Return levels from calendar-year maxima, by metocean-stats.

    Fits a Gumbel (``"GUM"``) or GEV (``"GEV"``) distribution by scipy maximum
    likelihood to the largest value in each calendar year of the index, and
    evaluates the level with annual exceedance probability ``1/T``. Calendar
    years are UTC; naive timestamps mean UTC.

    Args:
        series: Full record (for example Hs in metres) with a DatetimeIndex.
            The caller supplies complete years; partial years bias the maxima
            low. Maxima are assumed independent and stationary.
        return_periods: Return periods in years, each greater than one.
        distribution: ``"GUM"`` or ``"GEV"`` (case-sensitive, as upstream).

    Returns:
        Mapping of return period (years) to return level, in series units.

    Raises:
        ValueError: Invalid series, distribution, return periods, or fewer than
            three calendar years.
        ImportError: The optional metocean-stats backend is unavailable.
    """
    if distribution not in _AM_DISTRIBUTIONS:
        raise ValueError(f"distribution must be one of {_AM_DISTRIBUTIONS}")
    frame = _dated_frame(series, "value")
    periods = _return_periods(return_periods)
    if frame.index.year.nunique() < 3:
        raise ValueError("at least three calendar years are required")
    if frame.groupby(frame.index.year)["value"].max().nunique() < 2:
        raise ValueError("annual maxima must have nonzero variation")
    if distribution == "GEV" and frame.index.year.nunique() < 10:
        import warnings

        warnings.warn("GEV fits below ten UTC calendar years may be unstable", UserWarning,
                      stacklevel=2)
    extreme = _backend("extreme")
    table = extreme.return_levels_annual_max(frame, "value", dist=distribution, periods=periods)
    return _finite_levels(periods, table["return_levels"])


def pot_return_levels(
    series: Any,
    threshold: float,
    return_periods: Iterable[float] = (10, 50, 100),
    *,
    distribution: str = "GP",
    declustering: str = "48h",
) -> dict[float, float]:
    """Peaks-over-threshold return levels, by metocean-stats.

    Declusters exceedances of ``threshold`` (peaks at least ``declustering``
    apart, pyextremes), fits ``distribution`` to the excesses by scipy maximum
    likelihood, and converts ``T`` years to a peak count with the event rate
    (peaks per calendar-year span of the index). Calendar years are UTC;
    naive timestamps mean UTC. At least three declustered peaks are required;
    this is a numerical guard, not evidence of adequate tail sampling.

    Args:
        series: Full record with a DatetimeIndex. Complete years only: the
            backend's event rate divides by the span of calendar years.
        threshold: Finite threshold in series units, below the series maximum.
        return_periods: Return periods in years, each greater than one.
        distribution: ``"GP"`` (generalised Pareto), ``"EXP"`` or ``"Weibull_2P"``.
        declustering: Minimum separation of peaks, a pandas offset string.

    Returns:
        Mapping of return period (years) to return level, in series units.

    Raises:
        ValueError: Invalid series, threshold, distribution or return periods.
        ImportError: The optional metocean-stats backend is unavailable.
    """
    import pandas as pd

    if distribution not in _POT_DISTRIBUTIONS:
        raise ValueError(f"distribution must be one of {_POT_DISTRIBUTIONS}")
    frame = _dated_frame(series, "value")
    periods = _return_periods(return_periods)
    level = _finite_number(threshold, "threshold")
    if level >= frame["value"].max():
        raise ValueError("threshold must lie below the series maximum")
    try:
        separation = pd.Timedelta(declustering)
    except (TypeError, ValueError) as exc:
        raise ValueError("declustering must be a pandas offset such as '48h'") from exc
    if separation <= pd.Timedelta(0):
        raise ValueError("declustering must be a positive duration")
    extreme = _backend("extreme")
    from pyextremes import get_extremes

    peaks = get_extremes(frame["value"], method="POT", threshold=level, r=declustering)
    if len(peaks) < 3:
        raise ValueError("at least three declustered peaks are required")
    table = extreme.return_levels_pot(frame, "value", dist=distribution, periods=periods,
                                      threshold=level, r=declustering)
    return _finite_levels(periods, table["return_levels"])
