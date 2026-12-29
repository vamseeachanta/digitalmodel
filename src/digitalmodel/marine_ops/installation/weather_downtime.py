"""Historical weather replay. Every interval is [timestamp, timestamp + 1 hour)."""

from __future__ import annotations

from collections.abc import Sequence
from dataclasses import dataclass
from math import isclose, ulp
from numbers import Integral

import numpy as np
import pandas as pd

from digitalmodel.common.validate import non_negative, non_negative_values, positive

_FIFTHS_PER_DAY = 5 * 24


@dataclass(frozen=True)
class Activity:
    """Strict upper limits on Hs (m), peak period (s), wind and current (m/s).

    Use a nonblank name, positive integer hours and a boolean interruptible
    flag. Limits are finite positive numbers, assumed or externally qualified.
    Hs is required. None disables a period, wind or current limit.
    """

    name: str
    hours: int
    hs_limit_m: float
    interruptible: bool = False
    tp_limit_s: float | None = None
    wind_limit_m_s: float | None = None
    current_limit_m_s: float | None = None

    def __post_init__(self):
        if not isinstance(self.name, str) or not self.name.strip():
            raise ValueError("activity name is required")
        try:
            positive("hours", self.hours)
            object.__setattr__(
                self, "hs_limit_m", positive("hs_limit_m", self.hs_limit_m)
            )
            for name in ("tp_limit_s", "wind_limit_m_s", "current_limit_m_s"):
                value = getattr(self, name)
                if value is not None:
                    object.__setattr__(self, name, positive(name, value))
        except TypeError as exc:
            raise ValueError(str(exc)) from exc
        if not isinstance(self.hours, Integral):
            raise ValueError("hours must be a positive integer")
        object.__setattr__(self, "hours", int(self.hours))
        if not isinstance(self.interruptible, bool):
            raise ValueError("interruptible must be a boolean")


@dataclass(frozen=True)
class CampaignResult:
    finish: pd.Timestamp
    wait_hours: dict[str, int]


def _utc_hours(index: pd.DatetimeIndex) -> pd.DatetimeIndex:
    if (
        not isinstance(index, pd.DatetimeIndex)
        or index.empty
        or index.hasnans
        or not index.is_unique
        or not index.is_monotonic_increasing
    ):
        raise ValueError("expected unique, increasing hourly timestamps")
    index = index.tz_localize("UTC") if index.tz is None else index.tz_convert("UTC")
    if not index.equals(index.floor("h")):
        raise ValueError("timestamps must lie on UTC hour boundaries")
    return index


def _measurements(name, series, grid):
    """Align a nonnegative hourly series to the UTC grid, keeping gaps blocked."""
    if not isinstance(series, pd.Series):
        raise ValueError(f"provide an hourly {name} series for the specified limit")
    observed = series.set_axis(_utc_hours(series.index)).dropna()
    values = non_negative_values(name, observed)
    return pd.Series(values, index=observed.index).reindex(grid).to_numpy()


# Bits retain simultaneous failures without storing four arrays per activity.
_CAUSE_BITS = {"hs": 1, "tp": 2, "wind": 4, "current": 8, "missing": 16}


class HourlyCampaign:
    """Pre-index eligible hours or full window starts once for repeated replays.

    Supply a nonempty sequence of activities with distinct names. Hs and each
    active limit need a series. Every supplied series must be nonempty, with
    unique, increasing hourly timestamps. Observations must be finite and
    nonnegative. Missing readings and absent timestamps
    break a window. The grid spans the Hs endpoints. Other series align by UTC
    timestamp. Supply explicit NaNs for any leading or trailing missing hours.
    Naive timestamps denote UTC. No weather beyond the last hour is assumed.
    """

    def __init__(
        self,
        hs: pd.Series,
        activities: Sequence[Activity],
        *,
        tp_s: pd.Series | None = None,
        wind_m_s: pd.Series | None = None,
        current_m_s: pd.Series | None = None,
    ):
        if not isinstance(hs, pd.Series):
            raise ValueError("provide an hourly Hs series")
        index = _utc_hours(hs.index)
        self._grid = pd.date_range(index[0], index[-1], freq="h")
        if (
            not isinstance(activities, Sequence)
            or not activities
            or not all(isinstance(a, Activity) for a in activities)
            or len({a.name for a in activities}) != len(activities)
        ):
            raise ValueError("provide activities with distinct names")
        channels = (
            ("hs", "hs_limit_m", "Hs", hs),
            ("tp", "tp_limit_s", "tp_s", tp_s),
            ("wind", "wind_limit_m_s", "wind_m_s", wind_m_s),
            ("current", "current_limit_m_s", "current_m_s", current_m_s),
        )
        readings = [
            (field, _CAUSE_BITS[cause], _measurements(name, series, self._grid))
            for cause, field, name, series in channels
            if series is not None
            or any(getattr(a, field) is not None for a in activities)
        ]
        self._steps = []
        for activity in activities:
            failures = np.zeros(len(self._grid), dtype=np.uint8)
            for field, bit, values in readings:
                limit = getattr(activity, field)
                if limit is not None:
                    failures[values >= limit] |= bit
                    failures[np.isnan(values)] |= _CAUSE_BITS["missing"]
            workable = failures == 0
            if activity.interruptible:
                eligible = np.flatnonzero(workable)
            else:
                # A window is eligible if the prefix count of bad hours is unchanged.
                bad = np.r_[0, np.cumsum(~workable)]
                length = activity.hours
                eligible = np.flatnonzero(bad[length:] == bad[:-length])
            self._steps.append((activity, eligible, failures))

    def simulate(self, start: pd.Timestamp) -> CampaignResult | None:
        """Advance in sequence. None means the record ends before completion."""
        start = pd.Timestamp(start)
        start = (
            start.tz_localize("UTC") if start.tz is None else start.tz_convert("UTC")
        )
        if start not in self._grid:
            raise ValueError("start must be an hour boundary within the series")
        cursor = self._grid.get_loc(start)
        wait = {}
        for activity, eligible, _ in self._steps:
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

    def analyze(
        self,
        starts: pd.DatetimeIndex | None = None,
        *,
        p80_wait_limit_days: float | None = None,
        day_rate: float | None = None,
        resamples: int = 1000,
        seed: int = 0,
    ) -> dict:
        """Compare UTC starts (default every midnight) by month and MM-DD.

        Supply a nonempty, unique, increasing DatetimeIndex of hours in the
        record or None for all UTC midnights. The cutoff and day rate are
        finite and nonnegative when supplied. None disables either option.
        Use a positive integer for resamples and a nonnegative integer for seed.

        Statistics and rankings use completed starts only. Rank by P80 wait
        in exact fifths of an hour, keeping ties. Report days.
        For dates_under_limit only, count every unfinished start as an
        unbounded wait. A date qualifies only if all ranks needed for its
        P80 over all attempts are completed waits and that P80 is strictly
        below the limit, allowing for rounding in the conversion from days.
        Each completed replay has equal weight. Length adds fixed work to wait.
        Cost uses the supplied currency per 24 hours, prorated through finish.

        Resample whole UTC start years with replacement within each group.
        Report central 95% bootstrap ranges for the mean and linear percentiles.
        A range needs two years with completions. Starts can overlap and a
        partial final year can bias the completed sample toward shorter waits.
        """
        try:
            if p80_wait_limit_days is not None:
                p80_wait_limit_days = non_negative(
                    "p80_wait_limit_days", p80_wait_limit_days
                )
            if day_rate is not None:
                day_rate = non_negative("day_rate", day_rate)
            positive("resamples", resamples)
            non_negative("seed", seed)
        except TypeError as exc:
            raise ValueError(str(exc)) from exc
        for name, value in (("resamples", resamples), ("seed", seed)):
            if not isinstance(value, Integral):
                raise ValueError(f"{name} must be an integer")
        resamples, seed = int(resamples), int(seed)
        if starts is None:
            starts = self._grid[self._grid.hour == 0]
            if starts.empty:
                raise ValueError("supply starts when the record has no UTC midnight")
        starts = _utc_hours(starts)
        rng = np.random.default_rng(seed)
        waits = np.full(len(starts), np.nan)
        per_activity = []
        for i, start in enumerate(starts):
            result = self.simulate(start)
            if result is not None:
                waits[i] = sum(result.wait_hours.values())
                per_activity.append(list(result.wait_hours.values()))

        work_hours = sum(a.hours for a, _, _ in self._steps)
        series = pd.Series(waits, index=starts)

        def summarize(group):
            values = group.to_numpy()
            years = group.index.year.to_numpy()
            complete = ~np.isnan(values)
            return _summary(
                values[complete],
                years[complete],
                work_hours,
                day_rate,
                rng,
                resamples,
                censored_years=years[~complete],
            )

        def summarize_by(keys):
            summaries, scores, cutoff_scores = {}, {}, {}
            for key, group in series.groupby(keys):
                summaries[key], score, cutoff_score = summarize(group)
                if score is not None:
                    scores[key] = score
                if cutoff_score is not None:
                    cutoff_scores[key] = cutoff_score
            return summaries, scores, cutoff_scores

        overall, _, _ = summarize(series)
        months, month_scores, _ = summarize_by(starts.month)
        dates, date_scores, cutoff_scores = summarize_by(starts.strftime("%m-%d"))
        dates_under_limit = None
        if p80_wait_limit_days is not None:
            limit = p80_wait_limit_days * _FIFTHS_PER_DAY
            # Scaling a rounded day limit can put equality just above an integer.
            dates_under_limit = [
                date
                for date, score in cutoff_scores.items()
                if score < limit and not isclose(score, limit, rel_tol=ulp(1.0))
            ]

        offsets = self._grid.get_indexer(starts[~np.isnan(waits)])
        by_activity, by_limit = self._attribution(offsets, np.asarray(per_activity))
        return {
            "best_months": _best(month_scores),
            "best_dates": _best(date_scores),
            "p80_wait_limit_days": p80_wait_limit_days,
            "dates_under_limit": dates_under_limit,
            "overall": overall,
            "by_month": months,
            "by_date": dates,
            "wait_hours_by_activity": by_activity,
            "wait_hours_by_limit": by_limit,
            "attribution": (
                "Completed starts only. Split each blocked hour equally among failed limits "
                "and one missing-data share if needed. Charge a run too short for continuous "
                "work to the failures that end it."
            ),
            "day_rate": day_rate,
            "resamples": resamples,
            "seed": seed,
            "notice": (
                "A hindcast models past weather. It is not a forecast. "
                "Statistics and rankings exclude unfinished starts and may understate delays. "
                "The P80 cutoff treats unfinished waits as unbounded. "
                "Screening result. Verify with a qualified engineer before use."
            ),
        }

    def _attribution(self, cursor, waits):
        """Count overlapping replays with two endpoints per interval."""
        if not len(cursor):
            return {}, {}
        totals = {}
        causes = dict.fromkeys(_CAUSE_BITS, 0.0)
        for (activity, _, failures), delay in zip(self._steps, waits.T):
            totals[activity.name] = int(delay.sum())
            end = cursor + delay + activity.hours
            # A paused activity uses every good hour. A continuous one waits
            # until its final uninterrupted run and can skip short good runs.
            stop = end if activity.interruptible else cursor + delay
            coverage = np.bincount(cursor, minlength=len(failures) + 1)
            coverage -= np.bincount(stop, minlength=len(coverage))
            coverage = coverage[:-1].cumsum()
            if not activity.interruptible:
                # Every skipped good hour precedes a blocker in the wait.
                n = len(failures)
                following = np.where(failures, np.arange(n), n)
                next_bad = np.minimum.accumulate(following[::-1])[::-1]
                failures = np.append(failures, np.uint8(0))[next_bad]
            for mask, hours in enumerate(np.bincount(failures, weights=coverage)):
                if mask and hours:
                    for cause, bit in _CAUSE_BITS.items():
                        if mask & bit:
                            causes[cause] += float(hours) / mask.bit_count()
            cursor = end

        def ranked(values):
            return dict(sorted(values.items(), key=lambda item: -item[1]))

        return ranked(totals), ranked(causes)


def _best(scores):
    """Keep all minima among completed groups' integer P80 scores."""
    lowest = min(scores.values(), default=None)
    return [key for key, value in scores.items() if value == lowest]


_METRICS = ("mean", "p50", "p80", "p90")
_QUANTILES = (0.5, 0.8, 0.9)


def _year_intervals(waits, years, rng, resamples):
    """Draw blocks, retaining unequal year sizes, leap days and censored starts."""
    blocks = [waits[years == year] for year in np.unique(years)]
    padded = np.full((len(blocks), max(map(len, blocks))), np.nan)
    for row, block in zip(padded, blocks):
        row[: len(block)] = block
    estimates = []
    # Batches bound memory even for decades of daily starts.
    for first in range(0, resamples, 128):
        size = min(128, resamples - first)
        draws = rng.integers(len(blocks), size=(size, len(blocks)))
        samples = padded[draws].reshape(size, -1)
        counts = np.isfinite(samples).sum(axis=1)
        samples = samples[counts > 0]
        counts = counts[counts > 0]
        # Sorting puts missing entries last. Interpolate at (n-1)*p for
        # each row's own completed count without a Python loop per draw.
        samples.sort(axis=1)
        ranks = (counts[:, None] - 1) * _QUANTILES
        lower = np.take_along_axis(samples, ranks.astype(int), axis=1)
        upper = np.take_along_axis(samples, np.ceil(ranks).astype(int), axis=1)
        quantiles = lower + (upper - lower) * (ranks % 1)
        estimates.append(
            np.column_stack((np.nansum(samples, axis=1) / counts, quantiles))
        )
    valid = np.concatenate(estimates)
    return np.quantile(valid, [0.025, 0.975], axis=0) if len(valid) else None


def _summary(waits, years, work_hours, day_rate, rng, resamples, *, censored_years=()):
    """Return the summary, completed P80 and all-attempt P80 in fifths of an hour.

    Supply parallel vectors of nonnegative whole-hour waits and UTC start
    years for completions, plus one year per unfinished start. Years are
    positive integers. Work hours and resamples are positive integers.
    Supply a NumPy Generator for rng and a finite nonnegative day_rate
    or None to omit costs. An unavailable or unbounded P80 has no score.
    """
    hours = non_negative_values("waits", waits)
    years = non_negative_values("years", years)
    censored_years = non_negative_values("censored_years", censored_years)
    if hours.ndim != 1 or (hours % 1).any():
        raise ValueError("waits must be a vector of whole hours")
    for name, values in (("years", years), ("censored_years", censored_years)):
        if values.ndim != 1 or (values == 0).any() or (values % 1).any():
            raise ValueError(f"{name} must be a vector of positive integers")
    if len(hours) != len(years):
        raise ValueError("provide one entry in years per completed wait")
    try:
        for name, value in (("work_hours", work_hours), ("resamples", resamples)):
            positive(name, value)
            if not isinstance(value, Integral):
                raise ValueError(f"{name} must be an integer")
        if day_rate is not None:
            day_rate = non_negative("day_rate", day_rate)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc
    if not isinstance(rng, np.random.Generator):
        raise ValueError("rng must be a NumPy Generator")

    all_years = np.concatenate((years, censored_years))
    days = hours / 24
    hours = np.sort(hours)

    def p80_fifths(count):
        # The linear P80 rank is 4(count - 1)/5. Unfinished waits sort
        # after every completion. An exact rank needs no upper neighbour.
        k, r = divmod(4 * (count - 1), 5)
        upper = k + 1 if r else k
        if upper >= len(hours):
            return None
        return (5 - r) * int(hours[k]) + r * int(hours[upper])

    n_years = len(np.unique(years))
    points = bounds = score = cutoff_score = None
    if len(days):
        score = p80_fifths(len(hours))
        cutoff_score = p80_fifths(len(all_years))
        p50, p90 = np.quantile(days, (0.5, 0.9))
        points = np.array([days.mean(), p50, score / _FIFTHS_PER_DAY, p90])
    if n_years >= 2:
        # Retain years with no completions in the bootstrap population.
        samples = np.concatenate((days, np.full(len(censored_years), np.nan)))
        bounds = _year_intervals(samples, all_years, rng, int(resamples))

    def distribution(offset=0, scale=1):
        # Every completed replay has identical productive time. Both
        # transformations preserve order in every bootstrap draw.
        result = dict.fromkeys(_METRICS)
        if points is not None:
            result.update(zip(_METRICS, ((points + offset) * scale).tolist()))
        result["interval_95"] = (
            None
            if bounds is None
            else dict(zip(_METRICS, ((bounds + offset) * scale).T.tolist()))
        )
        return result

    return {
        "attempted": len(all_years),
        "completed": len(days),
        "censored": len(censored_years),
        "attempted_years": len(np.unique(all_years)),
        "completed_years": n_years,
        "wait_days": distribution(),
        "length_days": distribution(work_hours / 24),
        "cost": None if day_rate is None else distribution(work_hours / 24, day_rate),
    }, score, cutoff_score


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
