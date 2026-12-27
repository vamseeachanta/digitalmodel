"""Reporting-lag / partial-year completeness guardrail (issue #903, epic #890).

Purpose
-------
Several BSEE-derived sources publish on a *lag*: the most recent periods keep
receiving late filings for months (WAR) or are still mid-year (OGOR annual).
The raw counts for those trailing periods are therefore *artificially low* and
must NOT be read as a real decline. Concretely (verified by hand off
``mv_war_main_prop.txt`` in the issue):

================  =====================  ==============================
Activity year     Total WAR records      Workover/intervention (WO+REC+CHZ)
================  =====================  ==============================
2000              17,548                 2,864
2019               2,113                   162
2023               1,203                    20
2024                 598                     4
2025                 243                     0
================  =====================  ==============================

The monotonic collapse hits *every* activity type, so it is a **filing
artifact**, not a real cessation. OGOR-A is analogous: the current calendar
year is a *partial* year (e.g. 2025 has ~58k rows vs 100k+ for every full
year), so its total is structurally low.

What this module does
---------------------
Pure logic over a *passed-in* date-indexed series (no live fetch). Given the
series, an ``as_of`` date and a :class:`SourceConfig` describing the source's
granularity and reporting lag, it:

1. Classifies every period as ``COMPLETE`` / ``PARTIAL`` / ``PROVISIONAL``.
2. Computes a ``safe_window`` -- the date range ending at the latest *complete*
   period -- that downstream trend/forecast code should restrict itself to.
3. Provides :func:`guard_trend`, which truncates a series to the safe window
   before a trend is computed and *warns* (or raises) when the caller tried to
   trend over the incomplete tail.

The two completeness rules
--------------------------
* **WAR reporting-lag rule** (period granularity, e.g. weekly/monthly): a period
  is incomplete while it still lies inside the source's lag window measured back
  from ``as_of``. Periods whose *end* is more than ``lag_days`` before ``as_of``
  are ``COMPLETE``; the trailing ones inside the lag are ``PARTIAL`` (and, deep
  inside, ``PROVISIONAL`` -- the very newest periods that are barely populated).
* **OGOR partial-year rule** (annual granularity): the calendar year containing
  ``as_of`` is ``PARTIAL`` until it has ended *and* the lag has elapsed past its
  Dec-31 boundary. A whole year is only ``COMPLETE`` once
  ``as_of >= year_end + lag``.

Both rules are the same idea -- "is this period's collection window closed yet?"
-- specialised for sub-annual vs annual sources.
"""

from __future__ import annotations

import warnings
from dataclasses import dataclass
from enum import Enum
from typing import Iterable, Optional

import pandas as pd

__all__ = [
    "Completeness",
    "CompletenessReport",
    "IncompleteTrendWarning",
    "SourceConfig",
    "WAR_DEEPWATER_CONFIG",
    "OGOR_ANNUAL_CONFIG",
    "classify_completeness",
    "guard_trend",
]


class Completeness(str, Enum):
    """Per-period completeness classification.

    * ``COMPLETE``    -- collection window closed; safe to trend.
    * ``PARTIAL``     -- still inside the reporting lag / partial year; the count
      is artificially low and must be excluded from trends.
    * ``PROVISIONAL`` -- the newest period(s), barely populated; a strict subset
      of partial. Treated exactly like ``PARTIAL`` for the safe window but
      surfaced separately so dashboards can label "no data yet" vs "still
      filling in".
    """

    COMPLETE = "complete"
    PARTIAL = "partial"
    PROVISIONAL = "provisional"


class IncompleteTrendWarning(UserWarning):
    """Raised/warned when a trend is requested over incomplete trailing periods."""


@dataclass(frozen=True)
class SourceConfig:
    """Describes a lagged data source's completeness behaviour.

    Parameters
    ----------
    name:
        Human-readable source name (used in warning messages).
    granularity:
        A pandas period-style code: ``"W"`` (weekly), ``"M"`` (monthly),
        ``"Q"`` (quarterly) or ``"A"`` (annual / OGOR partial-year rule).
    lag_days:
        How long after a period's *end* late filings keep arriving. A period is
        considered COMPLETE only once ``as_of`` is at least this many days past
        the period end. For WAR this captures the multi-month loading lag; for
        OGOR annual it captures the post-year finalisation lag.
    provisional_days:
        Periods whose end is within this many days *before* ``as_of`` are flagged
        ``PROVISIONAL`` (the freshest, near-empty tail). Must be ``<= lag_days``
        to be meaningful; if ``0`` no period is ever provisional.
    """

    name: str
    granularity: str
    lag_days: int
    provisional_days: int = 0

    def __post_init__(self) -> None:
        if self.granularity not in {"W", "M", "Q", "A", "Y"}:
            raise ValueError(
                f"granularity must be one of W/M/Q/A(/Y), got {self.granularity!r}"
            )
        if self.lag_days < 0:
            raise ValueError("lag_days must be >= 0")
        if self.provisional_days < 0:
            raise ValueError("provisional_days must be >= 0")


# --- Curated configs for the two sources named in the issue --------------------

# BSEE WAR: late filings keep arriving for ~18 months; the issue's table shows
# 2024 and 2025 (and to a lesser extent 2023) still badly under-reported as of
# mid-2026. We treat the source as monthly with an 18-month lag and flag the
# freshest ~6 months as provisional. (Tune ``lag_days`` to the observed
# "reliable-through" cutoff for a given pull.)
WAR_DEEPWATER_CONFIG = SourceConfig(
    name="BSEE WAR (deepwater interventions)",
    granularity="M",
    lag_days=548,  # ~18 months
    provisional_days=183,  # ~6 months
)

# BSEE OGOR-A: annual. The current calendar year is partial until it has ended
# and a short finalisation lag elapses past Dec-31.
OGOR_ANNUAL_CONFIG = SourceConfig(
    name="BSEE OGOR-A (annual production)",
    granularity="A",
    lag_days=120,  # ~4 months post year-end finalisation
    provisional_days=0,
)


@dataclass(frozen=True)
class CompletenessReport:
    """Result of :func:`classify_completeness`.

    Attributes
    ----------
    flags:
        ``Series`` (indexed like the input, aligned to period *end* timestamps)
        of :class:`Completeness` values.
    safe_window:
        ``(start, end)`` timestamps of the contiguous range ending at the latest
        COMPLETE period. ``None`` if no period is complete.
    n_incomplete:
        Count of trailing periods flagged partial or provisional.
    config:
        The :class:`SourceConfig` used.
    as_of:
        The as-of timestamp used.
    """

    flags: pd.Series
    safe_window: Optional[tuple[pd.Timestamp, pd.Timestamp]]
    n_incomplete: int
    config: SourceConfig
    as_of: pd.Timestamp

    @property
    def has_incomplete_tail(self) -> bool:
        return self.n_incomplete > 0

    def safe_mask(self) -> pd.Series:
        """Boolean mask (aligned to ``flags.index``) of COMPLETE periods."""
        return self.flags == Completeness.COMPLETE


def _period_end(ts: pd.Timestamp, granularity: str) -> pd.Timestamp:
    """Return the *end* timestamp of the period containing ``ts``.

    ``"A"`` (annual) is normalised to pandas' current ``"Y"`` alias to avoid the
    ``FutureWarning`` while keeping ``"A"`` accepted in the public API.
    """
    freq = "Y" if granularity == "A" else granularity
    return pd.Period(ts, freq=freq).end_time


def _period_index(index: pd.Index, config: SourceConfig) -> pd.DatetimeIndex:
    if pd.api.types.is_numeric_dtype(index):
        if config.granularity not in ("A", "Y") or not pd.api.types.is_integer_dtype(index):
            raise ValueError("numeric period labels must be four-digit annual years")
        return pd.to_datetime(index.astype(str), format="%Y")
    return pd.to_datetime(index)


def classify_completeness(
    series: pd.Series | Iterable | pd.DataFrame,
    config: SourceConfig,
    as_of: Optional[pd.Timestamp | str] = None,
    *,
    value_column: Optional[str] = None,
) -> CompletenessReport:
    """Classify each period of a date-indexed series as complete/partial/provisional.

    Parameters
    ----------
    series:
        A date-indexed ``pd.Series``, a ``pd.DataFrame`` (use ``value_column`` or
        its first column), or any iterable convertible via ``pd.Series``. The
        index must be (or be coercible to) datetimes -- it is interpreted as the
        period each observation belongs to.
    config:
        :class:`SourceConfig` describing granularity and reporting lag.
    as_of:
        The reference "today". Defaults to ``pd.Timestamp.now().normalize()``.
        A period is COMPLETE only once ``as_of`` is at least ``config.lag_days``
        past that period's end.
    value_column:
        When ``series`` is a DataFrame, which column to use (defaults to the
        first column). The values themselves do not affect classification --
        only the index does -- but carrying them through keeps the API ergonomic.

    Returns
    -------
    CompletenessReport
    """
    as_of_ts = (
        pd.Timestamp(as_of)
        if as_of is not None
        else pd.Timestamp.now().normalize()
    )

    if isinstance(series, pd.DataFrame):
        col = value_column if value_column is not None else series.columns[0]
        s = series[col]
    elif isinstance(series, pd.Series):
        s = series
    else:
        s = pd.Series(list(series))

    if not isinstance(s.index, pd.DatetimeIndex):
        s = s.copy()
        s.index = _period_index(s.index, config)

    s = s.sort_index()

    flags: dict[pd.Timestamp, Completeness] = {}
    for idx in s.index:
        end = _period_end(idx, config.granularity)
        days_since_end = (as_of_ts - end).days
        if days_since_end >= config.lag_days:
            flags[idx] = Completeness.COMPLETE
        else:
            # Inside the lag window -> incomplete. Distinguish the freshest tail.
            days_to_end = (end - as_of_ts).days
            # period whose end is within provisional_days of as_of (either side
            # of as_of, i.e. just closed or not yet closed) is provisional.
            if config.provisional_days and days_to_end >= -config.provisional_days:
                flags[idx] = Completeness.PROVISIONAL
            else:
                flags[idx] = Completeness.PARTIAL

    flag_series = pd.Series(
        [flags[i] for i in s.index], index=s.index, name="completeness"
    )

    complete_idx = flag_series.index[flag_series == Completeness.COMPLETE]
    if len(complete_idx) == 0:
        safe_window = None
    else:
        safe_window = (complete_idx.min(), complete_idx.max())

    n_incomplete = int((flag_series != Completeness.COMPLETE).sum())

    return CompletenessReport(
        flags=flag_series,
        safe_window=safe_window,
        n_incomplete=n_incomplete,
        config=config,
        as_of=as_of_ts,
    )


def guard_trend(
    series: pd.Series | pd.DataFrame,
    config: SourceConfig,
    as_of: Optional[pd.Timestamp | str] = None,
    *,
    value_column: Optional[str] = None,
    on_incomplete: str = "warn",
) -> tuple[pd.Series, CompletenessReport]:
    """Truncate a series to its safe (complete) window before trending.

    Use this *immediately before* fitting a trend/forecast on a lagged source so
    the artificially low recent tail cannot bias the slope.

    Parameters
    ----------
    series, config, as_of, value_column:
        See :func:`classify_completeness`.
    on_incomplete:
        What to do when the series has an incomplete trailing tail:

        * ``"warn"`` (default) -- emit an :class:`IncompleteTrendWarning` and
          return the series truncated to the safe window.
        * ``"raise"`` -- raise :class:`ValueError` instead of warning.
        * ``"ignore"`` -- silently truncate, no warning.

    Returns
    -------
    (safe_series, report):
        ``safe_series`` is the input restricted to COMPLETE periods (ready to
        trend); ``report`` is the full :class:`CompletenessReport`.

    Raises
    ------
    ValueError
        If ``on_incomplete="raise"`` and an incomplete tail is present, or if no
        period is complete (nothing safe to trend on).
    """
    if on_incomplete not in {"warn", "raise", "ignore"}:
        raise ValueError("on_incomplete must be 'warn', 'raise' or 'ignore'")

    report = classify_completeness(
        series, config, as_of=as_of, value_column=value_column
    )

    # Reconstruct a value series aligned to the report's index for truncation.
    if isinstance(series, pd.DataFrame):
        col = value_column if value_column is not None else series.columns[0]
        values = series[col]
    else:
        values = series
    if not isinstance(values.index, pd.DatetimeIndex):
        values = values.copy()
        values.index = _period_index(values.index, config)
    values = values.sort_index()

    if report.safe_window is None:
        raise ValueError(
            f"{config.name}: every period is within the reporting lag "
            f"(as_of={report.as_of.date()}, lag_days={config.lag_days}); "
            "no complete data to trend on."
        )

    safe_mask = report.safe_mask()
    safe_series = values[safe_mask.values]

    if report.has_incomplete_tail:
        msg = (
            f"{config.name}: {report.n_incomplete} trailing period(s) are "
            f"incomplete (reporting lag {config.lag_days}d as of "
            f"{report.as_of.date()}). Excluded from trend; safe window is "
            f"{report.safe_window[0].date()}..{report.safe_window[1].date()}. "
            "Trending over the raw tail would misread reporting lag as decline."
        )
        if on_incomplete == "raise":
            raise ValueError(msg)
        if on_incomplete == "warn":
            warnings.warn(msg, IncompleteTrendWarning, stacklevel=2)

    return safe_series, report


# --- Data-driven tail check (issue #903, task 3) -------------------------------
# Appended below the original definitions so existing line locators stay valid.

__all__ += ["SuspectedLagWarning", "TailMagnitudeReport", "check_tail_magnitude"]


class SuspectedLagWarning(UserWarning):
    """Warned when trailing record counts are far below the preceding baseline."""


@dataclass(frozen=True)
class TailMagnitudeReport:
    """Result of :func:`check_tail_magnitude`.

    Attributes
    ----------
    suspect:
        Index labels of the trailing run of periods whose count is below
        ``min_ratio`` times the baseline median. Empty when no tail is suspect.
    baseline_median:
        Median of the ``baseline_periods`` values immediately before the suspect
        run, or before the last period when no run is found.
    ratios:
        ``Series`` of count / ``baseline_median`` for the suspect periods.
    beyond_config:
        Suspect periods that ``config`` (when given) classifies as COMPLETE.
        A non-empty list means the configured ``lag_days`` is shorter than the
        lag visible in this pull.
    reliable_through:
        Index label of the last period before the suspect run; the last period
        of the series when no tail is suspect.
    min_ratio, baseline_periods:
        The screening parameters used.
    """

    suspect: list
    baseline_median: float
    ratios: pd.Series
    beyond_config: list
    reliable_through: object
    min_ratio: float
    baseline_periods: int

    @property
    def is_suspect(self) -> bool:
        return len(self.suspect) > 0



def check_tail_magnitude(
    series: pd.Series,
    *,
    min_ratio: float,
    baseline_periods: int,
    config: Optional[SourceConfig] = None,
    as_of: Optional[pd.Timestamp | str] = None,
    on_suspect: str = "warn",
) -> TailMagnitudeReport:
    """Flag a trailing run of record counts that collapses against its baseline.

    The fixed ``lag_days`` of a :class:`SourceConfig` is an assumption about the
    source. This check reads the counts themselves: starting from the newest
    period it looks for the newest trailing run whose every count is below
    ``min_ratio`` times the median of the ``baseline_periods`` counts that
    precede the run. Starts whose baseline lies inside a low plateau are
    skipped, so a sustained collapse is still found. The run is then extended
    backwards while the condition keeps holding and is reported as suspect.

    ``min_ratio`` and ``baseline_periods`` are screening parameters chosen by the
    caller; no default is supplied because no published basis for one exists.
    A real decline steeper than ``min_ratio`` per run is indistinguishable from
    reporting lag by this check alone; the issue's evidence that WAR lag is a
    filing artifact is that the collapse hits every activity type at once.

    Parameters
    ----------
    series:
        Counts per period, indexed by period. Any ordered index works; a
        ``DatetimeIndex`` is required when ``config`` is given.
        Values must be finite and non-negative.
    min_ratio:
        A period is suspect when ``count < min_ratio * baseline_median``.
        Must satisfy ``0 < min_ratio <= 1``.
    baseline_periods:
        Number of periods before the run whose median forms the baseline.
    config, as_of:
        Optional. When given, suspect periods that
        :func:`classify_completeness` calls COMPLETE are listed in
        ``beyond_config``.
    on_suspect:
        ``"warn"`` (default) emits :class:`SuspectedLagWarning`; ``"raise"``
        raises ``ValueError``; ``"ignore"`` only returns the report.

    Raises
    ------
    ValueError
        On invalid parameters, non-finite or negative counts, too few periods to
        form a baseline, or a baseline median of zero (the check cannot assess
        a tail against an empty baseline and does not report a pass).
    """
    if on_suspect not in {"warn", "raise", "ignore"}:
        raise ValueError("on_suspect must be 'warn', 'raise' or 'ignore'")
    if not (0.0 < float(min_ratio) <= 1.0):
        raise ValueError("min_ratio must satisfy 0 < min_ratio <= 1")
    if int(baseline_periods) != baseline_periods or baseline_periods < 1:
        raise ValueError("baseline_periods must be a positive integer")
    if not isinstance(series, pd.Series):
        raise TypeError("series must be a pandas Series of counts per period")
    if config is not None and not isinstance(series.index, pd.DatetimeIndex):
        raise TypeError("config requires a DatetimeIndex of period timestamps")

    values = series.sort_index().astype("float64")
    if values.isna().any() or values.abs().eq(float("inf")).any():
        raise ValueError("counts must be finite (no NaN or inf)")
    if (values < 0).any():
        raise ValueError("counts must be non-negative")
    n = len(values)
    if n < baseline_periods + 1:
        raise ValueError(
            f"need at least baseline_periods + 1 = {baseline_periods + 1} "
            f"periods, got {n}"
        )

    def _baseline(start: int) -> float:
        return float(values.iloc[start - baseline_periods : start].median())

    def _holds(start: int) -> Optional[bool]:
        base = _baseline(start)
        if base <= 0.0:
            return None  # cannot assess against an empty baseline
        return bool((values.iloc[start:] < min_ratio * base).all())

    # Find the newest start whose tail collapses against its own baseline,
    # skipping starts whose baseline is itself inside a low plateau, then
    # extend the run backwards while the condition keeps holding.
    run_start = None
    s = n - 1
    while s >= baseline_periods:
        held = _holds(s)
        if held:
            run_start = s
            break
        s -= 1
    if run_start is not None:
        s = run_start - 1
        while s >= baseline_periods and _holds(s):
            run_start = s
            s -= 1

    if run_start is None:
        base = _baseline(n - 1)
        if base == 0:
            raise ValueError("baseline median is zero. The tail cannot be assessed")
        suspect: list = []
        ratios = pd.Series(dtype="float64")
        reliable = values.index[-1]
    else:
        base = _baseline(run_start)
        suspect = list(values.index[run_start:])
        ratios = values.iloc[run_start:] / base
        reliable = values.index[run_start - 1]

    beyond: list = []
    if config is not None and suspect:
        flags = classify_completeness(values, config, as_of=as_of).flags
        beyond = [i for i in suspect if flags.loc[i] == Completeness.COMPLETE]

    result = TailMagnitudeReport(
        suspect=suspect,
        baseline_median=base,
        ratios=ratios,
        beyond_config=beyond,
        reliable_through=reliable,
        min_ratio=float(min_ratio),
        baseline_periods=int(baseline_periods),
    )

    if suspect and on_suspect != "ignore":
        msg = (
            f"{len(suspect)} trailing period(s) from {suspect[0]} are below "
            f"{min_ratio:g} x the median of the preceding {baseline_periods} "
            f"period(s) ({base:g}); suspected reporting lag."
        )
        if beyond:
            msg += (
                f" {len(beyond)} of them are COMPLETE under "
                f"{config.name!r} (lag_days={config.lag_days}); the configured "
                "lag is shorter than the lag in this data."
            )
        if on_suspect == "raise":
            raise ValueError(msg)
        warnings.warn(msg, SuspectedLagWarning, stacklevel=2)

    return result
