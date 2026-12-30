"""Second reader of the campaign weather replay (#9479 slice 1, PR #9483).

The reference below is written from the documented contract of
``HourlyCampaign`` only: it walks the record one hour at a time in plain
Python, with no prefix sums, bit masks, ``searchsorted`` or NumPy quantiles.
Comparator class: cross-solver (an independent implementation of the same
rules). Records, limits and rates are synthetic. Tolerances are fixed here,
before any run: waits and attribution are exact, statistics agree to 1e-12
relative, costs to 1e-9 relative.

Rules taken from the module docstrings and the #9483 body:
- an hour is workable when every active limit has a reading strictly below it;
  a missing reading of an active channel, or an hour absent from the Hs grid,
  blocks the hour;
- a continuous activity needs ``hours`` consecutive workable hours; an
  interruptible one needs ``hours`` workable hours in total; activities run in
  sequence and the record ends at its last hour;
- a blocked hour is shared equally among its failed limits plus one
  missing-data share; a workable hour skipped by a continuous activity is
  charged to the blocker that ends that short run;
- statistics use completed starts only, with linear percentiles; the P80
  cutoff counts an unfinished start as an unbounded wait and needs P80 over all
  attempts strictly below the limit.
"""

from __future__ import annotations

import math
from fractions import Fraction

import numpy as np
import pandas as pd
import pytest

from digitalmodel.marine_ops.installation.weather_downtime import (
    Activity,
    HourlyCampaign,
)

_CHANNELS = (
    ("hs", "hs_limit_m"),
    ("tp", "tp_limit_s"),
    ("wind", "wind_limit_m_s"),
    ("current", "current_limit_m_s"),
)


# --------------------------------------------------------------------------
# Reference replay, one hour at a time
# --------------------------------------------------------------------------


def _blockers(record, hour, activity):
    """Set of causes that block ``hour`` for ``activity`` (empty = workable)."""
    causes = set()
    for channel, field in _CHANNELS:
        limit = getattr(activity, field)
        if limit is None:
            continue
        value = record[channel][hour]
        if value is None or math.isnan(value):
            causes.add("missing")
        elif value >= limit:
            causes.add(channel)
    return causes


def _reference_replay(record, activities, start):
    """Return (waits by activity, causes per counted hour) or None if unfinished."""
    n = len(record["hs"])
    cursor = start
    waits, charged = {}, []
    for activity in activities:
        if activity.interruptible:
            worked, hour = 0, cursor
            while worked < activity.hours:
                if hour >= n:
                    return None
                blocked = _blockers(record, hour, activity)
                if blocked:
                    charged.append(blocked)
                else:
                    worked += 1
                hour += 1
            end = hour
        else:
            begin = cursor
            while True:
                if begin + activity.hours > n:
                    return None
                bad = [
                    h
                    for h in range(begin, begin + activity.hours)
                    if _blockers(record, h, activity)
                ]
                if not bad:
                    break
                begin = bad[-1] + 1
            # Every hour of [cursor, begin) is either blocked or a good hour
            # lost to the blocker that ended its short run.
            for h in range(cursor, begin):
                blocked = _blockers(record, h, activity)
                nxt = h
                while not blocked:
                    nxt += 1
                    blocked = _blockers(record, nxt, activity)
                charged.append(blocked)
            end = begin + activity.hours
        waits[activity.name] = end - cursor - activity.hours
        cursor = end
    return waits, charged


def _linear_quantile(sorted_values, p):
    """Linear percentile at rank (n - 1) p, by hand."""
    rank = (len(sorted_values) - 1) * Fraction(p).limit_denominator(100)
    lower = math.floor(rank)
    upper = math.ceil(rank)
    frac = float(rank - lower)
    lo, hi = sorted_values[lower], sorted_values[upper]
    if frac == 0:
        return lo
    return lo + (hi - lo) * frac


def _p80_all_attempts(waits):
    """P80 over all attempts with unfinished = +inf, exact rank."""
    ordered = sorted(math.inf if w is None else w for w in waits)
    rank = Fraction(4 * (len(ordered) - 1), 5)
    lower, upper = math.floor(rank), math.ceil(rank)
    lo, hi = ordered[lower], ordered[upper]
    if rank == lower:
        return lo
    if math.isinf(hi):
        return math.inf
    return lo + (hi - lo) * float(rank - lower)


def _record(rng, n, *, missing=0.02):
    """Synthetic hourly record; integer levels make the strict limits bite.

    Values persist over 3 h blocks, so continuous windows occur, and single
    hours are then dropped to missing at the given rate.
    """
    blocks = -(-n // 3)

    def level(values, p=None):
        return np.repeat(rng.choice(values, size=blocks, p=p), 3)[:n].astype(float)

    hs = level([0, 1, 2, 3], [0.45, 0.3, 0.15, 0.1])
    tp = level(np.arange(4, 12))
    wind = level(np.arange(0, 15))
    current = level([0.0, 0.5, 1.0], [0.5, 0.3, 0.2])
    for arr in (hs, tp, wind, current):
        arr[rng.random(n) < missing] = np.nan
    return {"hs": hs, "tp": tp, "wind": wind, "current": current}


def _series(record, index):
    return {k: pd.Series(v, index=index) for k, v in record.items()}


_PLAN = (
    Activity("transit", 3, 3, tp_limit_s=11),
    Activity("lay", 6, 2, True, wind_limit_m_s=15, current_limit_m_s=1.0),
    Activity("lift", 4, 2, tp_limit_s=10, wind_limit_m_s=12),
)


# --------------------------------------------------------------------------
# Hand-worked case, independent of both implementations
# --------------------------------------------------------------------------


def test_hand_worked_two_activity_record():
    t = pd.date_range("2030-06-01", periods=12, freq="h", tz="UTC")
    # hour:      0  1  2  3  4  5  6  7  8  9 10 11
    hs = [0, 0, 3, 0, 0, 0, 0, 0, 0, 0, 0, 0]
    wind = [0, 0, 0, 0, 20, 20, 0, np.nan, 0, 0, 0, 0]
    plan = HourlyCampaign(
        pd.Series(hs, index=t, dtype=float),
        [
            # Continuous 2 h, Hs < 1 m: hours 0-1 are good, so it starts at 0.
            Activity("deploy", 2, 1),
            # Interruptible 4 h, Hs < 1 m and wind < 15 m/s, from hour 2:
            # 2 Hs, 3 good, 4-5 wind, 6 good, 7 missing, 8 and 9 good -> ends 10.
            Activity("weld", 4, 1, True, wind_limit_m_s=15),
        ],
        wind_m_s=pd.Series(wind, index=t, dtype=float),
    )
    result = plan.simulate(t[0])
    assert result.wait_hours == {"deploy": 0, "weld": 4}
    assert result.finish == t[10]
    report = plan.analyze(t[:1])
    assert report["wait_hours_by_limit"] == {
        "wind": 2.0,
        "hs": 1.0,
        "missing": 1.0,
        "tp": 0.0,
        "current": 0.0,
    }
    # Starting at hour 1, deploy cannot use hours 1-2 (Hs at 2) and skips
    # good hour 1: both hours go to Hs. Deploy then runs 3-4; weld needs
    # 4 good hours from hour 5: 5 wind, 6 good, 7 missing, 8-10 good -> 11.
    late = plan.simulate(t[1])
    assert late.wait_hours == {"deploy": 2, "weld": 2}
    assert plan.analyze(t[1:2])["wait_hours_by_limit"]["hs"] == 2.0


# --------------------------------------------------------------------------
# Seeded cross-checks against the reference
# --------------------------------------------------------------------------


@pytest.mark.parametrize("seed", [1, 2, 3, 4, 5])
def test_simulate_and_attribution_match_reference(seed):
    rng = np.random.default_rng(9479 + seed)
    n = 24 * 20
    index = pd.date_range("2031-01-01", periods=n, freq="h", tz="UTC")
    record = _record(rng, n)
    s = _series(record, index)
    plan = HourlyCampaign(
        s["hs"], _PLAN, tp_s=s["tp"], wind_m_s=s["wind"], current_m_s=s["current"]
    )
    starts = rng.choice(n, size=60, replace=False)
    starts.sort()
    expected_causes = dict.fromkeys(("hs", "tp", "wind", "current", "missing"), 0.0)
    expected_totals = {a.name: 0 for a in _PLAN}
    finished = 0
    for start in starts:
        got = plan.simulate(index[start])
        ref = _reference_replay(record, _PLAN, int(start))
        if ref is None:
            assert got is None
            continue
        finished += 1
        waits, charged = ref
        assert got.wait_hours == waits
        assert got.finish == index[0] + pd.Timedelta(
            hours=int(start) + sum(waits.values()) + sum(a.hours for a in _PLAN)
        )
        for name, wait in waits.items():
            expected_totals[name] += wait
        for causes in charged:
            for cause in causes:
                expected_causes[cause] += 1 / len(causes)
    assert finished >= 10, "seeded record should finish most starts"
    report = plan.analyze(index[starts])
    assert report["wait_hours_by_activity"] == expected_totals
    got_causes = report["wait_hours_by_limit"]
    assert set(got_causes) == set(expected_causes)
    for cause, hours in expected_causes.items():
        assert got_causes[cause] == pytest.approx(hours, rel=1e-12, abs=1e-9)
    # Conservation: shared hours add back to the total wait.
    assert sum(got_causes.values()) == pytest.approx(sum(expected_totals.values()))


def test_unfinished_tail_matches_reference():
    """Starts near the end of the record are unfinished in both readers."""
    rng = np.random.default_rng(31)
    n = 24 * 5
    index = pd.date_range("2032-02-01", periods=n, freq="h", tz="UTC")
    record = _record(rng, n, missing=0.1)
    s = _series(record, index)
    plan = HourlyCampaign(
        s["hs"], _PLAN, tp_s=s["tp"], wind_m_s=s["wind"], current_m_s=s["current"]
    )
    unfinished = 0
    for start in range(n - 30, n):
        ref = _reference_replay(record, _PLAN, start)
        got = plan.simulate(index[start])
        assert (got is None) == (ref is None)
        unfinished += ref is None
    assert unfinished >= 1


def test_statistics_cost_and_cutoff_match_reference():
    rng = np.random.default_rng(94790)
    hours_per_year = 24 * 60  # 1 Jan - 1 Mar each year
    years = (2040, 2041, 2042, 2043)
    pieces, frames = [], []
    for year in years:
        index = pd.date_range(
            f"{year}-01-01", periods=hours_per_year, freq="h", tz="UTC"
        )
        rec = _record(rng, hours_per_year)
        frames.append(pd.DataFrame(rec, index=index))
        pieces.append(index)
    # Years are separate blocks; the gaps between them are absent hours.
    data = pd.concat(frames)
    grid = pd.date_range(data.index[0], data.index[-1], freq="h")
    full = data.reindex(grid)
    record = {k: full[k].to_numpy() for k in full}
    plan = HourlyCampaign(
        data["hs"],
        _PLAN,
        tp_s=data["tp"],
        wind_m_s=data["wind"],
        current_m_s=data["current"],
    )
    starts = pd.DatetimeIndex(
        [i for idx in pieces for i in idx if i.hour == 0 and i.day in (1, 8, 15, 22)]
    )
    rate = 48_000.0  # synthetic currency per 24 h
    limit_days = 1.5
    report = plan.analyze(
        starts, p80_wait_limit_days=limit_days, day_rate=rate, resamples=200
    )

    waits = []
    for start in starts:
        ref = _reference_replay(record, _PLAN, grid.get_loc(start))
        waits.append(None if ref is None else sum(ref[0].values()))
    work = sum(a.hours for a in _PLAN)

    def expect(group_waits):
        done = sorted(w / 24 for w in group_waits if w is not None)
        if not done:
            return None
        return {
            "mean": sum(done) / len(done),
            "p50": _linear_quantile(done, 0.5),
            "p80": _linear_quantile(done, 0.8),
            "p90": _linear_quantile(done, 0.9),
        }

    overall = expect(waits)
    got = report["overall"]
    assert got["attempted"] == len(waits)
    assert got["completed"] == sum(w is not None for w in waits)
    assert got["censored"] == sum(w is None for w in waits)
    for key, value in overall.items():
        assert got["wait_days"][key] == pytest.approx(value, rel=1e-12, abs=1e-12)
        assert got["length_days"][key] == pytest.approx(value + work / 24, rel=1e-12)
        assert got["cost"][key] == pytest.approx((value + work / 24) * rate, rel=1e-9)

    by_month, cutoff = {}, {}
    for start, wait in zip(starts, waits):
        by_month.setdefault(start.month, []).append(wait)
        cutoff.setdefault(start.strftime("%m-%d"), []).append(wait)
    for month, group in by_month.items():
        exp = expect(group)
        for key, value in exp.items():
            assert report["by_month"][month]["wait_days"][key] == pytest.approx(
                value, rel=1e-12, abs=1e-12
            )
    p80_month = {m: expect(g)["p80"] for m, g in by_month.items() if expect(g)}
    best = min(p80_month.values())
    assert sorted(report["best_months"]) == sorted(
        m for m, v in p80_month.items() if math.isclose(v, best, rel_tol=1e-12)
    )
    expected_dates = sorted(
        d for d, g in cutoff.items() if _p80_all_attempts(g) < limit_days * 24
    )
    assert sorted(report["dates_under_limit"]) == expected_dates


def test_bootstrap_range_collapses_when_every_year_is_identical():
    """Whole-year resampling of identical years has no spread (conservation)."""
    rng = np.random.default_rng(7)
    block = _record(rng, 24 * 30, missing=0.0)
    frames = []
    for year in (2050, 2051, 2052):
        index = pd.date_range(f"{year}-04-01", periods=24 * 30, freq="h", tz="UTC")
        frames.append(pd.DataFrame(block, index=index))
    data = pd.concat(frames)
    plan = HourlyCampaign(
        data["hs"],
        _PLAN,
        tp_s=data["tp"],
        wind_m_s=data["wind"],
        current_m_s=data["current"],
    )
    starts = pd.DatetimeIndex(
        [i for f in frames for i in f.index if i.hour == 0 and i.day <= 20]
    )
    overall = plan.analyze(starts, resamples=300, seed=3)["overall"]
    assert overall["completed_years"] == 3
    for key in ("mean", "p50", "p80", "p90"):
        low, high = overall["wait_days"]["interval_95"][key]
        point = overall["wait_days"][key]
        assert low == pytest.approx(point, rel=1e-12, abs=1e-12)
        assert high == pytest.approx(point, rel=1e-12, abs=1e-12)
