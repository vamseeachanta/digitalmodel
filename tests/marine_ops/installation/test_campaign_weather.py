"""Synthetic checks for weather replay, whole-year uncertainty and attribution."""

from inspect import signature
from time import perf_counter

import numpy as np
import pandas as pd
import pytest

from digitalmodel.marine_ops.installation.weather_downtime import (
    Activity,
    HourlyCampaign,
    _summary,
    downtime_by_start_month,
)


def test_hand_counted_mixed_windows():
    assert list(signature(HourlyCampaign.analyze).parameters) == [
        "self",
        "starts",
        "p80_wait_limit_days",
        "day_rate",
        "resamples",
        "seed",
    ]
    t = pd.date_range("2024-01-01", periods=10, freq="h", tz="UTC")
    hs = pd.Series([0, 2, 0, 0, 0, 0, 0, 0, 0, 0], index=t)
    wind = pd.Series([0, 8, 0, 0, 0, 0, 8, 0, 0, 0], index=t)
    tp = pd.Series([6, 6, 9, 6, 6, 6, 6, np.nan, 6, 6], index=t)
    current = pd.Series([0, 0, 0, 0, 0, 0, 0, 0, 1, 0], index=t).drop(t[3])
    plan = HourlyCampaign(
        hs,
        [
            Activity("lift", 2, 2, tp_limit_s=9, wind_limit_m_s=8, current_limit_m_s=1),
            Activity("hookup", 2, 2, True, wind_limit_m_s=8, current_limit_m_s=1),
        ],
        tp_s=tp,
        wind_m_s=wind.tz_convert("Asia/Tokyo"),
        current_m_s=current,
    )
    # Hour 0 cannot start a pair. Hs and wind split hours 0 and 1.
    # Period blocks 2, current is absent at 3. Lift runs at 4,5.
    # Wind blocks 6 and current blocks 8. Hookup needs no period at 7.
    result = plan.simulate(t[0])
    assert result.finish == t[-1] + pd.Timedelta(hours=1)
    assert result.wait_hours == {"lift": 4, "hookup": 2}
    report = plan.analyze(day_rate=24)  # Synthetic unit rate of one per hour.
    assert list(report["wait_hours_by_activity"].items()) == [
        ("lift", 4),
        ("hookup", 2),
    ]
    causes = report["wait_hours_by_limit"]
    assert list(causes.values()) == [2, 1, 1, 1, 1]
    assert causes == {"wind": 2, "hs": 1, "tp": 1, "current": 1, "missing": 1}
    assert report["overall"]["wait_days"]["mean"] == 6 / 24
    assert report["overall"]["cost"]["p90"] == pytest.approx(10)
    assert report["overall"]["length_days"]["interval_95"] is None
    assert "not a forecast" in report["notice"]
    assert "equally" in report["attribution"]
    # Starting at 1 removes the lost calm hour. Wind and Hs still share 1.
    assert plan.analyze(t[1:2])["wait_hours_by_limit"] == {
        "wind": 1.5,
        "hs": 0.5,
        "tp": 1,
        "current": 1,
        "missing": 1,
    }


def test_whole_start_years_calendar_rank_cost_and_censoring():
    starts = pd.to_datetime(
        [
            "2022-01-01",
            "2022-01-02",
            "2022-02-01",
            "2023-01-01",
            "2023-01-02",
            "2024-01-01",
            "2024-02-29",
        ],
        utc=True,
    )
    # The only usable hours are the three 2022 starts and 3 January 2023.
    hs = pd.Series(
        [0, 0, 0, 0, np.nan],
        index=starts[:3].append(pd.to_datetime(["2023-01-03", "2024-02-29"], utc=True)),
    )
    plan = HourlyCampaign(hs, [Activity("lift", 1, 1)])
    report = plan.analyze(starts, p80_wait_limit_days=1.6, day_rate=24)
    jan = report["by_month"][1]
    assert (jan["attempted"], jan["completed"], jan["censored"]) == (5, 4, 1)
    assert (jan["attempted_years"], jan["completed_years"]) == (3, 2)
    # Sorted completed waits [0, 0, 1, 2] days. P80 lies 40% from 1 to 2.
    expected = {"mean": 0.75, "p50": 0.5, "p80": 1.4, "p90": 1.7}
    for key, days in expected.items():
        assert jan["wait_days"][key] == pytest.approx(days)
        assert jan["length_days"][key] == pytest.approx(days + 1 / 24)
        assert jan["cost"][key] == pytest.approx(24 * days + 1)
    # Year blocks [0,0], [2,1], [missing]. Even an all-2023 draw
    # cannot give a mean or median above 1.5, unlike resampling days.
    assert jan["wait_days"]["interval_95"]["mean"] == [0, 1.5]
    assert jan["wait_days"]["interval_95"]["p50"] == [0, 1.5]
    assert jan["cost"]["interval_95"]["mean"] == [1, 37]
    assert jan["length_days"]["interval_95"]["p90"] == pytest.approx(
        [1 / 24, 2 + 1 / 24]
    )
    assert report["overall"]["censored"] == 2
    assert report["best_months"] == [2]
    assert report["best_dates"] == ["02-01"]
    # 1 Jan [0,2] hits the limit exactly. 2 Jan [0,1] is below it.
    assert report["by_date"]["01-01"]["wait_days"]["p80"] == 1.6
    assert report["dates_under_limit"] == ["01-02", "02-01"]
    leap = report["by_date"]["02-29"]
    assert leap["censored"] == 1 and leap["wait_days"]["p80"] is None
    assert report["wait_hours_by_limit"]["missing"] == 72


@pytest.mark.parametrize(
    "first, second, limit",
    [
        (2, 13, 0.45),  # (2 + 4 * 13) / 120 days.
        (10, 13, 62 / 120),  # Multiplying this limit by 120 rounds above 62.
    ],
)
def test_strict_p80_cutoff_in_fifths_of_an_hour(first, second, limit):
    starts = pd.to_datetime(["2001-03-01", "2002-03-01"], utc=True)
    grid = pd.date_range(starts[0], starts[1] + pd.Timedelta(hours=second), freq="h")
    hs = pd.Series(1, index=grid)
    hs.loc[starts + pd.to_timedelta([first, second], unit="h")] = 0
    plan = HourlyCampaign(hs, [Activity("lift", 1, 1)])

    report = plan.analyze(starts, p80_wait_limit_days=limit)
    assert report["dates_under_limit"] == []
    assert report["by_date"]["03-01"]["wait_days"]["p80"] == limit
    assert report["overall"]["wait_days"]["p80"] == limit
    higher = plan.analyze(starts, p80_wait_limit_days=limit + 1e-12)
    lower = plan.analyze(starts, p80_wait_limit_days=limit - 1e-12)
    assert higher["dates_under_limit"] == ["03-01"]
    assert lower["dates_under_limit"] == []


@pytest.mark.parametrize("daily", [False, True])
def test_p80_cutoff_excludes_unfinished_march_starts(daily):
    grid = pd.date_range("2001-03-01", "2002-03-31 23:00", freq="h", tz="UTC")
    hs = pd.Series(0, index=grid, dtype=np.int32)
    hs.loc["2002-03-01":] = 5
    plan = HourlyCampaign(hs, [Activity("lift", 1, 1)])
    starts = None if daily else pd.to_datetime(["2001-03-01", "2002-03-01"], utc=True)
    report = plan.analyze(starts, p80_wait_limit_days=np.int32(1))

    # March 1 waits are 0 and at least 31 * 24 h. P80 is at least 24.8 days.
    march = report["by_date"]["03-01"]
    assert (march["completed"], march["censored"]) == (1, 1)
    assert march["wait_days"]["p80"] == 0
    assert "03-01" in report["best_dates"] and 3 in report["best_months"]
    assert report["by_month"][3]["censored"] == (31 if daily else 1)
    assert [d for d in report["dates_under_limit"] if d.startswith("03-")] == []


@pytest.mark.parametrize(
    "attempts, last_wait",
    [
        (6, 24),  # Rank 4 exactly, so the fifth completed wait alone sets P80.
        (7, 30),  # Rank 4.8 interpolates between 0 and 30 h, giving 24 h.
    ],
)
def test_p80_cutoff_uses_all_attempts_when_required_ranks_finish(attempts, last_wait):
    starts = pd.date_range("2001-01-01", periods=attempts, freq="YS", tz="UTC")
    # All but the last two starts finish immediately. The final start never finishes.
    hs = pd.Series(0.0, index=starts)
    hs.iloc[-2:] = np.nan
    hs.loc[starts[-2] + pd.Timedelta(hours=last_wait)] = 0
    plan = HourlyCampaign(hs.sort_index(), [Activity("lift", 1, 1)])

    report = plan.analyze(starts, p80_wait_limit_days=1)
    assert report["overall"]["censored"] == 1
    assert report["by_date"]["01-01"]["wait_days"]["p80"] < 1
    assert report["dates_under_limit"] == []
    higher = plan.analyze(starts, p80_wait_limit_days=25 / 24)
    assert higher["dates_under_limit"] == ["01-01"]


@pytest.mark.parametrize(
    "field, invalid",
    [
        ("waits", np.array([0.5])),
        ("waits", np.array([np.nan])),
        ("years", np.array([True])),
        ("censored_years", np.ma.array([2002], mask=True)),
        ("work_hours", np.bool_(True)),
        ("day_rate", True),
        ("rng", None),
        ("resamples", np.timedelta64(1, "h")),
    ],
)
def test_summary_checks_inputs_even_for_one_start(field, invalid):
    inputs = dict(
        waits=np.array([0], dtype=np.int32),
        years=np.array([2001], dtype=np.int32),
        work_hours=np.int32(1),
        day_rate=np.int32(24),
        rng=np.random.default_rng(0),
        resamples=np.int32(1),
    )
    with pytest.raises(ValueError, match=field):
        _summary(**{**inputs, field: invalid})


def test_p80_ties_keep_both_months_and_dates():
    starts = pd.to_datetime(
        ["2001-01-01", "2001-02-01", "2002-01-01", "2002-02-01"], utc=True
    )
    # January interpolates from 0 to 5 h. February always waits 4 h.
    good = starts + pd.to_timedelta([0, 4, 5, 4], unit="h")
    hs = pd.Series(0, index=good)
    report = HourlyCampaign(hs, [Activity("lift", 1, 1)]).analyze(starts)
    assert report["best_months"] == [1, 2]
    assert report["best_dates"] == ["01-01", "02-01"]
    for group in (*report["by_month"].values(), *report["by_date"].values()):
        assert group["wait_days"]["p80"] == 4 / 24


def test_wave_only_matches_original_replay_and_month_pooling():
    t = pd.date_range("2020-01-31 20:00", periods=11, freq="h", tz="UTC")
    hs = pd.Series([0, 2, 0, 0, 0, 2, 0, 0, 0, 2, 0], index=t).drop(t[5])
    plan = HourlyCampaign(hs, [Activity("lift", 2, 2), Activity("hookup", 2, 2, True)])
    # Checked against the pre-extension module. Lift can start at 2, 3, 6 or 7.
    # Hookup skips one blocked hour. After a lift at 7 only hour 10 remains.
    waits = [2, 1, 0, 0, 2, 1, 0]
    for i, start in enumerate(t):
        result = plan.simulate(start)
        if i >= len(waits):
            assert result is None
        else:
            assert result.wait_hours == {"lift": waits[i], "hookup": 1}
            assert result.finish == start + pd.Timedelta(hours=5 + waits[i])
    original = downtime_by_start_month(
        pd.Series([3, 2, 1, 1, 3, 2, 1], index=t[:7]).reindex(t)
    )
    report = plan.analyze(t)
    for month, old in original.items():
        new = report["by_month"][month]
        assert (new["attempted"], new["completed"]) == (
            old["attempted"],
            old["completed"],
        )
        for key in ("mean", "p50", "p80", "p90"):
            assert new["wait_days"][key] == old[f"{key}_days"]
    # Three hours lost to slot 1 plus three to slot 9. Slot 5 costs
    # four hookup pauses and three hours before the lift at 6.
    assert report["wait_hours_by_limit"]["hs"] == 6
    assert report["wait_hours_by_limit"]["missing"] == 7
    assert report["overall"]["cost"] is None


def test_two_state_chain_wait_for_two_consecutive_good_hours():
    # B -> G with probability 1/4, G -> G with probability 1/2.
    # From B, a good run starts after X ~ Geometric(1/4) bad hours.
    # Half the runs fail after one good hour, restarting from B.
    # E[wait] = 4 + (1 + E[wait])/2 = 9 hours before the successful pair.
    # N ~ Geometric(1/2) attempts. Wait = sum(X_i + 1) - 1, so
    # Var(wait) = E[N]*12 + Var(N)*5^2 = 74 square hours.
    rng = np.random.default_rng(9479)
    bad = rng.geometric(0.25, 20_000)
    good = rng.geometric(0.5, len(bad))
    values = np.repeat(np.tile([1, 0], len(bad)), np.column_stack((bad, good)).ravel())
    t = pd.date_range("2000-01-01", periods=len(values), freq="h")
    plan = HourlyCampaign(pd.Series(values, index=t), [Activity("lift", 2, 1)])
    # Start a fresh trial in B after each successful run. Drop the unfinished tail.
    starts = np.r_[0, np.cumsum(bad + good)[good >= 2]][:-1]
    observed = [plan.simulate(t[i]).wait_hours["lift"] for i in starts]
    print(f"{len(starts)} trials, mean wait {np.mean(observed):.4f} h")
    assert np.mean(observed) == pytest.approx(9, abs=5 * np.sqrt(74 / len(starts)))


def test_no_completions_cannot_win():
    hs = pd.Series([0, 0], index=pd.date_range("2024-01-01", periods=2, freq="h"))
    plan = HourlyCampaign(
        hs,
        [Activity("lift", 2, 1, tp_limit_s=8)],
        tp_s=pd.Series([6, np.nan], index=hs.index),
    )
    report = plan.analyze(p80_wait_limit_days=10)
    assert report["overall"]["censored"] == 1
    assert report["overall"]["length_days"]["mean"] is None
    assert (
        report["best_dates"]
        == report["best_months"]
        == report["dates_under_limit"]
        == []
    )
    assert report["wait_hours_by_limit"] == report["wait_hours_by_activity"] == {}


def test_invalid_limits_readings_and_analysis_inputs():
    hs = pd.Series([1, 1], index=pd.date_range("2024-01-01", periods=2, freq="h"))
    for key, value in (
        ("wind_limit_m_s", True),
        ("tp_limit_s", 0),
        ("current_limit_m_s", np.inf),
    ):
        with pytest.raises(ValueError, match=key):
            Activity("lift", 1, 2, **{key: value})
    lift = Activity("lift", 1, 2, wind_limit_m_s=8)
    for wind in (None, hs * -1, hs.astype(bool), hs * np.inf):
        with pytest.raises(ValueError, match="wind_m_s"):
            HourlyCampaign(hs, [lift], wind_m_s=wind)
    plan = HourlyCampaign(hs, [lift], wind_m_s=hs)
    for key, value in (
        ("day_rate", -1),
        ("p80_wait_limit_days", np.nan),
        ("resamples", 0),
        ("seed", True),
    ):
        with pytest.raises(ValueError, match=key):
            plan.analyze(**{key: value})


@pytest.mark.parametrize(
    "key",
    [
        "hours",
        "hs_limit_m",
        "tp_limit_s",
        "wind_limit_m_s",
        "current_limit_m_s",
        "p80_wait_limit_days",
        "day_rate",
        "resamples",
        "seed",
    ],
)
def test_campaign_numeric_inputs_reject_non_numeric_scalars(key):
    hs = pd.Series([0], index=pd.date_range("2024-01-01", periods=1, freq="h"))
    lift = Activity("lift", 1, 1, wind_limit_m_s=1)
    plan = HourlyCampaign(hs, [lift], wind_m_s=hs)
    invalid = [
        np.timedelta64(1, "ns"),
        np.datetime64("2024-01-01"),
        True,
        np.bool_(False),
        np.ma.masked,
        np.ma.array(1, mask=True),
        1j,
        "nan",
        "invalid",
        np.nan,
        np.inf,
    ]
    if key in ("hours", "hs_limit_m", "resamples", "seed"):
        invalid.append(None)
    for value in invalid:
        with pytest.raises(ValueError, match=key):
            if key in ("p80_wait_limit_days", "day_rate", "resamples", "seed"):
                plan.analyze(**{key: value})
            else:
                Activity("lift", **{"hours": 1, "hs_limit_m": 1, key: value})


def test_invalid_weather_readings():
    t = pd.date_range("2024-01-01", periods=2, freq="h")
    hs = pd.Series([0, 0], index=t)
    lift = Activity("lift", 1, 1, wind_limit_m_s=1)
    for value in (
        np.timedelta64(0, "h"),
        np.datetime64("2000-01-01"),
        np.ma.masked,
        True,
        np.bool_(False),
        1j,
        "0",
        "nan",
        "invalid",
    ):
        with pytest.raises(ValueError, match="wind_m_s"):
            HourlyCampaign(hs, [lift], wind_m_s=pd.Series([value, value], index=t))


def test_campaign_checks_activities_and_all_supplied_series():
    hs = pd.Series([0], index=pd.to_datetime(["2024-01-01"]))
    for activities in (None, [], [None], [True]):
        with pytest.raises(ValueError, match="activities"):
            HourlyCampaign(hs, activities)
    lift = Activity("lift", 1, 1)
    for key in ("tp_s", "wind_m_s", "current_m_s"):
        with pytest.raises(ValueError, match=key):
            HourlyCampaign(hs, [lift], **{key: hs.astype(bool)})


def test_missing_series_and_fully_missing_readings():
    t = pd.date_range("2024-01-01", periods=2, freq="h")
    hs = pd.Series([0, 0], index=t, dtype=np.int32)
    lift = Activity("lift", np.int32(1), np.int32(1), wind_limit_m_s=np.int32(1))
    with pytest.raises(ValueError, match="Hs"):
        HourlyCampaign(None, [lift], wind_m_s=hs)
    options = dict(
        p80_wait_limit_days=np.int32(1),
        day_rate=np.int32(24),
        resamples=np.int32(1),
        seed=np.int32(0),
    )
    complete = HourlyCampaign(hs, [lift], wind_m_s=hs).analyze(t, **options)
    assert complete["dates_under_limit"] == ["01-01"]
    assert complete["overall"]["cost"]["p80"] == 1
    for missing in (np.nan, None, pd.NA):
        plan = HourlyCampaign(
            hs, [lift], wind_m_s=pd.Series([missing, missing], index=t)
        )
        report = plan.analyze(t, **options)
        assert report["overall"]["censored"] == len(t)
        assert report["best_dates"] == report["dates_under_limit"] == []


def test_default_starts_need_a_midnight():
    hs = pd.Series([0], index=pd.to_datetime(["2024-01-01 01:00"]))
    plan = HourlyCampaign(hs, [Activity("lift", 1, 1)])
    with pytest.raises(ValueError, match="midnight"):
        plan.analyze()
    assert plan.analyze(hs.index)["overall"]["completed"] == 1


@pytest.mark.slow
def test_thirty_year_daily_start_runtime():
    t = pd.date_range("1994-01-01", "2024-01-01", inclusive="left", freq="h", tz="UTC")
    rng = np.random.default_rng(9479)
    hs, tp, wind, current = [
        pd.Series(rng.random(len(t)) * scale, index=t) for scale in (3, 12, 15, 2)
    ]
    activities = [
        Activity(
            f"step {i}",
            2 + i % 5,
            2.5 + i / 100,
            bool(i % 2),
            tp_limit_s=11,
            wind_limit_m_s=13,
            current_limit_m_s=1.8,
        )
        for i in range(20)
    ]
    start = perf_counter()
    plan = HourlyCampaign(hs, activities, tp_s=tp, wind_m_s=wind, current_m_s=current)
    report = plan.analyze(p80_wait_limit_days=30, day_rate=24)
    elapsed = perf_counter() - start
    print(
        f"{len(t)} hours, 20 activities, {len(t) // 24} daily starts in {elapsed:.3f} s"
    )
    total = report["overall"]
    assert total["attempted"] == 30 * 365 + 7
    assert 0 < total["censored"] < total["completed"]
    assert len(report["by_date"]) == 366
    assert sum(report["wait_hours_by_limit"].values()) == pytest.approx(
        sum(report["wait_hours_by_activity"].values())
    )
    assert elapsed < 30
