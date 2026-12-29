"""Synthetic checks for weather replay, whole-year uncertainty and attribution."""

from inspect import signature
from time import perf_counter

import numpy as np
import pandas as pd
import pytest

from digitalmodel.marine_ops.installation.weather_downtime import (
    Activity,
    HourlyCampaign,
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
