"""Hourly examples with independently counted waits and exclusive finish times."""
import gzip
from pathlib import Path
import runpy

import numpy as np
import pandas as pd
import pytest

from digitalmodel.marine_ops.installation.weather_downtime import (
    Activity, HourlyCampaign, downtime_by_start_month, find_persistence_window,
)


def hours(values, start="2024-01-01"):
    return pd.Series(values, index=pd.date_range(start, periods=len(values), freq="h", tz="UTC"))


def test_missing_stamp_and_missing_value_break_run():
    hs = hours([0.5, 1.1, 0.5, 0.5, 0.5, np.nan, 0.5, 0.5])
    hs = hs.drop(hs.index[3])
    assert find_persistence_window(hs, hs.index[0], 2, 1) == hs.index[-2]
    assert find_persistence_window(hs, hs.index[-1], 2, 1) is None


def test_unsigned_duration_cannot_complete_with_only_one_workable_hour():
    hs = hours([0.5, 1.1])
    campaign = HourlyCampaign(hs, [Activity("lift", np.uint8(2), 1.0)])
    assert campaign.simulate(hs.index[0]) is None


def test_sequence_and_month_rollover():
    hs = hours([0, 2, 0, 0, 0, 2, 0], "2024-01-31 21:00")
    plan = HourlyCampaign(hs, [Activity("lift", 2, 1), Activity("hookup", 2, 1, True)])
    result = plan.simulate(hs.index[0])
    # Lift works slots 2,3. Hookup works 4,6. Finish at slot 7.
    assert result.finish == hs.index[-1] + pd.Timedelta(hours=1)
    assert result.wait_hours == {"lift": 2, "hookup": 1}
    assert plan.simulate(hs.index[3]) is None


def test_start_inside_absent_hour_and_first_possible_finish():
    hs = hours([0, 0, 0])
    plan = HourlyCampaign(hs.drop(hs.index[1]), [Activity("lift", 1, 1)])
    assert plan.simulate(hs.index[1]).wait_hours == {"lift": 1}
    assert plan.simulate(hs.index[0]).finish == hs.index[1]


def test_monthly_quantiles_pool_years_and_count_censoring():
    starts = pd.to_datetime(["2023-01-01", "2024-01-01", "2025-01-01", "2024-02-01"], utc=True)
    # January waits of 0 and 10 days give linear percentiles of 5, 8 and 9.
    result = downtime_by_start_month(pd.Series([0, 240, np.nan, np.nan], index=starts))
    jan = result[1]
    assert (jan["p50_days"], jan["p80_days"], jan["p90_days"]) == (5, 8, 9)
    assert (jan["attempted"], jan["completed"]) == (3, 2)
    assert result[2]["p80_days"] is None


@pytest.mark.parametrize("length,limit", [(0, 1), (1.1, 1), (1, np.inf), (1, -1)])
def test_reject_bad_activity(length, limit):
    with pytest.raises(ValueError):
        Activity("lift", length, limit)


def test_reject_subhourly_starts_and_unsorted_records():
    hs = hours([0, 0])
    with pytest.raises(ValueError):
        HourlyCampaign(hs[::-1], [Activity("lift", 1, 1)])
    with pytest.raises(ValueError):
        HourlyCampaign(hs, [Activity("lift", 1, 1)]).simulate(hs.index[0] + pd.Timedelta(minutes=1))


def test_stdmet_peak_of_valid_reports_and_full_utc_year(tmp_path):
    script = Path(__file__).resolve().parents[3] / "examples/marine_ops/wow1_weather_downtime/study.py"
    study = runpy.run_path(str(script))
    file = tmp_path / "42055h2024.txt.gz"
    with gzip.open(file, "wt") as stream:
        stream.write("#YY MM DD hh mm WVHT\n#yr mo dy hr mn m\n")
        for hh, mm, value in [(0, 0, "1.4"), (0, 10, "99.00"), (0, 20, "1.6"),
                              (1, 10, "999"), (3, 50, "0.8")]:
            stream.write(f"2024 01 01 {hh:02} {mm:02} {value}\n")
    previous = hours([1.8], "2023-12-31 23:00")
    with gzip.open(file, "at") as stream:
        stream.write("2023 12 31 23 50 1.9\n")
    merged = study["calendar_record"]([previous, study["read_file"](file)], 2023, 2024)
    assert merged.loc[previous.index[0]] == 1.9
    hs = merged.loc["2024"]
    assert hs.index.tz is not None and len(hs) == 366 * 24
    assert hs.iloc[0] == 1.6 and hs.iloc[3] == 0.8
    assert hs.iloc[1:3].isna().all()


def test_percentage_estimate_uses_strict_limit_and_calendar_denominator():
    script = Path(__file__).resolve().parents[3] / "examples/marine_ops/wow1_weather_downtime/study.py"
    simple = runpy.run_path(str(script))["simple_operability"]
    hs = hours([0, 1, np.nan, 0])
    estimate = simple(hs, [Activity("lift", 2, 1)])
    assert estimate["percent_calendar_hours_below"] == {"lift": 50}
    assert estimate["estimated_wait_days"] == 2 / 24


@pytest.mark.parametrize("interruptible", [True, False])
def test_limit_is_workable(interruptible):
    """Inclusive upper bound per metocean-stats WeatherWindow 1.3 and MCP weather_window."""
    hs = hours([1, 0, 0])
    plan = HourlyCampaign(hs, [Activity("lift", 2, 1, interruptible)])
    assert plan.simulate(hs.index[0]).wait_hours["lift"] == 0
