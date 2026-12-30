"""wow1 study, slice 4 of #9479: DPD and WSPD limits beside the Hs-only replay."""
import gzip
import json
from pathlib import Path
import runpy

import numpy as np
import pandas as pd
import pytest

from digitalmodel.marine_ops.installation.weather_downtime import Activity

HERE = Path(__file__).resolve().parents[3] / "examples/marine_ops/wow1_weather_downtime"
STUDY = runpy.run_path(str(HERE / "study.py"))


def hours(values, start="2024-01-01"):
    return pd.Series(values, index=pd.date_range(start, periods=len(values), freq="h", tz="UTC"))


def test_read_file_takes_hourly_maximum_of_valid_period_and_wind(tmp_path):
    file = tmp_path / "42055h2024.txt.gz"
    with gzip.open(file, "wt") as stream:
        stream.write("#YY MM DD hh mm WSPD WVHT DPD\n#yr mo dy hr mn m/s m sec\n")
        for hh, mm, wind, hs, period in [(0, 0, "8.0", "1.0", "7.10"), (0, 10, "99.0", "99.00", "99.00"),
                                         (0, 20, "9.5", "99.00", "99.00"), (1, 40, "99.0", "1.1", "11.40"),
                                         (2, 30, "6.0", "99.00", "99.00")]:
            stream.write(f"2024 01 01 {hh:02} {mm:02} {wind} {hs} {period}\n")
    wind = STUDY["read_file"](file, "WSPD")
    period = STUDY["read_file"](file, "DPD")
    assert wind.isna().tolist() == [False, True, False]
    assert wind.dropna().to_dict() == {pd.Timestamp("2024-01-01 00:00", tz="UTC"): 9.5,
                              pd.Timestamp("2024-01-01 02:00", tz="UTC"): 6.0}
    assert period.dropna().to_dict() == {pd.Timestamp("2024-01-01 00:00", tz="UTC"): 7.1,
                                pd.Timestamp("2024-01-01 01:00", tz="UTC"): 11.4}
    assert STUDY["read_file"](file).equals(STUDY["read_file"](file, "WVHT"))


def test_met_activities_add_only_the_listed_limits():
    base = [Activity("lift", 2, 1.5), Activity("hook up", 3, 2.0, True)]
    limits = {"lift": {"tp_limit_s": 10.0, "wind_limit_m_s": 12.0}}
    lift, hook = STUDY["met_activities"](base, limits)
    assert (lift.tp_limit_s, lift.wind_limit_m_s, lift.hs_limit_m) == (10.0, 12.0, 1.5)
    assert hook == base[1]
    with pytest.raises(ValueError, match="unknown activity"):
        STUDY["met_activities"](base, {"lft": {"tp_limit_s": 10.0}})
    with pytest.raises(ValueError, match="only tp_limit_s and wind_limit_m_s"):
        STUDY["met_activities"](base, {"lift": {"hs_limit_m": 1.0}})


def test_wind_hour_at_the_limit_delays_a_continuous_lift_by_hand():
    # Hs allows a 2 h lift from 00:00. Wind equals the 10 m/s limit at 01:00,
    # so the first window is 02:00-04:00: a 2 h wait. A gap at 05:00 blocks too.
    hs = hours([1.0] * 6)
    wind = hours([5.0, 10.0, 5.0, 5.0, 5.0, np.nan])
    tp = hours([8.0] * 6)
    lift = [Activity("lift", 2, 1.5, wind_limit_m_s=10.0)]
    waits, total = STUDY["replay"](hs, lift, hs.index[:2], tp_s=tp, wind_m_s=wind)
    assert total.tolist() == [2, 1]
    _, hs_only = STUDY["replay"](hs, [Activity("lift", 2, 1.5)], hs.index[:2])
    assert hs_only.tolist() == [0, 0]


def test_committed_results_never_wait_less_than_the_hs_only_replay():
    # Extra limits only remove workable hours, so each start finishes no earlier.
    results = json.loads((HERE / "results.json").read_text(encoding="utf-8"))
    met = results["with_period_and_wind"]
    assert met["assumptions"]["basis"] == "ASSUMED"
    for month, row in met["start_month"].items():
        base = results["start_month"][month]
        assert row["attempted"] == base["attempted"]
        assert row["completed"] <= base["completed"]
        for key in ("p50_days", "p80_days", "p90_days", "mean_days"):
            assert row[key] >= base[key] - 1e-12
    shares = met["wait_hours_by_limit"]
    assert set(shares) == {"hs", "tp", "wind", "current", "missing"}
    assert shares["current"] == 0
    assert sum(shares.values()) == pytest.approx(sum(row["wait_hours"] for row in met["pareto"]))
