"""O&M vessel access workability and expected standby cost (#5947).

Hand case: 4 hourly samples, a CTV (Hs <= 1.5 m, wind <= 12 m/s) is workable
in 2 of 4 hours -> p = 0.5. A 10 h task takes 10 / 0.5 = 20 h, 10 h standby.
"""

from __future__ import annotations

import math

import numpy as np
import pandas as pd
import pytest

from digitalmodel.weather_window.om_workability import (
    AccessLimits,
    access_workability,
    om_tradeoff,
    workable_hours,
)

CTV = AccessLimits("CTV", hs_max_m=1.5, wind_max_ms=12.0, day_rate=2400.0)
SOV = AccessLimits("SOV", hs_max_m=3.0, tp_max_s=12.0, day_rate=24000.0)


def _metocean(**overrides):
    data = {
        "hs_m": [1.0, 1.5, 2.0, 1.0],
        "tp_s": [6.0, 7.0, 8.0, 13.0],
        "wind_speed_ms": [8.0, 12.0, 10.0, 14.0],
    }
    data.update(overrides)
    return pd.DataFrame(data)


def test_ctv_workable_fraction_hand_case():
    # 1.5 m and 12 m/s sit exactly on the limit and count as workable.
    assert access_workability(_metocean(), CTV) == pytest.approx(0.5)


def test_sov_tp_limit_hand_case():
    # Hs all <= 3 m; Tp 13 s > 12 s in the last hour -> 3 of 4.
    assert access_workability(_metocean(), SOV) == pytest.approx(0.75)


def test_standby_and_cost_hand_case():
    table = om_tradeoff(
        _metocean(), [SOV, CTV], task_hours=10.0, downtime_cost_per_hour=100.0
    )
    assert list(table["vessel"]) == ["CTV", "SOV"]  # cheapest first
    row = table.iloc[0]
    assert row["calendar_hours"] == pytest.approx(20.0)
    assert row["standby_hours"] == pytest.approx(10.0)
    # 20 h of charter = 2000 + 20 h of downtime = 2000.
    assert row["vessel_cost"] == pytest.approx(2400.0 * 20 / 24)
    assert row["downtime_cost"] == pytest.approx(2000.0)
    assert row["total_cost"] == pytest.approx(4000.0)
    assert bool(row["feasible"]) is True


@pytest.mark.parametrize("missing", [np.nan, -99.0])
def test_missing_reading_is_not_workable_and_stays_in_record(missing):
    df = _metocean(hs_m=[1.0, missing, 1.0, 1.0], wind_speed_ms=[8.0] * 4)
    assert access_workability(df, CTV) == pytest.approx(0.75)


def test_never_workable_gives_infinite_cost_not_error():
    df = _metocean(hs_m=[4.0] * 4)
    row = om_tradeoff(df, [CTV], task_hours=5.0).iloc[0]
    assert bool(row["feasible"]) is False
    assert math.isinf(row["total_cost"])


def test_missing_column_named_in_error():
    df = _metocean().drop(columns=["tp_s"])
    with pytest.raises(ValueError, match="tp_s"):
        access_workability(df, SOV)
    # A vessel with no Tp limit does not need the column.
    assert access_workability(df, CTV) == pytest.approx(0.5)


def test_numpy_int32_inputs():
    df = pd.DataFrame(
        {"hs_m": np.array([1, 2, 1, 1], dtype=np.int32),
         "wind_speed_ms": np.array([8, 8, 13, 8], dtype=np.int32)}
    )
    limits = AccessLimits("CTV", hs_max_m=np.int32(1), wind_max_ms=np.int32(12),
                          day_rate=np.int32(2400))
    assert access_workability(df, limits) == pytest.approx(0.5)
    row = om_tradeoff(df, [limits], task_hours=np.int32(4)).iloc[0]
    assert row["calendar_hours"] == pytest.approx(8.0)


@pytest.mark.parametrize("bad", [0.0, -1.0, math.nan, math.inf])
def test_bad_task_hours_rejected(bad):
    with pytest.raises(ValueError):
        om_tradeoff(_metocean(), [CTV], task_hours=bad)


def test_bad_limits_and_empty_series_rejected():
    with pytest.raises(ValueError):
        AccessLimits("x", hs_max_m=math.nan, day_rate=1.0)
    with pytest.raises(ValueError):
        AccessLimits("x", hs_max_m=1.0, day_rate=-1.0)
    with pytest.raises(ValueError, match="no rows"):
        access_workability(_metocean().iloc[0:0], CTV)


# After-merge read of #6040, point 1: Hs is the required limit.
@pytest.mark.parametrize("bad", [None, math.nan, 0.0, -1.0, math.inf])
def test_hs_limit_is_required(bad):
    with pytest.raises((TypeError, ValueError), match="hs_max_m"):
        AccessLimits("null Hs", bad, 2400)


def test_null_hs_cannot_rank_first_on_unreadable_hs():
    # The second reader's repro: with Hs required, the null-Hs vessel cannot
    # be built, and the 1.5 m control has 0/2 workable rows.
    df = pd.DataFrame({"hs_m": [float("nan"), -99.0]})
    with pytest.raises(TypeError, match="hs_max_m"):
        om_tradeoff(df, [AccessLimits("null Hs", None, 2400),
                         AccessLimits("CTV", 1.5, 2400)], task_hours=5)
    row = om_tradeoff(df, [AccessLimits("CTV", 1.5, 2400)], task_hours=5).iloc[0]
    assert row["workability_pct"] == 0.0
    assert bool(row["feasible"]) is False
    assert math.isinf(row["total_cost"])


def test_fully_missing_hs_column_raises():
    df = pd.DataFrame({"wind_speed_ms": [8.0, 8.0]})
    with pytest.raises(ValueError, match="hs_m"):
        access_workability(df, CTV)


def test_optional_limits_accept_none_and_numpy_ints():
    lim = AccessLimits("x", np.int64(2), np.int64(100), None, None)
    assert lim.hs_max_m == 2.0 and lim.tp_max_s is None and lim.wind_max_ms is None
    with pytest.raises(ValueError, match="tp_max_s"):
        AccessLimits("x", 1.0, 1.0, tp_max_s=math.nan)


# --- window persistence and alpha factor (#5947, second slice) -----------------------------
# Hand case: 8 samples at 3 h. CTV workable (Hs <= 1.5 m, wind <= 12 m/s) in rows
# 1 1 0 1 1 1 1 0 -> windows of 6 h and 12 h. A 9 h task fits only the 12 h window:
# usable 12 / 24 h = 50 %. With alpha 0.8 the Hs limit is 1.2 m, so Hs 1.4 m fails:
# windows 6 h and 9 h, and the 9 h window still fits (equality): 9 / 24 = 37.5 %.
from digitalmodel.weather_window.om_workability import access_windows, workable_hours  # noqa: E402

LONG = pd.DataFrame({"hs_m": [1.0, 1.0, 2.0, 1.0, 1.0, 1.0, 1.4, 3.0],
                     "wind_speed_ms": [5.0] * 8})


def test_windows_hand_case():
    win = access_windows(LONG, CTV, time_step_hours=3.0, task_hours=9.0)
    assert win["windows_hours"] == [6.0, 12.0]
    assert win["window_count"] == 2 and win["longest_window_hours"] == 12.0
    assert win["usable_window_count"] == 1
    assert win["usable_window_pct"] == pytest.approx(50.0)
    # the fraction alone (6 of 8 rows) does not see that only one window fits
    assert access_workability(LONG, CTV) == pytest.approx(0.75)


def test_alpha_scales_the_hs_limit_only():
    win = access_windows(LONG, CTV, time_step_hours=3.0, task_hours=9.0, alpha=0.8)
    assert win["windows_hours"] == [6.0, 9.0]
    assert win["usable_window_count"] == 1
    assert win["usable_window_pct"] == pytest.approx(37.5)
    assert access_workability(LONG, CTV, alpha=0.8) == pytest.approx(5 / 8)
    windy = LONG.assign(wind_speed_ms=[12.0] * 8)  # wind at its limit stays workable
    # alpha 0.7: Hs limit 1.05 m; the 12 m/s wind limit is not scaled
    assert workable_hours(windy, CTV, alpha=0.7).tolist() == [True, True, False, True, True,
                                                              True, False, False]


def test_missing_reading_ends_a_window():
    gap = LONG.assign(hs_m=[1.0, 1.0, 1.0, float("nan"), 1.0, 1.0, 1.0, 1.0])
    win = access_windows(gap, CTV, time_step_hours=3.0, task_hours=12.0)
    assert win["windows_hours"] == [9.0, 12.0] and win["usable_window_count"] == 1


def test_tradeoff_adds_window_columns_only_with_a_time_step():
    plain = om_tradeoff(LONG, [CTV], task_hours=9.0)
    assert "usable_window_pct" not in plain.columns
    table = om_tradeoff(LONG, [CTV], task_hours=9.0, time_step_hours=3.0, alpha=0.8)
    row = table.iloc[0]
    assert row["usable_window_pct"] == pytest.approx(37.5)
    assert row["workability_pct"] == pytest.approx(62.5)
    assert row["longest_window_hours"] == 9.0


@pytest.mark.parametrize("alpha", [0.0, -0.5, 1.2, float("nan"), True])
def test_alpha_out_of_range_refused(alpha):
    with pytest.raises((ValueError, TypeError)):
        access_windows(LONG, CTV, time_step_hours=3.0, task_hours=9.0, alpha=alpha)


@pytest.mark.parametrize("step", [0.0, -3.0, float("nan")])
def test_bad_time_step_refused(step):
    with pytest.raises(ValueError):
        access_windows(LONG, CTV, time_step_hours=step, task_hours=9.0)


def test_numpy_integer_step_and_task():
    win = access_windows(LONG, CTV, time_step_hours=np.int64(3), task_hours=np.int32(9))
    assert win["usable_window_pct"] == pytest.approx(50.0)


@pytest.mark.parametrize("values", [[True, False], [1., False]])
def test_access_requires_measurements(values):
    with pytest.raises(ValueError, match="hs_m"):
        workable_hours(pd.DataFrame({"hs_m": values}), AccessLimits("test", 1.5, 2400))
