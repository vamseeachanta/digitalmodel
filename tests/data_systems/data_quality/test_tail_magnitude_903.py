"""Tests for the data-driven tail-magnitude lag check (#903, task 3).

The sourced fixture is the WAR table in issue #903, counted by hand from
``mv_war_main_prop.txt`` in BSEE ``eWellWARRawData.zip`` (records by
activity-start year). Synthetic series cover the remaining branches. A fixed
``as_of`` is passed wherever a config is used.
"""

import warnings

import pandas as pd
import pytest

from digitalmodel.data_systems.data_quality import (
    SourceConfig,
    SuspectedLagWarning,
    check_tail_magnitude,
)

_YEARS = [2000, 2008, 2015, 2019, 2023, 2024, 2025]
_IDX = pd.to_datetime([f"{y}-01-01" for y in _YEARS])
# Issue #903 table: total WAR records, and workover/intervention (WO+REC+CHZ).
WAR_TOTAL = pd.Series([17548, 8810, 3091, 2113, 1203, 598, 243], index=_IDX)
WAR_WORKOVER = pd.Series([2864, 1454, 352, 162, 20, 4, 0], index=_IDX)

# Annual view of the WAR lag already used by WAR_DEEPWATER_CONFIG (548 days).
WAR_ANNUAL_548 = SourceConfig(name="WAR annual", granularity="A", lag_days=548)
ISSUE_DATE = "2026-06-20"  # date issue #903 was filed


def _ts(y):
    return pd.Timestamp(f"{y}-01-01")


def test_issue_903_workover_tail_flags_2023_to_2025():
    # Hand check, baseline_periods=1, min_ratio=0.25:
    #   2025: 0  < 0.25 * 4   = 1.0    suspect
    #   2024: 4, 0 < 0.25 * 20  = 5.0  suspect
    #   2023: 20, 4, 0 < 0.25 * 162 = 40.5  suspect
    #   2019: 162 < 0.25 * 352 = 88.0  false -> run stops
    with pytest.warns(SuspectedLagWarning):
        r = check_tail_magnitude(WAR_WORKOVER, min_ratio=0.25, baseline_periods=1)
    assert r.suspect == [_ts(2023), _ts(2024), _ts(2025)]
    assert r.baseline_median == 162.0
    assert r.reliable_through == _ts(2019)
    assert r.ratios.loc[_ts(2023)] == pytest.approx(20 / 162, rel=1e-12)
    assert r.ratios.loc[_ts(2025)] == 0.0


def test_issue_903_configured_lag_misses_2023():
    # 2023 ends 2023-12-31: 902 days before 2026-06-20, >= 548, so the fixed
    # lag calls it COMPLETE. 2024 ends 536 days before, < 548, so PARTIAL.
    with pytest.warns(SuspectedLagWarning, match="configured lag is shorter"):
        r = check_tail_magnitude(
            WAR_WORKOVER,
            min_ratio=0.25,
            baseline_periods=1,
            config=WAR_ANNUAL_548,
            as_of=ISSUE_DATE,
        )
    assert r.beyond_config == [_ts(2023)]


def test_issue_903_total_records_depend_on_min_ratio():
    # 0.25: 2025 243 < 0.25 * 598 = 149.5 is false -> nothing suspect.
    r = check_tail_magnitude(
        WAR_TOTAL, min_ratio=0.25, baseline_periods=1, on_suspect="ignore"
    )
    assert r.suspect == [] and not r.is_suspect
    assert r.reliable_through == _ts(2025)
    # 0.5: 243 < 299; 598, 243 < 601.5; 1203 < 1056.5 is false -> 2024, 2025.
    r = check_tail_magnitude(
        WAR_TOTAL, min_ratio=0.5, baseline_periods=1, on_suspect="ignore"
    )
    assert r.suspect == [_ts(2024), _ts(2025)]
    assert r.baseline_median == 1203.0


def _monthly(values):
    idx = pd.date_range("2024-01-01", periods=len(values), freq="MS")
    return pd.Series(values, index=idx, dtype="float64")


def test_synthetic_collapse_uses_median_of_preceding_periods():
    s = _monthly([100.0] * 12 + [40.0, 20.0, 5.0])
    r = check_tail_magnitude(s, min_ratio=0.5, baseline_periods=6, on_suspect="ignore")
    assert len(r.suspect) == 3
    assert r.baseline_median == 100.0
    assert list(r.ratios) == [0.4, 0.2, 0.05]


def test_flat_series_and_interior_dip_pass():
    s = _monthly([100.0, 100.0, 10.0, 100.0, 100.0, 100.0])
    with warnings.catch_warnings():
        warnings.simplefilter("error")
        r = check_tail_magnitude(s, min_ratio=0.5, baseline_periods=3)
    assert r.suspect == []
    assert r.beyond_config == []


def test_raise_mode():
    s = _monthly([100.0] * 6 + [10.0])
    with pytest.raises(ValueError, match="suspected reporting lag"):
        check_tail_magnitude(s, min_ratio=0.5, baseline_periods=3, on_suspect="raise")


@pytest.mark.parametrize(
    "values, kwargs, match",
    [
        ([0.0, 0.0, 0.0, 0.0], {}, "baseline median is zero"),
        ([1.0, float("nan"), 1.0, 1.0], {}, "finite"),
        ([1.0, float("inf"), 1.0, 1.0], {}, "finite"),
        ([1.0, -1.0, 1.0, 1.0], {}, "non-negative"),
        ([1.0, 1.0], {"baseline_periods": 2}, "at least"),
        ([1.0, 1.0, 1.0], {"min_ratio": 0.0}, "min_ratio"),
        ([1.0, 1.0, 1.0], {"min_ratio": 1.5}, "min_ratio"),
        ([1.0, 1.0, 1.0], {"baseline_periods": 0}, "baseline_periods"),
        ([1.0, 1.0, 1.0], {"on_suspect": "skip"}, "on_suspect"),
    ],
)
def test_invalid_inputs_fail_closed(values, kwargs, match):
    params = {"min_ratio": 0.5, "baseline_periods": 1, **kwargs}
    with pytest.raises(ValueError, match=match):
        check_tail_magnitude(_monthly(values), **params)


def test_config_requires_datetime_index():
    s = pd.Series([100.0, 100.0, 10.0], index=[2019, 2020, 2021])
    with pytest.raises(TypeError, match="DatetimeIndex"):
        check_tail_magnitude(
            s, min_ratio=0.5, baseline_periods=1, config=WAR_ANNUAL_548
        )
    # Without a config an ordered integer index is accepted.
    r = check_tail_magnitude(s, min_ratio=0.5, baseline_periods=1, on_suspect="ignore")
    assert r.suspect == [2021] and r.reliable_through == 2020


def test_sustained_low_plateau_is_found_past_contaminated_baseline():
    # PR #5757 review: the newest baseline [100, 10, 10] has median 10, so the
    # newest start fails. Start 4 (baseline [100, 100, 10], median 100) holds
    # for [10, 10] < 50; start 3 (baseline [100, 100, 100]) holds for
    # [10, 10, 10] < 50. The run is the last three periods.
    s = _monthly([100.0, 100.0, 100.0, 10.0, 10.0, 10.0])
    r = check_tail_magnitude(s, min_ratio=0.5, baseline_periods=3, on_suspect="ignore")
    assert len(r.suspect) == 3
    assert r.baseline_median == 100.0
    assert r.reliable_through == s.index[2]
