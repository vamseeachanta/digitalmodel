# ABOUTME: Tests for the forward rig-days/yr intervention demand projection (#891).
# ABOUTME: Hand-worked cohort ageing, new-well pipeline, and refusal of bad inputs.
"""Tests for digitalmodel.well_access.demand_projection."""

from __future__ import annotations

import datetime
import math

import numpy as np
import pytest

from digitalmodel.well_access import AgeBandRate, project_rig_days

CURVE = [
    AgeBandRate(age_min_yr=0, age_max_yr=10, rate_per_well_year=0.1),
    AgeBandRate(age_min_yr=10, age_max_yr=30, rate_per_well_year=0.2),
]


def test_cohort_crosses_age_band_and_new_wells_added():
    # 100 wells first producing 2016; 10 new wells/yr from 2025; 45 rig-days each.
    rows = project_rig_days(
        {2016: 100}, CURVE, duration_days=45.0, start_year=2025,
        end_year=2027, new_wells_per_year=10,
    )
    assert [r.year for r in rows] == [2025, 2026, 2027]
    # 2025: cohort age 9 -> 0.1; new 10 wells age 0 -> 0.1: 11 events, 495 rig-days
    # 2026: cohort age 10 -> 0.2 = 20; 20 new wells x 0.1 = 2: 22 events, 990
    # 2027: 20 + 30 x 0.1 = 23 events, 1035 rig-days
    assert [r.wells_in_service for r in rows] == [110, 120, 130]
    assert [r.interventions for r in rows] == pytest.approx([11.0, 22.0, 23.0])
    assert [r.rig_days for r in rows] == pytest.approx([495.0, 990.0, 1035.0])
    assert all(r.basis == "scenario" for r in rows)


def test_age_outside_bands_and_future_cohort_add_nothing():
    rows = project_rig_days(
        {1990: 50, 2030: 40}, CURVE, duration_days=30.0,
        start_year=2025, end_year=2025,
    )
    # 1990 cohort is 35 yr old (past the last band); 2030 cohort not yet online.
    assert rows[0].wells_in_service == 50
    assert rows[0].interventions == 0.0
    assert rows[0].rig_days == 0.0


def test_numpy_integer_inputs_accepted():
    rows = project_rig_days(
        {np.int32(2020): np.int64(10)}, CURVE, duration_days=np.float32(40.0),
        start_year=np.int32(2025), end_year=np.int16(2025),
    )
    assert rows[0].rig_days == pytest.approx(40.0)


BAD_VALUES = [
    True, np.bool_(True), math.nan, None, "10", 1 + 0j,
    datetime.timedelta(days=1), datetime.datetime(2025, 1, 1),
    np.ma.masked, -1.0,
]


@pytest.mark.parametrize("bad", BAD_VALUES)
@pytest.mark.parametrize(
    "field", ["count", "year_key", "duration", "start", "end", "new", "rate"]
)
def test_bad_input_refused(field, bad):
    if bad == -1.0 and field in ("year_key", "start", "end"):
        pytest.skip("negative years are not checked here; ordering covers them")
    cohorts = {2016: 100}
    curve = list(CURVE)
    kw = dict(duration_days=45.0, start_year=2025, end_year=2026,
              new_wells_per_year=0.0)
    if field == "count":
        cohorts = {2016: bad}
    elif field == "year_key":
        try:
            cohorts = {bad: 100}
        except TypeError:  # unhashable masked constant
            pytest.skip("cannot be a dict key")
    elif field == "rate":
        curve = [AgeBandRate(0, 10, bad)]
    else:
        kw[{"duration": "duration_days", "start": "start_year",
            "end": "end_year", "new": "new_wells_per_year"}[field]] = bad
    with pytest.raises((TypeError, ValueError)):
        project_rig_days(cohorts, curve, **kw)


@pytest.mark.parametrize(
    "curve",
    [
        [],
        [AgeBandRate(5, 5, 0.1)],                       # empty band
        [AgeBandRate(0, 10, 0.1), AgeBandRate(8, 20, 0.2)],  # overlap
        [AgeBandRate(0, math.inf, 0.1)],               # unbounded
    ],
)
def test_bad_age_curve_refused(curve):
    with pytest.raises(ValueError):
        project_rig_days({2016: 1}, curve, 45.0, 2025, 2026)


def test_fractional_year_and_reversed_window_refused():
    with pytest.raises(ValueError):
        project_rig_days({2016.5: 1}, CURVE, 45.0, 2025, 2026)
    with pytest.raises(ValueError):
        project_rig_days({2016: 1}, CURVE, 45.0, 2026, 2025)
    with pytest.raises(ValueError):
        project_rig_days({2016: 1}, CURVE, 0.0, 2025, 2026)


# --- shipped scenario YAML (#891 item 2) ------------------------------------

from digitalmodel.well_access import load_demand_scenario, scenario_rig_days


def test_shipped_scenario_matches_committed_curve():
    scenario = load_demand_scenario()
    for case, committed in scenario["outputs"]["rig_days_per_yr"].items():
        rows = scenario_rig_days(scenario, case)
        assert [r.year for r in rows] == list(range(2026, 2036))
        assert [r.rig_days for r in rows] == pytest.approx(committed, abs=0.051)  # one-decimal rounding


def test_scenario_central_2026_by_hand():
    # Yearly OGOR-A 2025 inventory. Ages in 2026: first year <= 2006 (126 wells,
    # 37 pre-2000 + 89 in 2000-06) at 0.20; 2007-2016 (266) at 0.15; 2017-2025
    # (478) plus 34.7 new wells in 2026 at 0.10.
    events = 126 * 0.20 + 266 * 0.15 + (478 + 34.7) * 0.10  # 116.37 events
    row = scenario_rig_days(case="central")[0]
    assert row.year == 2026
    assert row.wells_in_service == pytest.approx(870 + 34.7)
    assert row.rig_days == pytest.approx(events * 55)  # 6400.35


def _scenario():
    return load_demand_scenario()


@pytest.mark.parametrize("bad", BAD_VALUES)
@pytest.mark.parametrize("field", ["wells", "first_year", "duration", "new", "rate"])
def test_scenario_bad_value_refused(field, bad):
    if bad == -1.0 and field == "first_year":
        pytest.skip("negative years are not checked here")
    s = _scenario()
    case = s["cases"]["central"]
    if field in ("wells", "first_year"):
        s["inventory"][0][field] = bad
    elif field == "duration":
        case["duration_days"] = bad
    elif field == "new":
        case["new_wells_per_year"] = bad
    else:
        case["age_curve"][0]["rate_per_well_year"] = bad
    with pytest.raises((TypeError, ValueError)):
        scenario_rig_days(s, "central")


@pytest.mark.parametrize("bad_case", ["nope", None, 1, True])
def test_scenario_unknown_case_refused(bad_case):
    with pytest.raises((TypeError, ValueError)):
        scenario_rig_days(case=bad_case)


@pytest.mark.parametrize("drop", ["inventory", "cases", "start_year", "end_year"])
def test_scenario_missing_section_refused(drop):
    s = _scenario()
    del s[drop]
    with pytest.raises(ValueError, match=drop):
        scenario_rig_days(s, "central")


def test_scenario_missing_column_and_reversed_decade_refused():
    s = _scenario()
    del s["inventory"][1]["wells"]
    with pytest.raises(ValueError, match="wells"):
        scenario_rig_days(s, "central")
    s = _scenario()
    s["inventory"][0].update(first_year=1999, last_year=1990)
    with pytest.raises(ValueError):
        scenario_rig_days(s, "central")


# --- water-depth band cases (#891 item 1) -----------------------------------

BAND_TOTALS = {1500: 704, 5000: 296, 7000: 101}  # BSEE borehole WATER_DEPTH floors


def test_depth_band_inventories_match_meta_counts():
    s = _scenario()
    counts = s["meta"]["wells_by_min_water_depth_ft"]["counts"]
    for floor, total in BAND_TOTALS.items():
        rows = s["depth_bands"][floor]["inventory"]
        assert sum(r["wells"] for r in rows) == total == counts[floor]


def test_depth_band_curves_match_committed():
    s = _scenario()
    committed = s["outputs"]["rig_days_per_yr_by_min_water_depth_ft"]
    assert sorted(committed) == sorted(BAND_TOTALS)
    for floor, by_case in committed.items():
        for case, curve in by_case.items():
            rows = scenario_rig_days(s, case, min_water_depth_ft=floor)
            assert [r.year for r in rows] == list(range(2026, 2036))
            assert [r.rig_days for r in rows] == pytest.approx(curve, abs=0.051)


def test_depth_band_5000_central_2026_by_hand():
    # >= 5,000 ft wells by age in 2026: first year <= 2006 (15) at 0.20;
    # 2007-2016 (83) at 0.15; 2017-2025 (198) plus 12.5 new wells at 0.10.
    events = 15 * 0.20 + 83 * 0.15 + (198 + 12.5) * 0.10  # 36.5 events
    row = scenario_rig_days(case="central", min_water_depth_ft=5000)[0]
    assert row.wells_in_service == pytest.approx(296 + 12.5)
    assert row.rig_days == pytest.approx(events * 55)  # 2007.5


def test_depth_floor_zero_or_none_is_all_depths():
    base = scenario_rig_days(case="high")
    assert scenario_rig_days(case="high", min_water_depth_ft=0) == base
    assert scenario_rig_days(case="high", min_water_depth_ft=None) == base


@pytest.mark.parametrize("floor", [np.int32(7000), 7000.0, 0.1 * 70000, 5000 * (1 + 1e-12)])
def test_depth_floor_numpy_and_float_on_edge_accepted(floor):
    want = scenario_rig_days(case="low", min_water_depth_ft=int(round(float(floor))))
    assert scenario_rig_days(case="low", min_water_depth_ft=floor) == want


@pytest.mark.parametrize(
    "bad",
    [True, np.bool_(True), math.nan, math.inf, "5000", 1 + 0j, -1.0, 2000, 5001,
     datetime.timedelta(days=1), datetime.datetime(2025, 1, 1), np.ma.masked],
)
def test_depth_floor_bad_or_unknown_refused(bad):
    s = _scenario()
    s["depth_bands"][1] = s["depth_bands"][1500]  # True or 1+0j must not reach this key
    with pytest.raises((TypeError, ValueError)):
        scenario_rig_days(s, "central", min_water_depth_ft=bad)


def test_depth_band_missing_section_or_case_refused():
    s = _scenario()
    del s["depth_bands"]
    with pytest.raises(ValueError, match="depth_bands"):
        scenario_rig_days(s, "central", min_water_depth_ft=1500)
    s = _scenario()
    del s["depth_bands"][1500]["new_wells_per_year"]["high"]
    with pytest.raises(ValueError, match="high"):
        scenario_rig_days(s, "high", min_water_depth_ft=1500)
    s = _scenario()
    s["depth_bands"][1500]["inventory"][0]["wells"] = math.nan
    with pytest.raises(ValueError):
        scenario_rig_days(s, "central", min_water_depth_ft=1500)
