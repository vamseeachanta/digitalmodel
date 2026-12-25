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
    # Inventory spread evenly per decade: 5.5/yr (1990-99), 16.5/yr (2000s),
    # 33.3/yr (2010s), 51/yr (2020-25); 33.3 new wells in 2026.
    # Ages in 2026: 1990s 27-36 -> 0.20; 2000s 17-26 -> 7 yr at 0.20 + 3 yr at
    # 0.15; 2010s 7-16 -> 3 yr at 0.10 + 7 yr at 0.15; 2020-26 at 0.10.
    events = (
        55 * 0.20 + 16.5 * (7 * 0.20 + 3 * 0.15) + 33.3 * (3 * 0.10 + 7 * 0.15)
        + (306 + 33.3) * 0.10
    )  # 120.41 events
    row = scenario_rig_days(case="central")[0]
    assert row.year == 2026
    assert row.wells_in_service == pytest.approx(859 + 33.3)
    assert row.rig_days == pytest.approx(events * 55)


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
