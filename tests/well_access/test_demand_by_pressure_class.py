# ABOUTME: Tests for splitting the #891 rig-days curve by pressure class for the
# ABOUTME: #892 HP-MODU crossover; hand-worked split, a crossover run, bad inputs.
"""Tests for digitalmodel.well_access.demand_by_pressure_class."""

from __future__ import annotations

import datetime
import math

import numpy as np
import pytest

from digitalmodel.field_development.hp_modu_supply import run_scenario
from digitalmodel.well_access import YearDemand, demand_by_pressure_class

ROWS = [
    YearDemand(year=2026, wells_in_service=100.0, interventions=10.0, rig_days=500.0),
    YearDemand(year=2027, wells_in_service=110.0, interventions=12.0, rig_days=600.0),
]


def test_split_by_hand():
    out = demand_by_pressure_class(ROWS, {10_000: 0.5, 15_000: 0.3, 20_000: 0.2})
    assert out["years"] == [2026, 2027]
    # 500 x 0.5 = 250, 500 x 0.3 = 150, 500 x 0.2 = 100; 600 -> 300, 180, 120
    assert out["demand_rig_days"][10_000] == pytest.approx([250.0, 300.0])
    assert out["demand_rig_days"][15_000] == pytest.approx([150.0, 180.0])
    assert out["demand_rig_days"][20_000] == pytest.approx([100.0, 120.0])


def test_numpy_keys_and_shares_accepted():
    out = demand_by_pressure_class(ROWS, {np.int32(15_000): np.float64(1.0)})
    assert list(out["demand_rig_days"]) == [15_000]
    assert out["demand_rig_days"][15_000] == pytest.approx([500.0, 600.0])


def test_feeds_crossover():
    # One 20,000 psi class: 2 rigs x 365 d x 0.5 x 1.0 = 365 rig-days/yr supply.
    # Demand 500 and 600 both exceed 365, so the crossover is 2026.
    split = demand_by_pressure_class(ROWS, {20_000: 1.0})
    result = run_scenario({
        **split,
        "fleet_rigs": {20_000: {"value": [2, 2], "source": "test"}},
        "utilization": {"value": 0.5, "source": "test"},
        "intervention_share": {"value": 1.0, "source": "test"},
    })
    assert result[20_000].year == 2026
    assert result[20_000].shortfall_rig_days == pytest.approx([135.0, 235.0])


@pytest.mark.parametrize("share", [
    math.nan, math.inf, -0.1, 1.1, True, np.bool_(True), None, "0.5", 0.5 + 0j,
    datetime.timedelta(1), datetime.datetime(2026, 1, 1), np.ma.masked,
])
def test_bad_share_refused(share):
    with pytest.raises((TypeError, ValueError)):
        demand_by_pressure_class(ROWS, {10_000: share, 20_000: 0.5})


@pytest.mark.parametrize("shares", [
    {}, {10_000: 0.5}, {10_000: 0.6, 20_000: 0.6}, {12_000: 1.0},
    {True: 1.0}, {"10000": 1.0}, {math.nan: 1.0}, {10_000: 0.5, 10_000.0: 0.5},
    [(10_000, 1.0)], None,
])
def test_bad_share_table_refused(shares):
    with pytest.raises((TypeError, ValueError)):
        demand_by_pressure_class(ROWS, shares)


@pytest.mark.parametrize("rows", [
    [], None, "rows", [ROWS[0]], [ROWS[1], ROWS[0]], [ROWS[0], ROWS[0]],
    [ROWS[0], {"year": 2027, "rig_days": 600.0}],
    [ROWS[0], YearDemand(2027, 110.0, 12.0, math.nan)],
    [ROWS[0], YearDemand(2027, 110.0, 12.0, -1.0)],
])
def test_bad_rows_refused(rows):
    with pytest.raises((TypeError, ValueError)):
        demand_by_pressure_class(rows, {10_000: 1.0})
