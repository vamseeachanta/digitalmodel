"""HP-MODU supply and demand crossover, hand-worked on synthetic fleets (#892)."""

import datetime
import math

import numpy as np
import pytest

from digitalmodel.field_development.hp_modu_supply import (
    demand_crossover,
    intervention_rig_days,
    supply_at_or_above,
)

BAD_SCALARS = [math.nan, math.inf, True, np.bool_(False), None, "0.5", 1j,
               datetime.timedelta(days=1), np.datetime64("2030-01-01")]
BAD_ARRAYS = [[1.0, math.nan], [1.0, True], [1.0, 1j], [1.0, None], ["1", "2"],
              np.ma.masked_array([1.0, 2.0], mask=[False, True]),
              np.array([1, 2], dtype="timedelta64[D]")]


def test_rig_days_hand_worked():
    # 2 rigs x (365 - 15) d x 0.8 x 0.25 = 140 rig-days; 0 rigs -> 0.
    days = intervention_rig_days(np.array([2, 0], dtype=np.int32), utilization=0.8,
                                 intervention_share=0.25, mob_demob_days_per_rig=15)
    assert days.tolist() == pytest.approx([140.0, 0.0])


@pytest.mark.parametrize("kw", ["utilization", "intervention_share",
                                "mob_demob_days_per_rig", "days_per_year"])
@pytest.mark.parametrize("bad", BAD_SCALARS + [-0.1, 400.0])
def test_rig_days_refuses_bad_scalars(kw, bad):
    args = dict(utilization=0.8, intervention_share=0.5)
    args[kw] = bad
    with pytest.raises((TypeError, ValueError)):
        intervention_rig_days([1.0], **args)


def test_rig_days_refuses_mob_demob_filling_the_year():
    with pytest.raises(ValueError):
        intervention_rig_days([1.0], utilization=1, intervention_share=1,
                              mob_demob_days_per_rig=365)


@pytest.mark.parametrize("bad", BAD_ARRAYS + [[-1.0], [], [[1.0]]])
def test_rig_days_refuses_bad_counts(bad):
    with pytest.raises((TypeError, ValueError)):
        intervention_rig_days(bad, utilization=0.8, intervention_share=0.5)


def test_higher_class_rigs_serve_lower_class_wells():
    supply = supply_at_or_above({10_000: [5, 5], 15_000: [3, 2], np.int64(20_000): [1, 0]})
    assert {k: v.tolist() for k, v in supply.items()} == {
        20_000: [1, 0], 15_000: [4, 2], 10_000: [9, 7]}


def test_missing_class_counts_as_zero():
    assert supply_at_or_above({20_000: [2.0]})[10_000].tolist() == [2.0]


@pytest.mark.parametrize("fleet", [
    {12_500: [1.0]}, {True: [1.0]}, {"15000": [1.0]}, {math.nan: [1.0]},
    {10_000: [1.0], 15_000: [1.0, 2.0]}, {10_000: [-1.0]}, {10_000: [math.nan]}, {},
])
def test_supply_refuses_bad_fleet(fleet):
    with pytest.raises((TypeError, ValueError)):
        supply_at_or_above(fleet)


def test_crossover_hand_worked():
    # Demand passes supply in 2034: shortfall 0, 0, 30, 60; 60 / 30 = 2 wells deferred.
    result = demand_crossover(np.array([2032, 2033, 2034, 2035], dtype=np.int32),
                              [100, 100, 90, 80], [50, 100, 120, 140], rig_days_per_well=30)
    assert result.year == 2034
    assert result.shortfall_rig_days.tolist() == [0.0, 0.0, 30.0, 60.0]
    assert result.wells_deferred.tolist() == [0.0, 0.0, 1.0, 2.0]


def test_no_crossover_and_no_well_duration():
    result = demand_crossover([2030, 2031], [10, 10], [10, 5])
    assert result.year is None
    assert result.shortfall_rig_days.tolist() == [0.0, 0.0]
    assert result.wells_deferred is None


@pytest.mark.parametrize("years", [[2031, 2030], [2030, 2030], [2030.5, 2031], [2030],
                                   [2030, math.nan], [2030, True]])
def test_crossover_refuses_bad_years(years):
    n = len(years)
    with pytest.raises((TypeError, ValueError)):
        demand_crossover(years, [1.0] * n, [1.0] * n)


@pytest.mark.parametrize("bad", BAD_ARRAYS + [[1.0, -1.0], [1.0]])
def test_crossover_refuses_bad_series(bad):
    with pytest.raises((TypeError, ValueError)):
        demand_crossover([2030, 2031], bad, [1.0, 1.0])
    with pytest.raises((TypeError, ValueError)):
        demand_crossover([2030, 2031], [1.0, 1.0], bad)


@pytest.mark.parametrize("bad", [b for b in BAD_SCALARS if b is not None] + [0.0, -1.0])
def test_crossover_refuses_bad_well_duration(bad):
    with pytest.raises((TypeError, ValueError)):
        demand_crossover([2030, 2031], [1.0, 1.0], [1.0, 1.0], rig_days_per_well=bad)
