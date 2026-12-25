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


def test_sensitivity_hand_worked():
    # 1 rig x 100 d: u=1, s=1 -> 100/yr, demand 80 then 120 -> crossover 2031;
    # u=0.5, s=1 -> 50/yr, demand 80 > 50 -> 2030; u=1, s=0.25 -> 25 -> 2030.
    from digitalmodel.field_development.hp_modu_supply import crossover_sensitivity
    grid = crossover_sensitivity(np.array([2030, 2031], dtype=np.int32), [1, 1], [80, 120],
                                 utilizations=[1.0, np.float32(0.5)],
                                 intervention_shares=[1.0, 0.25], days_per_year=100)
    assert grid == {(1.0, 1.0): 2031, (1.0, 0.25): 2030, (0.5, 1.0): 2030, (0.5, 0.25): 2030}
    assert crossover_sensitivity([2030, 2031], [2, 2], [10, 10], utilizations=[1.0],
                                 intervention_shares=[1.0], days_per_year=100) == {(1.0, 1.0): None}


@pytest.mark.parametrize("bad", [[], [1.1], [-0.1], [math.nan], [True], ["0.5"], [None], 0.5])
def test_sensitivity_refuses_bad_grid(bad):
    from digitalmodel.field_development.hp_modu_supply import crossover_sensitivity
    with pytest.raises((TypeError, ValueError)):
        crossover_sensitivity([2030, 2031], [1, 1], [1, 1], utilizations=bad,
                              intervention_shares=[0.5])
    with pytest.raises((TypeError, ValueError)):
        crossover_sensitivity([2030, 2031], [1, 1], [1, 1], utilizations=[0.5],
                              intervention_shares=bad)


SCENARIO = """
years: [2034, 2035]
utilization: {value: 0.5, source: synthetic test value}
intervention_share: {value: 1.0, source: synthetic test value}
days_per_year: 100
rig_days_per_well: 25
fleet_rigs: {20000: {value: [1, 1], source: synthetic}, 10000: {value: [1, 0], source: synthetic}}
demand_rig_days: {20000: [40, 60], 10000: [90, 90]}
"""


def test_scenario_from_yaml_hand_worked(tmp_path):
    # Rig-days: 20K 50/yr each year; 10K 50 then 0 -> supply 10K 100, 50.
    # 20K: demand 40, 60 vs 50 -> 2035, shortfall 0, 10. 10K: 90 vs 100, 50 -> 2035, 0, 40.
    from digitalmodel.field_development.hp_modu_supply import load_scenario, run_scenario
    path = tmp_path / "scenario.yml"
    path.write_text(SCENARIO)
    result = run_scenario(load_scenario(path))
    assert sorted(result) == [10_000, 20_000]
    assert result[20_000].year == 2035
    assert result[20_000].shortfall_rig_days.tolist() == [0.0, 10.0]
    assert result[10_000].shortfall_rig_days.tolist() == [0.0, 40.0]
    assert result[10_000].wells_deferred.tolist() == [0.0, 1.6]


@pytest.mark.parametrize("edit", [
    ("{value: 0.5, source: synthetic test value}", "0.5"),          # unsourced number
    ("{value: 0.5, source: synthetic test value}", "{value: 0.5, source: ''}"),
    ("{value: 0.5, source: synthetic test value}", "{value: .nan, source: x}"),
    ("{value: 0.5, source: synthetic test value}", "{value: true, source: x}"),
    ("20000: [40, 60], ", ""),                                       # class with no demand
    ("demand_rig_days", "demand"),                                   # missing key
    ("days_per_year: 100", "days_per_year: 100\nextra: 1"),          # unknown key
])
def test_scenario_refuses_bad_yaml(tmp_path, edit):
    from digitalmodel.field_development.hp_modu_supply import load_scenario, run_scenario
    path = tmp_path / "scenario.yml"
    path.write_text(SCENARIO.replace(*edit, 1))
    with pytest.raises((TypeError, ValueError)):
        run_scenario(load_scenario(path))


def test_demand_equal_to_supply_after_decimal_sums_is_not_a_crossover():
    # 0.1 + 0.2 = 0.30000000000000004 in floats; it is on the 0.3 supply, not above it.
    result = demand_crossover([2030, 2031], [0.3, 0.3], [0.1 + 0.2, 0.4])
    assert result.year == 2031
    assert result.shortfall_rig_days.tolist() == pytest.approx([0.0, 0.1])
    assert result.shortfall_rig_days[0] == 0.0


def test_crossover_chart_marks_year_and_shortfall(tmp_path):
    # 20K: supply 100, 100, 90, 80 vs demand 50, 100, 120, 140 -> crossover 2034,
    # shortfall 30 and 60 rig-days. 10K: supply 200 above demand 150 -> no crossover.
    import matplotlib.pyplot as plt
    from digitalmodel.field_development.hp_modu_supply import plot_crossover
    path = tmp_path / "crossover.png"
    fig = plot_crossover(np.array([2032, 2033, 2034, 2035], dtype=np.int32),
                         {20_000: [100, 100, 90, 80], 10_000: [200] * 4},
                         {np.int64(20_000): [50, 100, 120, 140], 10_000: [150] * 4},
                         output_path=path)
    try:
        assert path.stat().st_size > 0
        ten, twenty = fig.axes
        assert ten.get_title() == "10,000 psi: no crossover"
        assert twenty.get_title() == "20,000 psi: demand exceeds supply from 2034"
        supply, demand, cross = twenty.get_lines()
        assert supply.get_ydata().tolist() == [100, 100, 90, 80]
        assert demand.get_ydata().tolist() == [50, 100, 120, 140]
        assert list(cross.get_xdata()) == [2034, 2034]
        assert len(ten.get_lines()) == 2
        shaded = twenty.collections[0].get_paths()[0].vertices
        assert shaded[:, 1].max() == 140 and shaded[:, 0].min() == pytest.approx(2034)
    finally:
        plt.close(fig)


@pytest.mark.parametrize("supply,demand", [
    ({20_000: [1, 1]}, {10_000: [1, 1]}),            # classes differ
    ({}, {}),                                        # nothing to plot
    ({20_000: [1, math.nan]}, {20_000: [1, 1]}),
    ({20_000: [1, 1]}, {True: [1, 1]}),
    ({20_000: [1, 1]}, {20_000: [1, 1, 1]}),
    ([1, 1], {20_000: [1, 1]}),
])
def test_crossover_chart_refuses_bad_inputs(supply, demand):
    from digitalmodel.field_development.hp_modu_supply import plot_crossover
    with pytest.raises((TypeError, ValueError)):
        plot_crossover([2030, 2031], supply, demand)
