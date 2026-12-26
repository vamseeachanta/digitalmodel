"""HP-MODU supply and demand crossover, hand-worked on synthetic fleets (#892)."""

import datetime
import math

import numpy as np
import pytest

from digitalmodel.field_development.hp_modu_supply import (
    demand_at_or_above,
    demand_crossover,
    intervention_rig_days,
    run_scenario,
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
    # 20K: demand 40, 60 vs 50 -> 2035, shortfall 0, 10.
    # 10K: demand at or above 90 + 40 = 130 and 90 + 60 = 150 vs 100, 50 -> 2034,
    # shortfall 30, 100; wells 30 / 25 = 1.2 and 100 / 25 = 4.
    from digitalmodel.field_development.hp_modu_supply import load_scenario, run_scenario
    path = tmp_path / "scenario.yml"
    path.write_text(SCENARIO)
    result = run_scenario(load_scenario(path))
    assert sorted(result) == [10_000, 20_000]
    assert result[20_000].year == 2035
    assert result[20_000].shortfall_rig_days.tolist() == [0.0, 10.0]
    assert result[10_000].year == 2034
    assert result[10_000].shortfall_rig_days.tolist() == [30.0, 100.0]
    assert result[10_000].wells_deferred.tolist() == pytest.approx([1.2, 4.0])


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
    # shortfall 30 and 60 rig-days. 10K: supply 200 against demand at or above
    # 150 + 50, 100, 120, 140 = 200, 250, 270, 290 -> 2033 (2032 is equal).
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
        assert ten.get_title() == "10,000 psi: demand exceeds supply from 2033"
        assert ten.get_lines()[1].get_ydata().tolist() == [200, 250, 270, 290]
        assert twenty.get_title() == "20,000 psi: demand exceeds supply from 2034"
        supply, demand, cross = twenty.get_lines()
        assert supply.get_ydata().tolist() == [100, 100, 90, 80]
        assert demand.get_ydata().tolist() == [50, 100, 120, 140]
        assert list(cross.get_xdata()) == [2034, 2034]
        assert list(ten.get_lines()[2].get_xdata()) == [2033, 2033]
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


# --- After-merge read of #7017: demand must be cumulated like supply. ---

NESTED = {
    "years": [2034, 2035],
    "utilization": {"value": 1.0, "source": "synthetic test value"},
    "intervention_share": {"value": 1.0, "source": "synthetic test value"},
    "days_per_year": 100,
    "rig_days_per_well": 25,
    # One 20,000 psi rig, no 10,000 psi rigs: 1 x 100 d x 1 x 1 = 100 rig-days a year.
    "fleet_rigs": {20_000: {"value": [1, 1], "source": "synthetic"},
                   10_000: {"value": [0, 0], "source": "synthetic"}},
    # 100 rig-days for 20K wells and 50 for 10K wells: 150 in total against 100.
    "demand_rig_days": {20_000: [100, 100], 10_000: [50, 50]},
}


def test_nested_classes_shortfall_is_not_hidden():
    # 10K: demand at or above 100 + 50 = 150 vs supply 100 + 0 = 100 -> 2034,
    # shortfall 50 and 50, wells 50 / 25 = 2 a year. 20K: 100 vs 100 -> none.
    result = run_scenario(NESTED)
    assert result[10_000].year == 2034
    assert result[10_000].shortfall_rig_days.tolist() == [50.0, 50.0]
    assert result[10_000].wells_deferred.tolist() == [2.0, 2.0]
    assert result[20_000].year is None
    assert result[20_000].shortfall_rig_days.tolist() == [0.0, 0.0]


def test_demand_at_or_above_hand_worked():
    from digitalmodel.field_development.hp_modu_supply import demand_at_or_above
    # 20K [4, 1]; 15K 3 + 4 = 7 and 2 + 1 = 3; 10K 5 + 7 = 12 and 5 + 3 = 8.
    demand = demand_at_or_above({np.int64(10_000): np.array([5, 5], dtype=np.int32),
                                 15_000.0: [3, 2], np.int16(20_000): [4, 1]})
    assert {k: v.tolist() for k, v in demand.items()} == {
        20_000: [4.0, 1.0], 15_000: [7.0, 3.0], 10_000: [12.0, 8.0]}


def test_demand_at_or_above_missing_class_counts_zero():
    from digitalmodel.field_development.hp_modu_supply import demand_at_or_above
    demand = demand_at_or_above({20_000: [2, 3]})        # no 10K or 15K column
    assert {k: v.tolist() for k, v in demand.items()} == {
        20_000: [2.0, 3.0], 15_000: [2.0, 3.0], 10_000: [2.0, 3.0]}
    only_low = demand_at_or_above({10_000: [2, 3]})
    assert only_low[20_000].tolist() == [0.0, 0.0]
    assert only_low[10_000].tolist() == [2.0, 3.0]


@pytest.mark.parametrize("bad", [
    {}, None, [(10_000, [1.0])], {10_000: [1.0], 20_000: [1.0, 2.0]},
    {True: [1.0]}, {np.bool_(True): [1.0]}, {"10000": [1.0]}, {math.nan: [1.0]},
    {12_500: [1.0]}, {None: [1.0]}, {np.timedelta64(10_000): [1.0]},
    {datetime.timedelta(days=1): [1.0]}, {10_000 + 0j: [1.0]},
    {10_000: [-1.0]}, {10_000: []}, {10_000: 1.0}, {10_000: [[1.0]]},
] + [{10_000: bad} for bad in BAD_ARRAYS] + [{10_000: None}])
def test_demand_at_or_above_refuses_bad_inputs(bad):
    from digitalmodel.field_development.hp_modu_supply import demand_at_or_above
    with pytest.raises((TypeError, ValueError)):
        demand_at_or_above(bad)


@pytest.mark.parametrize("cls,values", [(10_000, [math.nan, 1.0]), (20_000, None),
                                        (20_000, [1.0, True])])
def test_scenario_refuses_bad_demand(cls, values):
    scenario = dict(NESTED)
    scenario["demand_rig_days"] = {**NESTED["demand_rig_days"], cls: values}
    with pytest.raises((TypeError, ValueError)):
        run_scenario(scenario)


def test_crossover_chart_cumulates_demand():
    import matplotlib.pyplot as plt
    from digitalmodel.field_development.hp_modu_supply import plot_crossover
    supply = supply_at_or_above({20_000: [100, 100]})
    fig = plot_crossover([2034, 2035], {k: supply[k] for k in (10_000, 20_000)},
                         {20_000: [100, 100], 10_000: [50, 50]})
    try:
        ten, twenty = fig.axes
        assert ten.get_title() == "10,000 psi: demand exceeds supply from 2034"
        assert ten.get_lines()[1].get_ydata().tolist() == [150.0, 150.0]
        assert twenty.get_title() == "20,000 psi: no crossover"
    finally:
        plt.close(fig)


# --- Second read, round 2: the fleet's unmet demand is the largest class shortfall. ---

def _fleet_unmet(supply_by_class, demand_by_class):
    """Least unmet demand by direct allocation: serve the highest class first and
    pass its leftover rig-days down to the classes below (a rig rated for P
    serves every well at or below P)."""
    spare = unmet = 0.0
    for psi in sorted(PRESSURE_CLASSES, reverse=True):
        available = spare + supply_by_class.get(psi, 0.0)
        need = demand_by_class.get(psi, 0.0)
        spare = max(available - need, 0.0)
        unmet += max(need - available, 0.0)
    return unmet


PRESSURE_CLASSES = (10_000, 15_000, 20_000)


def _one_year_scenario(rigs_by_class, demand_by_class):
    # days_per_year 100, utilization and share 1: one rig is 100 rig-days a year.
    return {
        "years": [2034, 2035],
        "utilization": {"value": 1.0, "source": "synthetic test value"},
        "intervention_share": {"value": 1.0, "source": "synthetic test value"},
        "days_per_year": 100,
        "rig_days_per_well": 25,
        "fleet_rigs": {k: {"value": [v, v], "source": "synthetic"} for k, v in rigs_by_class.items()},
        "demand_rig_days": {k: [v, v] for k, v in demand_by_class.items()},
    }


def test_case_a_fleet_unmet_is_the_largest_class_shortfall():
    # Rigs 20K 0, 10K 1 (100 rig-days); demand 20K 100, 10K 50.
    # 20K: 100 vs 0 -> short 100 (4 wells). 10K: 150 vs 100 -> short 50 (2 wells).
    # Direct allocation: no rig can serve the 20K wells, so 100 go unserved;
    # the 10K rig serves the 50 of 10K demand. Fleet unmet 100 = max(100, 50), not 50.
    result = run_scenario(_one_year_scenario({20_000: 0, 10_000: 1}, {20_000: 100, 10_000: 50}))
    assert result[20_000].shortfall_rig_days.tolist() == [100.0, 100.0]
    assert result[20_000].wells_deferred.tolist() == [4.0, 4.0]
    assert result[10_000].shortfall_rig_days.tolist() == [50.0, 50.0]
    unmet = _fleet_unmet({10_000: 100.0}, {20_000: 100.0, 10_000: 50.0})
    assert unmet == 100.0
    assert unmet == max(c.shortfall_rig_days[0] for c in result.values())
    assert unmet != result[10_000].shortfall_rig_days[0]


def test_case_b_lowest_class_shows_no_crossover_while_20k_is_short():
    # Rigs 20K 0, 10K 2 (200 rig-days); demand 20K 100, 10K 0.
    # 10K: 100 vs 200 -> no crossover. 20K: 100 vs 0 -> short 100 from 2034.
    result = run_scenario(_one_year_scenario({20_000: 0, 10_000: 2}, {20_000: 100, 10_000: 0}))
    assert result[10_000].year is None
    assert result[10_000].shortfall_rig_days.tolist() == [0.0, 0.0]
    assert result[20_000].year == 2034
    assert result[20_000].shortfall_rig_days.tolist() == [100.0, 100.0]
    assert _fleet_unmet({10_000: 200.0}, {20_000: 100.0}) == 100.0


def test_random_fleets_unmet_equals_largest_class_shortfall():
    rng = np.random.default_rng(7525)
    lowest_differs = 0
    for _ in range(500):
        supply = {psi: float(rng.integers(0, 4)) * 50.0 for psi in PRESSURE_CLASSES}
        demand = {psi: float(rng.integers(0, 6)) * 25.0 for psi in PRESSURE_CLASSES}
        cumulative = supply_at_or_above({k: [v] for k, v in supply.items()})
        wanted = demand_at_or_above({k: [v] for k, v in demand.items()})
        shortfall = {psi: demand_crossover([2034, 2035], np.repeat(cumulative[psi], 2),
                                           np.repeat(wanted[psi], 2)).shortfall_rig_days[0]
                     for psi in PRESSURE_CLASSES}
        unmet = _fleet_unmet(supply, demand)
        assert unmet == max(shortfall.values())
        lowest_differs += unmet != shortfall[10_000]
    assert lowest_differs > 0      # the lowest class alone understates it in some fleets
