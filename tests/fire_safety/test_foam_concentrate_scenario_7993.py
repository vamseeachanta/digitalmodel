"""Fixes F4 and F5 of the foam_system module report (#7993).

F4: ``concentrate_quantity`` took the hose streams as a separate argument,
although ``foam_demand`` had already counted their flow. Left out, the total
was 2340.000 L instead of 3300.000 L with no warning.

F5: under the ``max`` policy the design flow comes from the area with the
largest flow, the concentrate from the area with the largest volume. When
these differ, nothing reported it.

Hand values (synthetic criteria, labelled as such):
helideck 300 m2 x 6.5 L/min/m2 = 1950 L/min for 10 min = 19 500 L;
drill floor 400 m2 x 6.5 = 2600 L/min for 15 min = 39 000 L;
2 hoses x 400 L/min x 20 min = 16 000 L. At 3 %: area 1170 L, hose 480 L,
base 1650 L, with 100 % reserve 3300 L; without the hoses 1170 x 2 = 2340 L.
"""
import pytest

from digitalmodel.foam_system.sizing import (
    Citation, FoamCriterion, HoseStream, ProtectedArea, concentrate_quantity, foam_demand,
)

CITE = Citation(standard="SYNTHETIC", edition="test", clause="none")
HELI = ProtectedArea("helideck", 300.0, FoamCriterion("heli", 6.5, 10.0, CITE))
FLOOR = ProtectedArea("drill floor", 400.0, FoamCriterion("floor", 6.5, 15.0, CITE))
HOSES = [HoseStream("hose", 400.0, count=2, duration_min=20.0)]


def test_hose_streams_default_to_those_counted_in_the_demand():
    demand = foam_demand([HELI, FLOOR], HOSES, "max")
    conc = concentrate_quantity(demand, 3.0, 100.0)
    assert conc.hose_concentrate_l == pytest.approx(480.0, rel=1e-12)
    assert conc.total_concentrate_l == pytest.approx(3300.0, rel=1e-12)


def test_explicit_hose_streams_still_accepted_when_they_match():
    demand = foam_demand([HELI, FLOOR], HOSES, "max")
    conc = concentrate_quantity(demand, 3.0, 100.0, HOSES)
    assert conc.total_concentrate_l == pytest.approx(3300.0, rel=1e-12)


@pytest.mark.parametrize("hoses", [[], [HoseStream("hose", 400.0, count=1, duration_min=20.0)]])
def test_hose_streams_that_disagree_with_the_demand_are_refused(hoses):
    demand = foam_demand([HELI, FLOOR], HOSES, "max")
    with pytest.raises(ValueError, match="hose"):
        concentrate_quantity(demand, 3.0, 100.0, hoses)


def test_no_hoses_anywhere_gives_the_area_concentrate_only():
    demand = foam_demand([HELI, FLOOR], None, "max")
    conc = concentrate_quantity(demand, 3.0, 100.0)
    assert conc.total_concentrate_l == pytest.approx(2340.0, rel=1e-12)
    assert conc.warnings == ()


def test_same_area_governs_flow_and_concentrate_without_warning():
    demand = foam_demand([HELI, FLOOR], HOSES, "max")
    conc = concentrate_quantity(demand, 3.0, 0.0)
    assert conc.concentrate_area == "drill floor"
    assert conc.warnings == ()


def test_flow_and_concentrate_from_different_areas_are_reported():
    # A: 1000 m2 x 1 = 1000 L/min for 10 min = 10 000 L (largest flow);
    # B: 500 m2 x 1 = 500 L/min for 30 min = 15 000 L (largest volume).
    a = ProtectedArea("A", 1000.0, FoamCriterion("a", 1.0, 10.0, CITE))
    b = ProtectedArea("B", 500.0, FoamCriterion("b", 1.0, 30.0, CITE))
    demand = foam_demand([a, b], None, "max")
    assert demand.governing_area == "A"
    conc = concentrate_quantity(demand, 3.0, 0.0)
    assert conc.area_concentrate_l == pytest.approx(450.0, rel=1e-12)
    assert conc.concentrate_area == "B"
    assert len(conc.warnings) == 1
    assert "A" in conc.warnings[0] and "B" in conc.warnings[0]


def test_sum_policy_names_all_areas_and_gives_no_scenario_warning():
    demand = foam_demand([HELI, FLOOR], HOSES, "sum")
    conc = concentrate_quantity(demand, 3.0, 0.0)
    assert conc.concentrate_area == "all areas (simultaneous)"
    assert conc.warnings == ()


def test_generator_hoses_contribute_to_storage():
    demand = foam_demand([HELI, FLOOR], (hose for hose in HOSES), "max")
    assert demand.design_solution_flow_lpm == 3400
    assert concentrate_quantity(demand, 3, 100).total_concentrate_l == (39000 + 800 * 20) * 0.03 * 2
