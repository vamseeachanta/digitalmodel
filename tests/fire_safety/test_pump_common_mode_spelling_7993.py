"""F7 of the foam_system report (#7993): common-mode spelling.

Two pump systems on the same generator written "gen-1" and "Gen-1 " (or
"gen  1" and "gen 1") were judged independent, so the screen counted both
and passed a single-power-source pair. Identifiers are now matched with
case and inner spacing ignored; the names as given are kept for display.
"""

import pytest

from digitalmodel.foam_system.pump_redundancy import (
    FireWaterDemand,
    FireWaterPumpSystem,
    PumpRedundancyCriteria,
    independent,
    screen_pump_redundancy,
)
from digitalmodel.foam_system.sizing import Citation

BASIS = "Synthetic screening basis"
CITE = Citation(BASIS, "test-F7", "arithmetic fixture")
CRITERIA = PumpRedundancyCriteria(BASIS, "test-F7", "project", 2, 1.0, CITE)
DEMAND = FireWaterDemand(flow_lpm=6000.0, head_m=120.0, citation=CITE)


def system(name, power, area="P1"):
    return FireWaterPumpSystem(
        name=name,
        flow_lpm=6600.0,
        head_m=125.0,
        common_mode={"power": power, "fire_area": name + "-room" if area is None else area},
        citation=CITE,
    )


@pytest.mark.parametrize("a, b", [
    ("gen-1", "Gen-1"), ("gen-1", "Gen- 1"), ("gen 1", "gen  1"), ("GEN-1", "gen-1 "),
])
def test_same_source_spelled_differently_is_not_independent(a, b):
    first = system("A", a, area=None)
    second = system("B", b, area=None)
    assert second.common_mode["power"] == b.strip()
    assert not independent(first, second)
    result = screen_pump_redundancy(DEMAND, [first, second], CRITERIA)
    assert result.independent_count == 1
    assert not result.meets_requirement
    assert result.common_mode_pairs == (("A", "B", ("power",)),)


def test_given_spelling_is_kept_for_display():
    first = system("A", "Gen-1", area=None)
    assert first.common_mode["power"] == "Gen-1"


def test_distinct_sources_stay_independent():
    first = system("A", "gen-1", area=None)
    second = system("B", "gen-2", area=None)
    assert independent(first, second)
    assert screen_pump_redundancy(DEMAND, [first, second], CRITERIA).meets_requirement


def test_category_names_stay_exact_and_fail_closed():
    """Only identifiers are normalised; a category spelt differently is refused."""
    first = system("A", "gen-1", area=None)
    second = FireWaterPumpSystem(
        name="B",
        flow_lpm=6600.0,
        head_m=125.0,
        common_mode={"Power": "gen-2", "fire_area": "B-room"},
        citation=CITE,
    )
    with pytest.raises(ValueError, match="different common-mode categories"):
        independent(first, second)
    with pytest.raises(ValueError, match="declares common-mode categories"):
        screen_pump_redundancy(DEMAND, [first, second], CRITERIA)


def test_duplicate_category_cannot_erase_shared_power():
    with pytest.raises(ValueError, match="duplicate"):
        FireWaterPumpSystem(name="A", flow_lpm=1000, head_m=80, citation=CITE,
                            common_mode={"power": "BUS A", "power ": "BUS B"})
