"""Fire-water pump redundancy screen (#3821 job 6).

Hand-computed worked case: demand 6000 L/min at 120 m, two independent
systems at 100 % each. Systems A (6600 L/min, 125 m) and B (6000 L/min, 120 m,
exactly at the limit) share no common mode; C (7000 L/min, 130 m) shares
power with A. Largest independent qualifying set = {A, B}, size 2 -> met.
"""

from pathlib import Path

import pytest
import yaml

from digitalmodel.foam_system.pump_redundancy import (
    FireWaterDemand,
    FireWaterPumpSystem,
    PumpRedundancyCriteria,
    get_pump_criteria,
    independent,
    screen_pump_redundancy,
)
from digitalmodel.foam_system.sizing import Citation

CITE = Citation("Synthetic screening basis", "test-A", "arithmetic fixture")
CURVE = Citation("Synthetic pump curve", "test-A", "duty point")


def criteria(n=2, fraction=1.0, edition="test-A"):
    return PumpRedundancyCriteria(
        standard="Synthetic screening basis",
        edition=edition,
        status="project",
        required_independent_systems=n,
        capacity_fraction=fraction,
        citation=Citation("Synthetic screening basis", edition, "arithmetic fixture"),
    )


def system(name, flow, head, power, area, suction):
    return FireWaterPumpSystem(
        name=name,
        flow_lpm=flow,
        head_m=head,
        common_mode={"power": power, "fire_area": area, "suction": suction},
        citation=CURVE,
    )


DEMAND = FireWaterDemand(flow_lpm=6000.0, head_m=120.0, citation=CITE)
A = system("A", 6600.0, 125.0, "gen-1", "P1", "SC1")
B = system("B", 6000.0, 120.0, "gen-2", "P2", "SC2")
C = system("C", 7000.0, 130.0, "gen-1", "P3", "SC3")


def test_worked_case_two_independent_full_capacity_systems():
    result = screen_pump_redundancy(DEMAND, [A, B, C], criteria())
    assert result.required_flow_lpm == pytest.approx(6000.0)
    assert result.independent_set == ("A", "B")
    assert result.independent_count == 2
    assert result.meets_requirement and result.shortfall == 0
    assert result.common_mode_pairs == (("A", "C", ("power",)),)
    margins = {c.name: c.flow_margin_lpm for c in result.checks}
    assert margins == pytest.approx({"A": 600.0, "B": 0.0, "C": 1000.0})


def test_shared_power_leaves_one_independent_system():
    result = screen_pump_redundancy(DEMAND, [A, C], criteria())
    assert result.independent_count == 1
    assert not result.meets_requirement
    assert result.shortfall == 1


def test_undersized_or_low_head_system_is_not_counted():
    low_flow = system("B", 5999.0, 125.0, "gen-2", "P2", "SC2")
    low_head = system("B", 6600.0, 119.0, "gen-2", "P2", "SC2")
    for b in (low_flow, low_head):
        result = screen_pump_redundancy(DEMAND, [A, b], criteria())
        assert result.independent_set == ("A",)
        assert not result.meets_requirement


def test_capacity_fraction_scales_required_flow():
    # 2 x 50 % basis: each system needs 3000 L/min.
    half = system("H", 3000.0, 120.0, "gen-3", "P4", "SC4")
    result = screen_pump_redundancy(DEMAND, [A, half], criteria(fraction=0.5))
    assert result.required_flow_lpm == pytest.approx(3000.0)
    assert result.meets_requirement
    assert not screen_pump_redundancy(DEMAND, [A, half], criteria()).meets_requirement


def test_switching_edition_changes_the_limit_used():
    three = criteria(n=3, edition="test-B")
    result = screen_pump_redundancy(DEMAND, [A, B, C], three)
    assert result.criteria.edition == "test-B"
    assert not result.meets_requirement and result.shortfall == 1


def test_field_units_match_si():
    demand = FireWaterDemand.from_units(
        flow=1000.0, flow_unit="gpm", head=400.0, head_unit="ft", citation=CITE
    )
    # NIST SP 811 (2008) B.8: 1 gal (U.S.) = 3.785412 L; 1 ft = 0.3048 m.
    assert demand.flow_lpm == pytest.approx(3785.411784)
    assert demand.head_m == pytest.approx(121.92)
    pump = FireWaterPumpSystem.from_units(
        name="P",
        flow=227.124707,
        flow_unit="m3/h",
        head=121.92,
        head_unit="m",
        common_mode={"power": "g"},
        citation=CURVE,
    )
    assert pump.flow_lpm == pytest.approx(3785.411784, rel=1e-8)
    with pytest.raises(ValueError):
        FireWaterDemand.from_units(
            flow=1.0, flow_unit="bbl/d", head=1.0, head_unit="m", citation=CITE
        )


def test_bundled_historical_criteria_need_opt_in():
    hist = get_pump_criteria("s_dp_001_1996_rev2")
    assert (hist.required_independent_systems, hist.capacity_fraction) == (2, 1.0)
    assert hist.citation.clause == "11.5" and hist.status == "superseded"
    with pytest.raises(ValueError, match="tests only"):
        screen_pump_redundancy(DEMAND, [A, B], hist)
    assert screen_pump_redundancy(
        DEMAND, [A, B], hist, allow_test_criteria=True
    ).meets_requirement
    with pytest.raises(ValueError, match="explicit boolean"):
        screen_pump_redundancy(DEMAND, [A, B], hist, allow_test_criteria=1)


def test_uncited_criteria_are_refused(tmp_path: Path):
    with pytest.raises(ValueError):
        Citation("NORSOK S-DP-001", "Rev. 2 (1996)", "")
    bad = tmp_path / "c.yml"
    row = {
        "standard": "Std",
        "edition": "Ed",
        "status": "project",
        "required_independent_systems": 2,
        "capacity_fraction": 1.0,
        "citation": {"standard": "Std", "edition": "Ed"},
    }
    bad.write_text(
        yaml.safe_dump({"schema_version": 1, "editions": {"row": row}}),
        encoding="utf-8",
    )
    with pytest.raises(ValueError, match="citation"):
        get_pump_criteria("row", bad)
    with pytest.raises(ValueError, match="match"):
        PumpRedundancyCriteria("S", "E", "project", 2, 1.0, Citation("S", "F", "1"))
    with pytest.raises(ValueError, match="unknown"):
        get_pump_criteria("latest")


def test_duplicate_yaml_key_refused(tmp_path: Path):
    bad = tmp_path / "d.yml"
    bad.write_text(
        "schema_version: 1\nschema_version: 1\neditions: {}\n", encoding="utf-8"
    )
    with pytest.raises(ValueError, match="duplicate"):
        get_pump_criteria("x", bad)


def test_missing_common_mode_category_is_refused_not_independent():
    partial = FireWaterPumpSystem(
        name="D",
        flow_lpm=7000.0,
        head_m=130.0,
        common_mode={"power": "gen-9"},
        citation=CURVE,
    )
    with pytest.raises(ValueError, match="categories"):
        screen_pump_redundancy(DEMAND, [A, partial], criteria())
    with pytest.raises(ValueError, match="categories"):
        independent(A, partial)
    with pytest.raises(ValueError, match="non-empty"):
        FireWaterPumpSystem("E", 1.0, 1.0, {}, CURVE)


@pytest.mark.parametrize("bad", [0.0, -1.0, float("nan"), float("inf"), True, "6000"])
def test_bad_numbers_refused(bad):
    with pytest.raises(ValueError):
        FireWaterDemand(flow_lpm=bad, head_m=120.0, citation=CITE)
    with pytest.raises(ValueError):
        system("X", bad, 120.0, "g", "a", "s")


def test_duplicate_names_and_empty_list_refused():
    with pytest.raises(ValueError, match="unique"):
        screen_pump_redundancy(DEMAND, [A, A], criteria())
    with pytest.raises(ValueError, match="at least one"):
        screen_pump_redundancy(DEMAND, [], criteria())
    with pytest.raises(ValueError, match=">= 1"):
        criteria(n=0)
