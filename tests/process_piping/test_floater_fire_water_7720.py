"""Floater marine-systems screen, fire-water slice (#7720).

Comparators are written here independently: area times rate arithmetic, equal
head loss on the two halves of a ring main checked by line_pressure_drop, and
plain p = rho g h for the pump discharge.
"""

import json
from dataclasses import asdict
from datetime import datetime, timedelta

import numpy as np
import pytest

from digitalmodel.foam_system.pump_redundancy import get_pump_criteria
from digitalmodel.process_piping.floater_screen import fire_water_demand, line_pressure_drop

G = 9.80665
BASIS = {"standard": "user basis", "edition": "project", "clause": "rate table"}
ZONES = [
    {"name": "process deck", "area_m2": 400.0, "application_rate_lpm_m2": 10.0},
    {"name": "wellhead", "area_m2": 150.0, "application_rate_lpm_m2": 20.0},
]
RING = dict(inner_diameter_m=0.3, roughness_m=4.5e-5, density_kg_m3=1025.0,
            kinematic_viscosity_m2_s=1.19e-6, path_a_length_m=120.0,
            path_b_length_m=360.0, elevation_change_m=15.0)


def test_demand_is_area_times_rate_plus_hydrants():
    r = fire_water_demand(deluge_zones=ZONES, rate_basis=BASIS, hydrant_count=2,
                          hydrant_flow_m3_h=60.0, hydrant_basis=BASIS)
    deluge_lpm = 400.0 * 10.0 + 150.0 * 20.0
    assert r["deluge_flow_m3_h"] == pytest.approx(deluge_lpm * 60 / 1000)
    assert r["hydrant_flow_m3_h"] == pytest.approx(120.0)
    assert r["demand_m3_h"] == pytest.approx(deluge_lpm * 60 / 1000 + 120.0)
    assert [z["flow_m3_h"] for z in r["zones"]] == pytest.approx([240.0, 180.0])
    assert r["ring_main"]["status"] == "not established"
    json.dumps(r, allow_nan=False)


def test_rates_need_a_cited_basis():
    with pytest.raises(ValueError, match="rate_basis"):
        fire_water_demand(deluge_zones=ZONES, rate_basis={"standard": "x"})
    with pytest.raises(ValueError, match="hydrant_basis"):
        fire_water_demand(deluge_zones=ZONES, rate_basis=BASIS, hydrant_count=1,
                          hydrant_flow_m3_h=60.0)


def test_ring_main_splits_for_equal_head_loss_and_sets_pump_pressure():
    r = fire_water_demand(deluge_zones=ZONES, rate_basis=BASIS, ring_main=RING,
                          remote_pressure_required_kpa=700.0)
    ring = r["ring_main"]
    qa, qb = ring["path_a_flow_m3_h"], ring["path_b_flow_m3_h"]
    assert qa + qb == pytest.approx(r["demand_m3_h"], rel=1e-12)
    assert qa > qb  # the shorter path carries more
    common = dict(inner_diameter_m=0.3, roughness_m=4.5e-5, density_kg_m3=1025.0,
                  kinematic_viscosity_m2_s=1.19e-6)
    ha = line_pressure_drop(flow_m3_h=qa, length_m=120.0, **common)["head_loss_m"]
    hb = line_pressure_drop(flow_m3_h=qb, length_m=360.0, **common)["head_loss_m"]
    assert ha == pytest.approx(hb, rel=1e-8)
    assert ring["head_loss_m"] == pytest.approx(ha, rel=1e-8)
    p = 700.0 + 1025.0 * G * (ha + 15.0) / 1000
    assert r["pump_discharge_pressure_kpa"] == pytest.approx(p, rel=1e-8)
    assert r["pump_head_m"] == pytest.approx(p * 1000 / (1025.0 * G), rel=1e-8)


def test_equal_paths_split_evenly():
    ring = {**RING, "path_b_length_m": 120.0}
    r = fire_water_demand(deluge_zones=ZONES, rate_basis=BASIS, ring_main=ring)
    assert r["ring_main"]["path_a_flow_m3_h"] == pytest.approx(r["demand_m3_h"] / 2, rel=1e-9)


def _pump_case(head=120.0):
    pumps = [dict(name=f"P{i}", flow_m3_h=flow, head_m=head, common_mode={"power": str(i)},
                  basis=dict(BASIS, clause=f"duty test {i}"))
             for i, flow in enumerate([450, 450, 300], 1)]
    criteria = dict(BASIS, required_independent_systems=2, capacity_fraction=1.0)
    return dict(deluge_zones=ZONES, rate_basis=BASIS, ring_main=RING, pump_systems=pumps,
                remote_pressure_required_kpa=700, redundancy=criteria)


def test_bundled_superseded_criteria_cannot_pass_as_project():
    case = _pump_case()
    record = asdict(get_pump_criteria("s_dp_001_1996_rev2"))
    record.update(record.pop("citation"))
    assert record["status"] == "superseded"
    case["redundancy"] = record
    with pytest.raises(ValueError, match="redundancy.status"):
        fire_water_demand(**case)


@pytest.mark.parametrize("status", [
    "", " project ", "PROJECT", "unknown", None, True, np.bool_(False),
    np.ma.masked, np.nan, np.int64(1), np.timedelta64(1, "D"), np.datetime64("NaT"),
    timedelta(days=1), datetime.min, 1j, np.array(["project"]),
])
def test_only_project_is_an_explicit_status(status):
    case = _pump_case()
    case["redundancy"]["status"] = status
    with pytest.raises(ValueError, match="redundancy.status"):
        fire_water_demand(**case)


def test_project_and_numpy_integer_duties_match_implicit_project():
    case = _pump_case()
    case.update(hydrant_count=2, hydrant_flow_m3_h=60, hydrant_basis=BASIS)
    expected = fire_water_demand(**case)
    case.update(hydrant_count=np.uint32(2), hydrant_flow_m3_h=np.int64(60))
    case["redundancy"].update(status="project", required_independent_systems=np.int64(2),
                              capacity_fraction=np.uint8(1))
    for pump in case["pump_systems"]:
        pump.update(flow_m3_h=np.int32(pump["flow_m3_h"]), head_m=np.uint16(pump["head_m"]))
    assert fire_water_demand(**case) == expected


def test_missing_pump_flow_column_names_first_missing_duty():
    case = _pump_case()
    for pump in case["pump_systems"]:
        del pump["flow_m3_h"]
    with pytest.raises(ValueError, match=r"pump_systems\[0\].flow_m3_h"):
        fire_water_demand(**case)


@pytest.mark.parametrize("value", [
    True, np.bool_(True), np.ma.masked, np.ma.array(1, mask=True), np.nan, None,
    timedelta(days=1), datetime.min, np.timedelta64(1, "D"), np.datetime64("NaT"),
    1 + 0j, "1x",
])
def test_pump_duty_and_count_refuse_non_numeric_inputs(value):
    case = _pump_case()
    for record, field in [(case["pump_systems"][0], "head_m"),
                          (case["pump_systems"][0], "flow_m3_h"),
                          (case["redundancy"], "capacity_fraction"),
                          (case["redundancy"], "required_independent_systems"),
                          (case, "hydrant_count")]:
        original = record[field] if field in record else 0
        record[field] = value
        with pytest.raises(ValueError, match=field):
            fire_water_demand(**case)
        record[field] = original


@pytest.mark.parametrize("field", [
    "ring_main", "remote_pressure_required_kpa", "pump_systems", "redundancy", "hydrant_basis",
])
def test_optional_fields_can_be_omitted_but_not_null(field):
    with pytest.raises(ValueError, match=field):
        fire_water_demand(deluge_zones=ZONES, rate_basis=BASIS, **{field: None})


def test_no_implicit_conversion_of_invalid_labels_to_text():
    with pytest.raises(ValueError, match="name"):
        fire_water_demand(deluge_zones=[dict(ZONES[0], name=np.nan)], rate_basis=BASIS)
    with pytest.raises(ValueError, match="note"):
        fire_water_demand(deluge_zones=ZONES, rate_basis=dict(BASIS, note=None))


def test_pump_redundancy_through_foam_system_criteria():
    case = _pump_case()
    pumps = case["pump_systems"]
    r = fire_water_demand(**case)
    pump = r["pump_redundancy"]
    assert pump["independent_set"] == ["P1", "P2"]  # P3 is short of 420 m3/h
    assert pump["meets_requirement"] is True
    pumps[1]["common_mode"] = pumps[0]["common_mode"]
    r = fire_water_demand(**case)
    assert r["pump_redundancy"]["meets_requirement"] is False
    assert r["pump_redundancy"]["shortfall"] == 1


def test_pump_check_needs_the_pump_head():
    with pytest.raises(ValueError, match="remote_pressure_required_kpa"):
        fire_water_demand(deluge_zones=ZONES, rate_basis=BASIS, pump_systems=[],
                          redundancy={})


def test_zone_rejects_text_area_naming_it():
    with pytest.raises(ValueError, match="area_m2"):
        fire_water_demand(deluge_zones=[{"name": "a", "area_m2": "1",
                                         "application_rate_lpm_m2": 10.0}],
                          rate_basis=BASIS)


def test_hydrant_duty_cannot_be_omitted_or_uncited():
    for kwargs in (dict(hydrant_count=2), dict(hydrant_count=2, hydrant_flow_m3_h=0),
                   dict(hydrant_count=0, hydrant_flow_m3_h=60)):
        with pytest.raises(ValueError, match="hydrant"):
            fire_water_demand(**_pump_case(), **kwargs)
    result = fire_water_demand(**_pump_case(), hydrant_count=2, hydrant_flow_m3_h=60,
                               hydrant_basis=BASIS)
    assert result["demand_m3_h"] == 420 + 2 * 60
    assert result["pump_redundancy"]["shortfall"] == 2


def test_balanced_transition_preserves_required_head():
    case = _pump_case(head=84.655)
    case.update(ring_main=dict(RING, inner_diameter_m=0.05, path_b_length_m=120),
                deluge_zones=[dict(area_m2=1.2897808639312895, application_rate_lpm_m2=10)])
    result = fire_water_demand(**case)
    # Colebrook f=0.04800744 at Re=2300 on each 120 m path.
    v = 2300 * 1.19e-6 / 0.05
    loss = 0.04800744 * (120 / 0.05) * v**2 / (2 * G)
    assert result["pump_head_m"] == pytest.approx(700000 / (1025 * G) + 15 + loss, abs=1e-8)
    assert result["pump_redundancy"]["shortfall"] == 2


def test_no_equal_head_split_at_friction_jump():
    with pytest.raises(ValueError, match="head balance"):
        fire_water_demand(deluge_zones=[dict(area_m2=5.5, application_rate_lpm_m2=10)],
                          rate_basis=BASIS, ring_main=RING)


def test_pump_duties_need_their_own_citations():
    case = _pump_case()
    result = fire_water_demand(**case)
    for i in range(1, 4):
        assert any(f"duty test {i}" in ref for ref in result["references"])
    del case["pump_systems"][1]["basis"]
    with pytest.raises(ValueError, match=r"pump_systems\[1\].basis"):
        fire_water_demand(**case)


@pytest.mark.parametrize("pressure", [float("nan"), float("inf"), False, "700", 0])
def test_supplied_remote_pressure_checked_without_ring(pressure):
    with pytest.raises(ValueError, match="remote_pressure_required_kpa"):
        fire_water_demand(deluge_zones=ZONES, rate_basis=BASIS,
                          remote_pressure_required_kpa=pressure)
