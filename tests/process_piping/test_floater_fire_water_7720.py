"""Floater marine-systems screen, fire-water slice (#7720).

Comparators are written here independently: area times rate arithmetic, equal
head loss on the two halves of a ring main checked by line_pressure_drop, and
plain p = rho g h for the pump discharge.
"""

import json

import pytest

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


def test_duplicate_power_category_cannot_hide_shared_supply():
    case = _pump_case()
    case["pump_systems"][0]["common_mode"] = {"power": "2", "power ": "backup"}
    with pytest.raises(ValueError, match="common_mode"):
        fire_water_demand(**case)


@pytest.mark.parametrize("key,value", [
    ("ring_main", {}), ("ring_main", {"segments": []}), ("ring_main", {"pipes": []}),
    ("pump_systems", [None]),
])
def test_invalid_nested_duty(key, value):
    with pytest.raises(ValueError, match=key):
        fire_water_demand(**{**_pump_case(), key: value})
