"""Floater marine-systems screen: ring main with several offtakes and closed valves (#7720).

Comparators are written here without the code under test:

* laminar flow, where Hagen-Poiseuille gives h = 128 nu L q / (pi g D^4), a
  head loss linear in q, so the loop equation sum L_i (Q0 - S_i) = 0 has the
  closed-form circulating flow Q0 = sum L_i S_i / sum L_i;
* symmetry: a mirror-symmetric ring with mirror-symmetric offtakes carries
  half the total demand in each direction from the supply;
* a closed sectioning valve turns the ring into two branches whose flows
  follow from continuity alone, with head losses from line_pressure_drop;
* the one-offtake case agrees with the existing two-path split.
"""

import json
import math

import pytest

from digitalmodel.process_piping.floater_screen import (
    fire_water_demand,
    line_pressure_drop,
    ring_main_mesh,
    ring_main_network,
)

G = 9.80665
PIPE = dict(inner_diameter_m=0.3, roughness_m=4.5e-5, density_kg_m3=1025.0,
            kinematic_viscosity_m2_s=1.19e-6)
BASIS = {"standard": "user basis", "edition": "project", "clause": "rate table"}


def _seg(length, **kw):
    return {"length_m": length, **kw}


def test_laminar_loop_matches_hagen_poiseuille_closed_form():
    # Viscous fluid and small flows keep Re < 2300 in every segment.
    pipe = dict(inner_diameter_m=0.1, roughness_m=0.0, density_kg_m3=900.0,
                kinematic_viscosity_m2_s=1.0e-3)
    lengths = [50.0, 80.0, 40.0, 120.0]          # segment i joins node i to i+1
    offtakes = {1: 3.0, 2: 5.0, 3: 2.0}          # m3/h at nodes 1..3; node 0 is supply
    r = ring_main_network(segments=[_seg(x) for x in lengths], offtakes_m3_h=offtakes, **pipe)
    # S_i = flow already taken off before segment i, going clockwise.
    s = [0.0, 3.0, 8.0, 10.0]
    q0 = sum(L * si for L, si in zip(lengths, s)) / sum(lengths)
    flows = [seg["flow_m3_h"] for seg in r["segments"]]
    assert flows == pytest.approx([q0 - si for si in s], rel=1e-9, abs=1e-12)
    assert all(seg["regime"] == "laminar" for seg in r["segments"])
    # Head loss of a laminar segment, written here from Hagen-Poiseuille.
    d, nu = 0.1, 1.0e-3
    for seg, L, q in zip(r["segments"], lengths, flows):
        h = 128 * nu * L * (abs(q) / 3600) / (math.pi * G * d**4)
        assert seg["head_loss_m"] == pytest.approx(h, rel=1e-9, abs=1e-15)
    json.dumps(r, allow_nan=False)


def test_mirror_symmetric_ring_splits_half_each_way():
    segs = [_seg(100.0), _seg(60.0), _seg(60.0), _seg(100.0)]
    r = ring_main_network(segments=segs, offtakes_m3_h={1: 150.0, 2: 200.0, 3: 150.0},
                          **PIPE)
    flows = [seg["flow_m3_h"] for seg in r["segments"]]
    assert flows[0] == pytest.approx(250.0, rel=1e-9)
    assert flows[3] == pytest.approx(-250.0, rel=1e-9)
    assert r["loop_head_residual_m"] == pytest.approx(0.0, abs=1e-9)
    assert r["governing_node"] == 2


def test_continuity_and_loop_energy_hold_with_minor_losses_and_rises():
    segs = [_seg(90.0, minor_loss_k=2.5), _seg(140.0), _seg(70.0, minor_loss_k=6.0),
            _seg(200.0), _seg(55.0)]
    offtakes = {1: 80.0, 2: 220.0, 4: 140.0}
    elev = {0: 0.0, 1: 4.0, 2: 12.0, 3: 12.0, 4: 6.0}
    r = ring_main_network(segments=segs, offtakes_m3_h=offtakes, node_elevations_m=elev,
                          **PIPE)
    flows = [seg["flow_m3_h"] for seg in r["segments"]]
    n = len(segs)
    for node in range(1, n):
        assert flows[node - 1] - flows[node] == pytest.approx(offtakes.get(node, 0.0),
                                                             abs=1e-9)
    assert flows[0] - flows[-1] == pytest.approx(sum(offtakes.values()), rel=1e-12)
    signed = []
    for seg, q in zip(segs, flows):
        h = line_pressure_drop(flow_m3_h=abs(q), length_m=seg["length_m"],
                               minor_loss_k=seg.get("minor_loss_k", 0.0), **PIPE)["head_loss_m"]
        signed.append(math.copysign(h, q))
    assert sum(signed) == pytest.approx(0.0, abs=1e-8)
    # Pressure-head drop from the supply to each node, loss plus rise, along clockwise path.
    drop = 0.0
    for node in range(1, n):
        drop += signed[node - 1]
        assert r["nodes"][node]["head_below_supply_m"] == pytest.approx(
            drop + elev[node] - elev[0], abs=1e-8)


def test_one_closed_valve_gives_branch_flows_by_continuity():
    segs = [_seg(100.0), _seg(80.0), _seg(80.0, closed=True), _seg(100.0)]
    r = ring_main_network(segments=segs, offtakes_m3_h={1: 100.0, 2: 150.0, 3: 120.0},
                          **PIPE)
    flows = [seg["flow_m3_h"] for seg in r["segments"]]
    assert flows == pytest.approx([250.0, 150.0, 0.0, -120.0], abs=1e-9)
    assert r["segments"][2]["status"] == "closed"
    h01 = line_pressure_drop(flow_m3_h=250.0, length_m=100.0, **PIPE)["head_loss_m"]
    h12 = line_pressure_drop(flow_m3_h=150.0, length_m=80.0, **PIPE)["head_loss_m"]
    h30 = line_pressure_drop(flow_m3_h=120.0, length_m=100.0, **PIPE)["head_loss_m"]
    assert r["nodes"][2]["head_below_supply_m"] == pytest.approx(h01 + h12, rel=1e-9)
    assert r["nodes"][3]["head_below_supply_m"] == pytest.approx(h30, rel=1e-9)
    assert r["governing_node"] == 2


def test_offtake_isolated_by_two_closed_valves_is_refused_naming_the_node():
    segs = [_seg(100.0, closed=True), _seg(80.0), _seg(80.0, closed=True), _seg(100.0)]
    with pytest.raises(ValueError, match="node 2"):
        ring_main_network(segments=segs, offtakes_m3_h={2: 100.0, 3: 50.0}, **PIPE)


def test_isolated_node_without_demand_is_reported_not_supplied():
    segs = [_seg(100.0), _seg(80.0, closed=True), _seg(80.0, closed=True), _seg(100.0)]
    r = ring_main_network(segments=segs, offtakes_m3_h={1: 100.0, 3: 50.0}, **PIPE)
    assert r["nodes"][2]["status"] == "isolated"
    assert r["nodes"][2]["head_below_supply_m"] is None
    json.dumps(r, allow_nan=False)


def test_one_offtake_agrees_with_the_two_path_split():
    ring = dict(PIPE, path_a_length_m=120.0, path_b_length_m=360.0)
    zones = [{"name": "z", "area_m2": 400.0, "application_rate_lpm_m2": 10.0}]
    old = fire_water_demand(deluge_zones=zones, rate_basis=BASIS, ring_main=ring)["ring_main"]
    r = ring_main_network(segments=[_seg(120.0), _seg(360.0)], offtakes_m3_h={1: 240.0},
                          **PIPE)
    assert r["segments"][0]["flow_m3_h"] == pytest.approx(old["path_a_flow_m3_h"], rel=1e-8)
    assert r["nodes"][1]["head_below_supply_m"] == pytest.approx(old["head_loss_m"], rel=1e-8)


def test_fire_water_demand_uses_the_network_for_pump_pressure():
    zones = [{"name": "a", "area_m2": 400.0, "application_rate_lpm_m2": 10.0},
             {"name": "b", "area_m2": 150.0, "application_rate_lpm_m2": 20.0}]
    network = dict(PIPE, segments=[_seg(100.0), _seg(60.0), _seg(60.0), _seg(100.0)],
                   offtakes_m3_h={1: 240.0, 3: 180.0},
                   node_elevations_m={0: 0.0, 1: 15.0, 2: 15.0, 3: 20.0})
    r = fire_water_demand(deluge_zones=zones, rate_basis=BASIS, ring_main=network,
                          remote_pressure_required_kpa=700.0)
    ring = r["ring_main"]
    assert ring["tool"] == "ring_main_network"
    worst = max(ring["nodes"][k]["head_below_supply_m"] for k in (1, 3))
    p = 700.0 + 1025.0 * G * worst / 1000
    assert r["pump_discharge_pressure_kpa"] == pytest.approx(p, rel=1e-9)
    assert r["pump_head_m"] == pytest.approx(p * 1000 / (1025.0 * G), rel=1e-9)


def test_network_offtakes_must_sum_to_the_demand():
    zones = [{"name": "a", "area_m2": 400.0, "application_rate_lpm_m2": 10.0}]
    network = dict(PIPE, segments=[_seg(100.0), _seg(100.0)], offtakes_m3_h={1: 200.0})
    with pytest.raises(ValueError, match="demand"):
        fire_water_demand(deluge_zones=zones, rate_basis=BASIS, ring_main=network)


@pytest.mark.parametrize("bad, match", [
    ({"segments": [_seg(100.0)]}, "at least two"),
    ({"offtakes_m3_h": {0: 10.0}}, "supply node 0"),
    ({"offtakes_m3_h": {9: 10.0}}, "node 9"),
    ({"offtakes_m3_h": {1: -5.0}}, "offtakes_m3_h"),
    ({"segments": [_seg(100.0), _seg("80")]}, "length_m"),
    ({"segments": [_seg(100.0), _seg(80.0, closed="yes")]}, "closed"),
])
def test_bad_network_inputs_are_refused(bad, match):
    kw = dict(PIPE, segments=[_seg(100.0), _seg(80.0)], offtakes_m3_h={1: 10.0})
    kw.update(bad)
    with pytest.raises(ValueError, match=match):
        ring_main_network(**kw)


@pytest.mark.parametrize("mesh", [False, True])
def test_return_leg_uses_speed_and_fitting_head_even_when_flow_is_negative(mesh):
    # Force all flow back through the last leg. 0.3 m bore, 4 m/s, K = 10.
    q = 324 * math.pi
    first = dict(length_m=120, closed=True, service="general_water")
    last = dict(length_m=120, fittings={"globe_open": 1}, service="general_water")
    if mesh:
        pipes = [{"from": "0", "to": "1", **first}, {"from": "1", "to": "0", **last}]
        r = ring_main_mesh(**PIPE, pipes=pipes, supply_node="0", offtakes_m3_h={"1": q})
        rows = r["pipes"]
    else:
        r = ring_main_network(**PIPE, segments=[first, last], offtakes_m3_h={1: q})
        rows = r["segments"]
    assert rows[0]["velocity_check"]["status"] == "not established"
    assert rows[1]["flow_m3_h"] == pytest.approx(-q)
    assert rows[1]["velocity_check"]["status"] == "exceeds"
    assert rows[1]["velocity_check"]["margin_m_s"] == pytest.approx(-0.952)
    assert any("exceeds" in w for w in r["warnings"])
    bare = line_pressure_drop(**PIPE, flow_m3_h=q, length_m=120)
    assert r["head_loss_m"] == pytest.approx(bare["friction_head_m"] + 10 * 4**2 / (2 * 9.80665))


def test_simple_ring_fittings_and_explicit_velocity_limit():
    ring = dict(PIPE, path_a_length_m=120, path_b_length_m=120, velocity_limit_m_s=1,
                fittings_a={"globe_open": 1}, fittings_b={"angle_open": 2})
    r = fire_water_demand(ring_main=ring, rate_basis=BASIS, deluge_zones=[
        {"area_m2": 1000, "application_rate_lpm_m2": 10}])
    # Assumed 600 m3/h split equally by equal K and length.
    split = r["ring_main"]
    assert split["path_a_flow_m3_h"] == pytest.approx(300)
    assert split["path_b_velocity_check"]["status"] == "exceeds"
    assert split["path_a_velocity_check"]["status"] == "exceeds"
    assert any("exceeds" in w for w in r["warnings"])
    v = 300 / 3600 / (math.pi * 0.3**2 / 4)
    bare = line_pressure_drop(**PIPE, flow_m3_h=300, length_m=120)
    assert split["head_loss_m"] == pytest.approx(bare["friction_head_m"] + 10 * v**2 / (2 * 9.80665))


@pytest.mark.parametrize("bad", [
    {"fittings": {"gate_open": 1}, "minor_loss_k": 0},
    {"service": "general_water", "velocity_limit_m_s": 10},
    {"service": "fire_water"}, {"fittings": {"gate_open": False}},
    *[{"velocity_limit_m_s": v} for v in (math.nan, math.inf, None, False, "3", -1, 0)],
])
def test_invalid_screen_refused_even_on_closed_leg(bad):
    with pytest.raises(ValueError, match="fittings|service|velocity_limit"):
        ring_main_network(**PIPE, segments=[_seg(20, closed=True, **bad), _seg(20)],
                          offtakes_m3_h={1: 10})


def test_balanced_dead_leg_does_not_claim_a_velocity_pass():
    # Reflection about the supply bisects the opposite segment at zero flow.
    seg = _seg(20, service="general_water")
    ring = ring_main_network(**PIPE, segments=[seg] * 3, offtakes_m3_h={1: 50, 2: 50})
    middle = ring["segments"][1]
    assert middle["flow_m3_h"] == 0
    assert middle["velocity_check"]["status"] == "not established"
    assert middle["velocity_check"]["gap"] == "no flow"


def test_missing_limit_is_not_a_velocity_pass():
    ring = ring_main_network(**PIPE, segments=[_seg(20), _seg(20)], offtakes_m3_h={1: 50})
    assert all(s["velocity_check"]["status"] == "not established" for s in ring["segments"])


@pytest.mark.parametrize("reverse", [False, True])
def test_loop_refuses_friction_jump_in_either_direction(reverse):
    # At Re 2300 the 100 m loss jumps from 7.505 to 12.851 m across
    # the other path's 10.380 m. No circulation balances these losses.
    lengths, takes = [100, 50, 150], [80, 40]
    if reverse:
        lengths.reverse()
        takes.reverse()
    with pytest.raises(ValueError, match="head balance"):
        ring_main_network(segments=[_seg(x) for x in lengths],
                          offtakes_m3_h=dict(enumerate(takes, 1)), inner_diameter_m=0.1,
                          roughness_m=45e-6, kinematic_viscosity_m2_s=1e-4, density_kg_m3=900)


@pytest.mark.parametrize("levels", [{"1": 20, "01": 0}, {"01": 0, "1": 20}])
def test_conflicting_elevations_cannot_remove_twenty_metres_of_head(levels):
    with pytest.raises(ValueError, match="node_elevations_m"):
        ring_main_network(segments=[_seg(100), _seg(100)], offtakes_m3_h={1: 240},
                          node_elevations_m=levels, **PIPE)


@pytest.mark.parametrize("levels", ["10", []])
def test_node_elevations_require_mapping(levels):
    with pytest.raises(ValueError, match="node_elevations_m"):
        ring_main_network(segments=[_seg(100), _seg(100)], offtakes_m3_h={1: 60},
                          node_elevations_m=levels, **PIPE)


def test_solver_residual_on_symmetric_legs_is_not_a_velocity_pass():
    # Reflection symmetry puts zero flow in the opposite ring segment and the
    # mesh cross-connection. The solvers leave 2.7e-13 and -7.9e-8 m3/h there.
    pipe = dict(inner_diameter_m=0.3, roughness_m=4.5e-5, density_kg_m3=1025,
                kinematic_viscosity_m2_s=1.19e-6)
    seg = dict(length_m=20, service="general_water")
    ring = ring_main_network(**pipe, segments=[seg] * 5,
                             offtakes_m3_h={1: 25.2, 2: 12.6, 3: 12.6, 4: 25.2})
    edges = [(0, 1), (1, 2), (2, 3), (3, 0), (1, 3)]
    mesh = ring_main_mesh(**pipe, supply_node="0", offtakes_m3_h={"2": 600},
                          pipes=[{"from": str(a), "to": str(b), **seg} for a, b in edges])
    for row, total in ((ring["segments"][2], 75.6), (mesh["pipes"][4], 600)):
        assert abs(row["flow_m3_h"]) <= 1e-6 * total
        assert row["velocity_check"] == {"status": "not established", "gap": "no flow"}
    # Legs that carry the flow keep their verdict.
    assert ring["segments"][0]["velocity_check"]["status"] == "within"
    assert mesh["pipes"][0]["velocity_check"]["status"] == "within"


def test_cross_connection_with_real_flow_keeps_its_velocity_verdict():
    # Unequal offtakes at nodes 1 and 3 drive flow through the 1-3 cross pipe.
    seg = dict(length_m=20, service="general_water")
    edges = [(0, 1), (1, 2), (2, 3), (3, 0), (1, 3)]
    mesh = ring_main_mesh(**PIPE, supply_node="0", offtakes_m3_h={"2": 300, "3": 300},
                          pipes=[{"from": str(a), "to": str(b), **seg} for a, b in edges])
    cross = mesh["pipes"][4]
    assert abs(cross["flow_m3_h"]) > 1
    assert cross["velocity_check"]["status"] == "within"


def test_two_path_split_warns_of_transitional_flow_in_a_balanced_path():
    # 10 m2 at 8.5 L/min/m2 = 85 L/min = 5.1 m3/h, split equally over two 120 m paths.
    # Each path: v = 2.55 / 3600 / (pi 0.3^2 / 4) = 0.010021 m/s, Re = v D / nu = 3006.
    ring = dict(PIPE, kinematic_viscosity_m2_s=1.0e-6, path_a_length_m=120.0,
                path_b_length_m=120.0)
    zones = [{"name": "z", "area_m2": 10.0, "application_rate_lpm_m2": 8.5}]
    r = fire_water_demand(deluge_zones=zones, rate_basis=BASIS, ring_main=ring,
                          remote_pressure_required_kpa=700.0)
    v = 2.55 / 3600 / (math.pi * 0.3**2 / 4)
    assert 2300 <= v * 0.3 / 1.0e-6 < 4000
    assert r["ring_main"]["path_a_flow_m3_h"] == pytest.approx(2.55, rel=1e-9)
    transitional = [w for w in r["warnings"] if "transitional" in w]
    assert transitional == ["path a: transitional flow, turbulent correlation used",
                            "path b: transitional flow, turbulent correlation used"]


def test_two_path_split_gives_no_transitional_warning_in_turbulent_paths():
    ring = dict(PIPE, path_a_length_m=120.0, path_b_length_m=360.0)
    zones = [{"name": "z", "area_m2": 400.0, "application_rate_lpm_m2": 10.0}]
    r = fire_water_demand(deluge_zones=zones, rate_basis=BASIS, ring_main=ring)
    assert not any("transitional" in w for w in r["warnings"])
