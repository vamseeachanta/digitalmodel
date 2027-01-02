"""Floater marine-systems screen: ring main with cross-connections and extra supplies (#7720).

Comparators are written here without the code under test:

* laminar flow, where Hagen-Poiseuille gives a head loss linear in flow,
  h = 128 nu L q / (pi g D^4); the network is then a linear Kirchhoff system
  (continuity at each node, h = c L q in each pipe, fixed head at the supply),
  solved here with numpy;
* a single loop given as pipes agrees with ``ring_main_network``;
* a closed cross-connection gives the same answer as the network without it.

This is a check of the network equations; it is not physical validation.
"""

import datetime
import json
import math

import numpy as np
import pytest

from digitalmodel.process_piping.floater_screen import (
    _LineBasis,
    fire_water_demand,
    ring_main_mesh,
    ring_main_network,
)

G = 9.80665
PIPE = dict(inner_diameter_m=0.3, roughness_m=4.5e-5, density_kg_m3=1025.0,
            kinematic_viscosity_m2_s=1.19e-6)
LAMINAR = dict(inner_diameter_m=0.1, roughness_m=0.0, density_kg_m3=900.0,
               kinematic_viscosity_m2_s=1.0e-3)
BASIS = {"standard": "user basis", "edition": "project", "clause": "rate table"}

# Two loops: ring 0-1-2-3-4-5-0 with a cross-connection 1-4.
TWO_LOOPS = [("0", "1", 40.0), ("1", "2", 60.0), ("2", "3", 50.0), ("3", "4", 70.0),
             ("4", "5", 30.0), ("5", "0", 80.0), ("1", "4", 90.0)]


def _pipes(spec, **kw):
    return [{"from": a, "to": b, "length_m": length, **kw} for a, b, length in spec]


def _laminar_solution(spec, demands, supply, d, nu):
    """Head and flows of a laminar network from the linear Kirchhoff equations."""
    nodes = sorted({n for a, b, _ in spec for n in (a, b)})
    free = [n for n in nodes if n != supply]
    col = {n: i for i, n in enumerate(free)}
    npipe = len(spec)
    size = npipe + len(free)
    a = np.zeros((size, size))
    rhs = np.zeros(size)
    for k, (p, q, length) in enumerate(spec):
        c = 128.0 * nu * length / (math.pi * G * d ** 4)        # s/m2, h = c Q (Q in m3/s)
        a[k, k] = c                                               # c Q - (H_p - H_q) = 0
        if p in col:
            a[k, npipe + col[p]] = -1.0
        if q in col:
            a[k, npipe + col[q]] = 1.0
        # continuity: inflow - outflow = demand
        if q in col:
            a[npipe + col[q], k] += 1.0
        if p in col:
            a[npipe + col[p], k] -= 1.0
    for n, qd in demands.items():
        rhs[npipe + col[n]] = qd / 3600.0
    x = np.linalg.solve(a, rhs)
    flows = x[:npipe] * 3600.0
    heads = {supply: 0.0, **{n: x[npipe + col[n]] for n in free}}
    return flows, heads


def test_two_loop_laminar_network_matches_the_linear_kirchhoff_solution():
    offtakes = {"2": 4.0, "3": 3.0, "5": 2.0}
    r = ring_main_mesh(pipes=_pipes(TWO_LOOPS), offtakes_m3_h=offtakes, supply_node="0",
                       **LAMINAR)
    flows, heads = _laminar_solution(TWO_LOOPS, offtakes, "0", 0.1, 1.0e-3)
    assert [p["flow_m3_h"] for p in r["pipes"]] == pytest.approx(list(flows), rel=1e-6,
                                                                 abs=1e-9)
    assert r["loop_count"] == 2
    assert all(p["regime"] == "laminar" for p in r["pipes"])
    by_node = {n["node"]: n for n in r["nodes"]}
    for node, h in heads.items():
        assert by_node[node]["head_below_supply_m"] == pytest.approx(-h, rel=1e-6, abs=1e-9)
    assert r["governing_node"] == max(offtakes, key=lambda n: -heads[n])
    json.dumps(r, allow_nan=False)


def test_second_supply_with_a_given_flow_matches_the_linear_solution():
    offtakes = {"2": 4.0, "3": 3.0, "5": 2.0}
    r = ring_main_mesh(pipes=_pipes(TWO_LOOPS), offtakes_m3_h=offtakes, supply_node="0",
                       supply_flows_m3_h={"3": 5.0}, **LAMINAR)
    demands = dict(offtakes)
    demands["3"] -= 5.0
    flows, heads = _laminar_solution(TWO_LOOPS, demands, "0", 0.1, 1.0e-3)
    assert [p["flow_m3_h"] for p in r["pipes"]] == pytest.approx(list(flows), rel=1e-6,
                                                                 abs=1e-9)
    by_node = {n["node"]: n for n in r["nodes"]}
    assert by_node["3"]["supply_m3_h"] == 5.0
    assert by_node["0"]["supply_m3_h"] == pytest.approx(4.0, rel=1e-12)
    assert r["reference_supply_m3_h"] == pytest.approx(4.0, rel=1e-12)


def test_single_loop_as_pipes_agrees_with_ring_main_network():
    lengths = [100.0, 60.0, 60.0, 100.0]
    offtakes = {1: 240.0, 3: 180.0}
    z = {0: 0.0, 1: 15.0, 2: 15.0, 3: 20.0}
    ring = ring_main_network(segments=[{"length_m": x} for x in lengths],
                             offtakes_m3_h=offtakes, node_elevations_m=z, **PIPE)
    spec = [(str(i), str((i + 1) % 4), x) for i, x in enumerate(lengths)]
    mesh = ring_main_mesh(pipes=_pipes(spec), supply_node="0",
                          offtakes_m3_h={str(k): v for k, v in offtakes.items()},
                          node_elevations_m={str(k): v for k, v in z.items()}, **PIPE)
    for a, b in zip(ring["segments"], mesh["pipes"]):
        assert b["flow_m3_h"] == pytest.approx(a["flow_m3_h"], rel=1e-6)
    for a, b in zip(ring["nodes"], mesh["nodes"]):
        assert b["head_below_supply_m"] == pytest.approx(a["head_below_supply_m"], rel=1e-6,
                                                         abs=1e-9)
    assert mesh["governing_node"] == str(ring["governing_node"])
    assert mesh["head_loss_m"] == pytest.approx(ring["head_loss_m"], rel=1e-6)


def test_closed_cross_connection_gives_the_network_without_it():
    offtakes = {"2": 200.0, "4": 150.0}
    closed = _pipes(TWO_LOOPS[:-1]) + [
        {"from": "1", "to": "4", "length_m": 90.0, "closed": True}]
    a = ring_main_mesh(pipes=closed, offtakes_m3_h=offtakes, supply_node="0", **PIPE)
    b = ring_main_mesh(pipes=_pipes(TWO_LOOPS[:-1]), offtakes_m3_h=offtakes, supply_node="0",
                       **PIPE)
    assert [p["flow_m3_h"] for p in a["pipes"][:-1]] == pytest.approx(
        [p["flow_m3_h"] for p in b["pipes"]], rel=1e-9)
    assert a["pipes"][-1]["status"] == "closed" and a["pipes"][-1]["flow_m3_h"] == 0.0
    assert a["loop_count"] == 1


def test_four_loop_mesh_withholds_only_the_unresolved_cross_pipe_verdict():
    # Swapping 1 and 2 leaves both pairs of supply pipes and the discharge
    # paths unchanged. The cross pipe has zero physical flow by symmetry.
    rows = [(0, 1, 50, 0.1), (0, 2, 50, 0.1), (2, 3, 5, 0.3), (1, 3, 5, 0.3),
            (0, 2, 250, 0.15), (0, 1, 250, 0.15), (1, 2, 10, 0.075)]
    pipes = [{"from": str(a), "to": str(b), "length_m": length,
              "inner_diameter_m": d, "service": "general_water"} for a, b, length, d in rows]
    mesh = dict(PIPE, pipes=pipes, supply_node="0")
    result = ring_main_mesh(**mesh, offtakes_m3_h={"3": 5})
    cross = result["pipes"][6]
    assert result["loop_count"] == 7 - 4 + 1
    assert result["loop_head_residual_m"] <= 1e-10
    assert cross["head_loss_m"] <= 4 * 1e-10
    assert cross["velocity_check"] == {"status": "not established", "gap": "no flow"}
    assert all(p["velocity_check"]["status"] == "within" for p in result["pipes"][:6])

    # Drawing water at 2 breaks the symmetry. Even a small resolved flow counts.
    flowing = ring_main_mesh(**mesh, offtakes_m3_h={"3": 5, "2": 1})["pipes"][6]
    assert flowing["flow_m3_h"] > 0
    assert flowing["head_loss_m"] > 4 * 1e-10
    assert flowing["velocity_check"]["status"] == "within"


def test_mesh_accepts_numpy_integers_and_refuses_missing_lengths():
    pipes = _pipes([("0", "1", np.int32(50)), ("0", "1", np.int32(50))],
                   fittings={"globe_open": np.int32(1)}, service="general_water")
    mesh = dict(PIPE, pipes=pipes, supply_node=np.int32(0), offtakes_m3_h={1: np.int32(100)})
    result = ring_main_mesh(**mesh)
    for pipe in result["pipes"]:
        assert pipe["flow_m3_h"] == pytest.approx(50)
        assert pipe["minor_loss_k"] == 10
    for pipe in pipes:
        del pipe["length_m"]
    with pytest.raises(ValueError, match="length_m"):
        ring_main_mesh(**mesh)


def test_mesh_rejects_invalid_hydraulic_values_and_speeds():
    basis = _LineBasis.parse({"service": "general_water"}, "pipe")
    with pytest.raises(ValueError, match="stagnant"):
        basis.check(1.0, stagnant=math.nan)
    for bad in (math.nan, math.inf, None, True, np.bool_(True), np.ma.masked,
                np.ma.array(5, mask=True), np.timedelta64(5, "s"), np.datetime64("2026-01-01"),
                datetime.timedelta(seconds=5), datetime.datetime(2026, 1, 1), 5 + 0j, "5m", -1):
        with pytest.raises(ValueError, match="velocity_m_s"):
            basis.check(bad)
        for field, value in (("length_m", bad), ("fittings", {"gate_open": bad})):
            pipes = _pipes([("0", "1", 50)], **{field: value})
            with pytest.raises(ValueError, match=field):
                ring_main_mesh(**PIPE, pipes=pipes, supply_node="0", offtakes_m3_h={1: 10})


def test_node_cut_off_by_closed_valves_is_isolated_and_its_offtake_refused():
    spec = _pipes(TWO_LOOPS)
    for p in spec:
        if "3" in (p["from"], p["to"]):
            p["closed"] = True
    r = ring_main_mesh(pipes=spec, offtakes_m3_h={"2": 100.0}, supply_node="0", **PIPE)
    by_node = {n["node"]: n for n in r["nodes"]}
    assert by_node["3"]["status"] == "isolated"
    assert by_node["3"]["head_below_supply_m"] is None
    with pytest.raises(ValueError, match="isolated"):
        ring_main_mesh(pipes=spec, offtakes_m3_h={"3": 100.0}, supply_node="0", **PIPE)


def test_per_pipe_diameter_overrides_the_network_diameter():
    spec = _pipes(TWO_LOOPS)
    spec[-1]["inner_diameter_m"] = 0.15
    r = ring_main_mesh(pipes=spec, offtakes_m3_h={"3": 300.0}, supply_node="0", **PIPE)
    v = r["pipes"][-1]["velocity_m_s"]
    q = abs(r["pipes"][-1]["flow_m3_h"]) / 3600.0
    assert v == pytest.approx(q / (math.pi * 0.15 ** 2 / 4), rel=1e-12)


def test_fire_water_demand_uses_the_mesh_for_pump_pressure():
    zones = [{"name": "a", "area_m2": 400.0, "application_rate_lpm_m2": 10.0},
             {"name": "b", "area_m2": 150.0, "application_rate_lpm_m2": 20.0}]
    network = dict(PIPE, pipes=_pipes(TWO_LOOPS), supply_node="0",
                   offtakes_m3_h={"2": 240.0, "4": 180.0},
                   node_elevations_m={"2": 15.0, "4": 20.0})
    r = fire_water_demand(deluge_zones=zones, rate_basis=BASIS, ring_main=network,
                          remote_pressure_required_kpa=700.0)
    ring = r["ring_main"]
    assert ring["tool"] == "ring_main_mesh"
    worst = max(n["head_below_supply_m"] for n in ring["nodes"] if n["offtake_m3_h"] > 0)
    p = 700.0 + 1025.0 * G * worst / 1000
    assert r["pump_discharge_pressure_kpa"] == pytest.approx(p, rel=1e-9)


@pytest.mark.parametrize("bad, match", [
    ({"pipes": []}, "pipes"),
    ({"supply_node": "9"}, "supply_node"),
    ({"offtakes_m3_h": {"0": 10.0}}, "supply node"),
    ({"offtakes_m3_h": {"9": 10.0}}, "node '9'"),
    ({"offtakes_m3_h": {"2": -5.0}}, "offtakes_m3_h"),
    ({"pipes": [{"from": "0", "to": "1", "length_m": 10.0, "colour": "red"}]}, "unknown"),
    ({"pipes": [{"from": "0", "to": "0", "length_m": 10.0}]}, "starts and ends"),
    ({"supply_flows_m3_h": {"2": 50.0}}, "exceed"),
])
def test_bad_mesh_inputs_are_refused(bad, match):
    kw = dict(PIPE, pipes=_pipes(TWO_LOOPS), offtakes_m3_h={"2": 10.0}, supply_node="0")
    kw.update(bad)
    with pytest.raises(ValueError, match=match):
        ring_main_mesh(**kw)


def test_pump_redundancy_with_an_assisting_supply_is_refused():
    # The head found with a second supply running is not the duty each pump
    # system must meet on its own, so the redundancy check is refused.
    zones = [{"name": "a", "area_m2": 600.0, "application_rate_lpm_m2": 10.0}]
    network = dict(PIPE, pipes=_pipes(TWO_LOOPS), supply_node="0",
                   offtakes_m3_h={"2": 200.0, "4": 160.0}, supply_flows_m3_h={"3": 100.0})
    redundancy = {"required_independent_systems": 2, "capacity_fraction": 1.0,
                  "standard": "user basis", "edition": "project", "clause": "pumps"}
    pumps = [{"name": "p1", "flow_m3_h": 400.0, "head_m": 120.0,
              "common_mode": {"power": "A"}},
             {"name": "p2", "flow_m3_h": 400.0, "head_m": 120.0, "common_mode": {"power": "A"}}]
    with pytest.raises(ValueError, match="supply_flows_m3_h"):
        fire_water_demand(deluge_zones=zones, rate_basis=BASIS, ring_main=network,
                          remote_pressure_required_kpa=700.0, pump_systems=pumps,
                          redundancy=redundancy)


def test_duplicate_elevation_cannot_reduce_pump_head():
    mesh = dict(PIPE, pipes=_pipes([(0, 1, 50)]), supply_node=0, offtakes_m3_h={1: 360})
    result = ring_main_mesh(**mesh, node_elevations_m={0: 10, 1: 30})
    head = 700000 / (1025 * G) + result["head_loss_m"] + result["elevation_change_m"]
    assert head == pytest.approx(89.9032, abs=0.0001)
    with pytest.raises(ValueError, match="duplicate.*node_elevations_m"):
        ring_main_mesh(**mesh, node_elevations_m={0: 10, "0": 10, 1: 30})


def test_parallel_loops_with_small_direct_pipe_converge():
    pipes = _pipes([(0, 1, 50), (0, 2, 50), (2, 1, 50), (0, 3, 50), (3, 1, 50)])
    pipes[0]["inner_diameter_m"] = 0.065
    result = ring_main_mesh(**PIPE, pipes=pipes, supply_node=0, offtakes_m3_h={1: 360})
    # Colebrook losses equal on the direct pipe and each 100 m path.
    assert [p["flow_m3_h"] for p in result["pipes"]] == pytest.approx(
        [4.340970] + [177.829515] * 4, abs=1e-6)
    assert result["head_loss_m"] == pytest.approx(0.141804, abs=1e-6)
    assert result["loop_head_residual_m"] <= 1e-10
