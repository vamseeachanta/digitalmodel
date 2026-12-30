"""Floater marine-systems screen: supply nodes at a fixed head or on a pump curve (#7720).

Comparators are written here without the code under test:

* laminar flow, where Hagen-Poiseuille gives h = 128 nu L q / (pi g D^4), so the
  network with two fixed heads is a linear Kirchhoff system solved with numpy;
* a turbulent round trip: the head a stated-flow supply produces, given back
  as a fixed head, returns the stated flow;
* for a pump curve, the laminar supply of a fixed-head node is linear in its
  head (two Kirchhoff solves give the line), so a straight curve meets it at
  one point found by hand algebra; and the stated-flow head put on a curve
  through that point returns the stated flow. The curves are made-up inputs,
  not vendor data.

This is a check of the network equations; it is not physical validation.
"""

import math

import numpy as np
import pytest

from digitalmodel.process_piping.floater_screen import fire_water_demand, ring_main_mesh

G = 9.80665
PIPE = dict(inner_diameter_m=0.3, roughness_m=4.5e-5, density_kg_m3=1025.0,
            kinematic_viscosity_m2_s=1.19e-6)
LAMINAR = dict(inner_diameter_m=0.1, roughness_m=0.0, density_kg_m3=900.0,
               kinematic_viscosity_m2_s=1.0e-3)
TWO_LOOPS = [("0", "1", 40.0), ("1", "2", 60.0), ("2", "3", 50.0), ("3", "4", 70.0),
             ("4", "5", 30.0), ("5", "0", 80.0), ("1", "4", 90.0)]


def _pipes(spec, **kw):
    return [{"from": a, "to": b, "length_m": length, **kw} for a, b, length in spec]


def test_fixed_head_aliases_are_not_additive():
    with pytest.raises(ValueError, match="supply_heads_m.*duplicate"):
        ring_main_mesh(pipes=_pipes(TWO_LOOPS), supply_node="0", offtakes_m3_h={"2": 200, "4": 160},
                       supply_heads_m={3: 0.05, "3": 0.05}, **PIPE)


def test_equal_heads_split_symmetric_ring_demand():
    pipes = _pipes([("0", "1", 50), ("1", "2", 50), ("2", "0", 50)])
    result = ring_main_mesh(pipes=pipes, supply_node="0", offtakes_m3_h={"1": 4},
                            supply_heads_m={"2": 0}, **PIPE)
    # Identical paths from equal heads split the demand and the tie carries no flow.
    assert [p["flow_m3_h"] for p in result["pipes"]] == pytest.approx([2, -2, 0], abs=1e-8)
    assert result["fixed_head_residual_m"] <= 1e-9


def test_local_supplies_balance_at_zero_pipe_flow():
    result = ring_main_mesh(pipes=_pipes([("0", "1", 50), ("1", "2", 50)]), supply_node="0",
                            offtakes_m3_h={"1": 10, "2": 10}, supply_heads_m={"1": 0, "2": 0}, **PIPE)
    assert [p["flow_m3_h"] for p in result["pipes"]] == pytest.approx([0, 0], abs=1e-6)
    assert [n["supply_m3_h"] for n in result["nodes"]] == pytest.approx([0, 10, 10], abs=1e-6)


def _laminar_fixed_heads(spec, offtakes, fixed, d, nu):
    """Flows and fixed-head supplies of a laminar network with known heads at ``fixed``."""
    nodes = sorted({n for a, b, _ in spec for n in (a, b)})
    free = [n for n in nodes if n not in fixed]
    col = {n: i for i, n in enumerate(free)}
    npipe = len(spec)
    a = np.zeros((npipe + len(free),) * 2)
    rhs = np.zeros(npipe + len(free))
    for k, (p, q, length) in enumerate(spec):
        c = 128.0 * nu * length / (math.pi * G * d ** 4)   # h = c Q, Q in m3/s
        a[k, k] = c                                          # c Q - H_p + H_q = 0
        for node, sign in ((p, -1.0), (q, 1.0)):
            if node in col:
                a[k, npipe + col[node]] = sign
            else:
                rhs[k] -= sign * fixed[node]
        if q in col:
            a[npipe + col[q], k] += 1.0
        if p in col:
            a[npipe + col[p], k] -= 1.0
    for n, qd in offtakes.items():
        rhs[npipe + col[n]] = qd / 3600.0
    x = np.linalg.solve(a, rhs)
    flows = x[:npipe] * 3600.0
    supply = {}
    for n in fixed:   # supply = offtake + outflow into pipes - inflow from pipes
        out = sum(f for f, (p, _, _) in zip(flows, spec) if p == n)
        inn = sum(f for f, (_, q, _) in zip(flows, spec) if q == n)
        supply[n] = offtakes.get(n, 0.0) + out - inn
    return flows, supply


def test_fixed_head_supply_matches_the_laminar_kirchhoff_solution():
    offtakes = {"2": 4.0, "4": 3.0, "5": 2.0}
    r = ring_main_mesh(pipes=_pipes(TWO_LOOPS), offtakes_m3_h=offtakes, supply_node="0",
                       supply_heads_m={"3": -0.01}, **LAMINAR)
    flows, supply = _laminar_fixed_heads(TWO_LOOPS, offtakes, {"0": 0.0, "3": -0.01},
                                         0.1, 1.0e-3)
    assert [p["flow_m3_h"] for p in r["pipes"]] == pytest.approx(list(flows), rel=1e-6,
                                                                 abs=1e-9)
    by_node = {n["node"]: n for n in r["nodes"]}
    assert by_node["3"]["supply_m3_h"] == pytest.approx(supply["3"], rel=1e-6)
    assert by_node["3"]["status"] == "fixed head"
    assert r["reference_supply_m3_h"] == pytest.approx(supply["0"], rel=1e-6)
    assert r["fixed_head_residual_m"] <= 1e-8
    assert "supply nodes at a fixed head or on a pump curve" not in r["not_established"]


def test_stated_flow_head_given_back_as_a_fixed_head_returns_the_flow():
    offtakes = {"2": 200.0, "4": 160.0}
    stated = ring_main_mesh(pipes=_pipes(TWO_LOOPS), offtakes_m3_h=offtakes, supply_node="0",
                            supply_flows_m3_h={"3": 100.0}, **PIPE)
    node3 = {n["node"]: n for n in stated["nodes"]}["3"]
    head = -node3["head_below_supply_m"]          # piezometric head relative to node 0, flat
    fixed = ring_main_mesh(pipes=_pipes(TWO_LOOPS), offtakes_m3_h=offtakes, supply_node="0",
                           supply_heads_m={"3": head}, **PIPE)
    assert {n["node"]: n for n in fixed["nodes"]}["3"]["supply_m3_h"] == pytest.approx(
        100.0, rel=1e-6)
    assert [p["flow_m3_h"] for p in fixed["pipes"]] == pytest.approx(
        [p["flow_m3_h"] for p in stated["pipes"]], rel=1e-6, abs=1e-6)


def test_fixed_head_node_that_takes_flow_is_reported():
    # Node 3 held 50 m below the reference supply: water runs from node 0 into it.
    r = ring_main_mesh(pipes=_pipes(TWO_LOOPS), offtakes_m3_h={"2": 4.0}, supply_node="0",
                       supply_heads_m={"3": -50.0}, **LAMINAR)
    _, supply = _laminar_fixed_heads(TWO_LOOPS, {"2": 4.0}, {"0": 0.0, "3": -50.0}, 0.1, 1.0e-3)
    node3 = {n["node"]: n for n in r["nodes"]}["3"]
    assert supply["3"] < 0
    assert node3["supply_m3_h"] == pytest.approx(supply["3"], rel=1e-6)
    assert any("node '3'" in w and "takes" in w for w in r["warnings"])


@pytest.mark.parametrize("extra, match", [
    ({"supply_heads_m": {"0": 1.0}}, "reference supply"),
    ({"supply_heads_m": {"3": 1.0}, "supply_flows_m3_h": {"3": 1.0}}, "both"),
    ({"supply_heads_m": {"9": 1.0}}, "no pipe connects"),
    ({"supply_heads_m": {"3": float("nan")}}, "supply_heads_m"),
])
def test_bad_fixed_head_inputs_are_refused(extra, match):
    with pytest.raises(ValueError, match=match):
        ring_main_mesh(pipes=_pipes(TWO_LOOPS), offtakes_m3_h={"2": 4.0}, supply_node="0",
                       **extra, **LAMINAR)


def test_isolated_fixed_head_node_is_refused():
    pipes = _pipes(TWO_LOOPS)
    for p in pipes:
        if {p["from"], p["to"]} & {"3"}:
            p["closed"] = True
    with pytest.raises(ValueError, match="isolated"):
        ring_main_mesh(pipes=pipes, offtakes_m3_h={"2": 4.0}, supply_node="0",
                       supply_heads_m={"3": 1.0}, **LAMINAR)


def test_pump_check_with_a_fixed_head_supply_is_refused():
    zones = [{"name": "a", "area_m2": 600.0, "application_rate_lpm_m2": 10.0}]
    network = dict(PIPE, pipes=_pipes(TWO_LOOPS), supply_node="0",
                   offtakes_m3_h={"2": 200.0, "4": 160.0}, supply_heads_m={"3": -5.0})
    redundancy = {"required_independent_systems": 2, "capacity_fraction": 1.0,
                  "standard": "user basis", "edition": "project", "clause": "pumps"}
    pumps = [{"name": "p1", "flow_m3_h": 400.0, "head_m": 120.0,
              "common_mode": {"power": "A"}},
             {"name": "p2", "flow_m3_h": 400.0, "head_m": 120.0, "common_mode": {"power": "A"}}]
    with pytest.raises(ValueError, match="supply_heads_m"):
        fire_water_demand(deluge_zones=zones,
                          rate_basis={"standard": "user basis", "edition": "project",
                                      "clause": "rate table"},
                          ring_main=network, remote_pressure_required_kpa=700.0,
                          pump_systems=pumps, redundancy=redundancy)


def _colebrook_head_loss(q_m3_h, length, d, eps, nu):
    """Darcy-Weisbach head loss (m) with Colebrook-White, signed with the flow."""
    q = q_m3_h / 3600.0
    v = abs(q) / (math.pi * d ** 2 / 4.0)
    re = v * d / nu
    f = 0.02
    for _ in range(200):
        f = (-2.0 * math.log10(eps / (3.7 * d) + 2.51 / (re * math.sqrt(f)))) ** -2
    return math.copysign(f * length / d * v ** 2 / (2.0 * G), q)


def test_fixed_head_far_from_the_laminar_start_converges():
    # Review case of #8400 (r5060192439): the undamped Newton step overshot from the
    # laminar start and the inner Hardy Cross balance failed after 500 sweeps.
    r = ring_main_mesh(pipes=_pipes(TWO_LOOPS), offtakes_m3_h={"2": 1.0}, supply_node="0",
                       supply_heads_m={"3": 50.0}, **PIPE)
    assert r["fixed_head_residual_m"] <= 1e-9
    flows = [p["flow_m3_h"] for p in r["pipes"]]
    # Independent comparator: Colebrook head losses along 0-1-2-3 sum to the 50 m set
    # at node 3 (node 3 above the reference supply, so the losses run 3 -> 0).
    path = sum(_colebrook_head_loss(q, length, 0.3, 4.5e-5, 1.19e-6)
               for q, (_, _, length) in zip(flows[:3], TWO_LOOPS[:3]))
    assert -path == pytest.approx(50.0, rel=1e-6)
    # Continuity at every node from the reported pipe flows.
    by_node = {n["node"]: n for n in r["nodes"]}
    for node, row in by_node.items():
        out = sum(q for q, (a, _, _) in zip(flows, TWO_LOOPS) if a == node)
        inn = sum(q for q, (_, b, _) in zip(flows, TWO_LOOPS) if b == node)
        supplied = row["supply_m3_h"]
        assert supplied - row["offtake_m3_h"] == pytest.approx(out - inn, abs=1e-6)
    assert by_node["3"]["supply_m3_h"] > 0
    assert r["reference_supply_m3_h"] < 0


def _curve(*points):
    return [{"flow_m3_h": q, "head_m": h} for q, h in points]


def test_straight_pump_curve_matches_the_laminar_kirchhoff_solution():
    offtakes = {"2": 4.0, "4": 3.0, "5": 2.0}
    _, low = _laminar_fixed_heads(TWO_LOOPS, offtakes, {"0": 0.0, "3": -0.01}, 0.1, 1.0e-3)
    _, high = _laminar_fixed_heads(TWO_LOOPS, offtakes, {"0": 0.0, "3": 0.01}, 0.1, 1.0e-3)
    slope = (high["3"] - low["3"]) / 0.02          # supply S(h) = a + b h, m3/h per m
    a = (high["3"] + low["3"]) / 2.0
    h0, s = 0.02, 0.002                            # curve H = h0 - s Q, Q in m3/h
    q = (a + slope * h0) / (1.0 + slope * s)
    head = h0 - s * q
    assert 0.0 < q < 20.0
    flows, supply = _laminar_fixed_heads(TWO_LOOPS, offtakes, {"0": 0.0, "3": head}, 0.1,
                                         1.0e-3)
    r = ring_main_mesh(pipes=_pipes(TWO_LOOPS), offtakes_m3_h=offtakes, supply_node="0",
                       supply_pump_curves={"3": _curve((0.0, h0), (20.0, h0 - 20.0 * s))},
                       **LAMINAR)
    node3 = {n["node"]: n for n in r["nodes"]}["3"]
    assert node3["status"] == "pump curve"
    assert node3["supply_m3_h"] == pytest.approx(q, rel=1e-6)
    assert [p["flow_m3_h"] for p in r["pipes"]] == pytest.approx(list(flows), rel=1e-6,
                                                                 abs=1e-9)
    assert r["reference_supply_m3_h"] == pytest.approx(supply["0"], rel=1e-6)
    assert r["pump_operating_points"] == [
        {"node": "3", "flow_m3_h": pytest.approx(q, rel=1e-6),
         "head_m": pytest.approx(head, rel=1e-6, abs=1e-12)}]
    assert "supply nodes on a pump curve" not in r["not_established"]


def test_stated_flow_head_put_on_a_pump_curve_returns_the_flow():
    offtakes = {"2": 200.0, "4": 160.0}
    stated = ring_main_mesh(pipes=_pipes(TWO_LOOPS), offtakes_m3_h=offtakes, supply_node="0",
                            supply_flows_m3_h={"3": 100.0}, **PIPE)
    head = -{n["node"]: n for n in stated["nodes"]}["3"]["head_below_supply_m"]
    curve = _curve((0.0, head + 10.0), (100.0, head), (250.0, head - 30.0))
    r = ring_main_mesh(pipes=_pipes(TWO_LOOPS), offtakes_m3_h=offtakes, supply_node="0",
                       supply_pump_curves={3: curve}, **PIPE)
    assert {n["node"]: n for n in r["nodes"]}["3"]["supply_m3_h"] == pytest.approx(
        100.0, rel=1e-6)
    assert [p["flow_m3_h"] for p in r["pipes"]] == pytest.approx(
        [p["flow_m3_h"] for p in stated["pipes"]], rel=1e-6, abs=1e-6)
    assert r["fixed_head_residual_m"] <= 1e-8


@pytest.mark.parametrize("flow, points", [
    (100.0, [(0, 0.14287955496893506), (100, -0.05712044503106496)]),
    (250.0, [(250, 0.027520470370712848), (400, -0.2724795296292871)]),
])
def test_pump_endpoint_matches_stated_flow_balance(flow, points):
    network = dict(PIPE, pipes=_pipes(TWO_LOOPS), offtakes_m3_h={"2": 200, "4": 160},
                   supply_node="0")
    stated = ring_main_mesh(**network, supply_flows_m3_h={"3": flow})
    result = ring_main_mesh(**network, supply_pump_curves={"3": _curve(*points)})
    (point,) = result["pump_operating_points"]
    assert point["flow_m3_h"] == flow
    head = -next(n["head_below_supply_m"] for n in stated["nodes"] if n["node"] == "3")
    assert point["head_m"] == pytest.approx(head, abs=1e-9)
    assert result["fixed_head_residual_m"] <= 1e-9
    assert result["reference_supply_m3_h"] == 360 - flow


def test_pump_extrapolation_with_small_flow_error_but_excess_head_is_refused():
    # At 1 m3/h the pipe carries zero flow, so the 5e-9 m pump head is unbalanced.
    with pytest.raises(ValueError, match="outside the supplied pump curve"):
        ring_main_mesh(pipes=_pipes([("0", "3", 100)]), offtakes_m3_h={"3": 1},
                       supply_node="0", **LAMINAR,
                       supply_pump_curves={"3": _curve((0, 10.000000005), (1, 5e-9))})


def test_operating_point_beyond_the_curve_is_refused():
    offtakes = {"2": 200.0, "4": 160.0}
    stated = ring_main_mesh(pipes=_pipes(TWO_LOOPS), offtakes_m3_h=offtakes, supply_node="0",
                            supply_flows_m3_h={"3": 100.0}, **PIPE)
    head = -{n["node"]: n for n in stated["nodes"]}["3"]["head_below_supply_m"]
    # Straight line through (100, head) but held only up to 60 m3/h.
    curve = _curve((0.0, head + 10.0), (60.0, head + 4.0))
    with pytest.raises(ValueError, match="outside the supplied pump curve"):
        ring_main_mesh(pipes=_pipes(TWO_LOOPS), offtakes_m3_h=offtakes, supply_node="0",
                       supply_pump_curves={"3": curve}, **PIPE)


@pytest.mark.parametrize("extra, match", [
    ({"supply_pump_curves": {"0": _curve((0.0, 1.0), (5.0, 0.5))}}, "reference supply"),
    ({"supply_pump_curves": {"3": _curve((0.0, 1.0), (5.0, 0.5))},
      "supply_heads_m": {"3": 1.0}}, "more than one"),
    ({"supply_pump_curves": {"3": _curve((0.0, 1.0), (5.0, 0.5))},
      "supply_flows_m3_h": {"3": 1.0}}, "more than one"),
    ({"supply_pump_curves": {"9": _curve((0.0, 1.0), (5.0, 0.5))}}, "no pipe connects"),
    ({"supply_pump_curves": {"3": _curve((0.0, 1.0))}}, "at least two"),
    ({"supply_pump_curves": {"3": _curve((5.0, 1.0), (5.0, 0.5))}}, "strictly increasing"),
    ({"supply_pump_curves": {"3": _curve((0.0, 1.0), (5.0, 1.5))}}, "rises"),
    ({"supply_pump_curves": {"3": _curve((-1.0, 1.0), (5.0, 0.5))}}, "flow_m3_h"),
    ({"supply_pump_curves": {"3": [{"flow_m3_h": 0.0, "head_m": float("nan")},
                                   {"flow_m3_h": 5.0, "head_m": 0.5}]}}, "head_m"),
    ({"supply_pump_curves": {"3": "flat"}}, "list"),
])
def test_bad_pump_curve_inputs_are_refused(extra, match):
    with pytest.raises(ValueError, match=match):
        ring_main_mesh(pipes=_pipes(TWO_LOOPS), offtakes_m3_h={"2": 4.0}, supply_node="0",
                       **extra, **LAMINAR)


def test_pump_check_with_a_pump_curve_supply_is_refused():
    zones = [{"name": "a", "area_m2": 600.0, "application_rate_lpm_m2": 10.0}]
    network = dict(PIPE, pipes=_pipes(TWO_LOOPS), supply_node="0",
                   offtakes_m3_h={"2": 200.0, "4": 160.0},
                   supply_pump_curves={"3": _curve((0.0, 10.0), (300.0, -20.0))})
    redundancy = {"required_independent_systems": 2, "capacity_fraction": 1.0,
                  "standard": "user basis", "edition": "project", "clause": "pumps"}
    pumps = [{"name": "p1", "flow_m3_h": 400.0, "head_m": 120.0,
              "common_mode": {"power": "A"}},
             {"name": "p2", "flow_m3_h": 400.0, "head_m": 120.0, "common_mode": {"power": "B"}}]
    with pytest.raises(ValueError, match="supply_pump_curves"):
        fire_water_demand(deluge_zones=zones,
                          rate_basis={"standard": "user basis", "edition": "project",
                                      "clause": "rate table"},
                          ring_main=network, remote_pressure_required_kpa=700.0,
                          pump_systems=pumps, redundancy=redundancy)


FLAT_CURVE = [{"flow_m3_h": 0.0, "head_m": 0.0}, {"flow_m3_h": 5000.0, "head_m": 0.0}]


@pytest.mark.parametrize("supply", [{"supply_heads_m": {"2": 0.0}},
                                    {"supply_pump_curves": {"2": FLAT_CURVE}}])
def test_pipe_between_equal_head_supplies_is_not_a_velocity_pass(supply):
    # Supplies 0 (reference) and 2 (held at 0 m) feed offtake 1 through equal
    # pipes, so pipe 2 (0 -> 2) carries zero flow. Newton leaves node 2 up to
    # 1e-9 m off its head: here -6.6e-6 m3/h and 2.24e-10 m of head loss in
    # pipe 2, above the 1e-10 m loop tolerance.
    seg = dict(length_m=200, service="general_water")
    pipes = [{"from": "0", "to": "1", **seg}, {"from": "2", "to": "1", **seg},
             {"from": "0", "to": "2", **seg}]
    r = ring_main_mesh(inner_diameter_m=0.3, roughness_m=4.5e-5, density_kg_m3=1025,
                       kinematic_viscosity_m2_s=1.19e-6, pipes=pipes, supply_node="0",
                       offtakes_m3_h={"1": 10}, **supply)
    cross = r["pipes"][2]
    assert abs(cross["flow_m3_h"]) <= 1e-6 * 10
    assert 1e-10 < cross["head_loss_m"] <= 1e-9
    assert cross["velocity_check"] == {"status": "not established", "gap": "no flow"}
    for row in r["pipes"][:2]:
        assert row["velocity_check"]["status"] == "within"


def test_fixed_head_sweep_never_passes_the_stagnant_pipe():
    # Same three-pipe network over bores, lengths and offtakes; worst residual
    # head in pipe 2 is 9.5e-10 m, under the 2.1e-9 m cut.
    seen = 0
    for d in (0.1, 0.2, 0.3):
        for length in (20, 200, 2000):
            for q in (10, 100, 600):
                seg = dict(length_m=length, service="general_water")
                pipes = [{"from": "0", "to": "1", **seg}, {"from": "2", "to": "1", **seg},
                         {"from": "0", "to": "2", **seg}]
                r = ring_main_mesh(inner_diameter_m=d, roughness_m=4.5e-5,
                                   density_kg_m3=1025, kinematic_viscosity_m2_s=1.19e-6,
                                   pipes=pipes, supply_node="0", offtakes_m3_h={"1": q},
                                   supply_heads_m={"2": 0.0})
                assert r["pipes"][2]["velocity_check"]["status"] == "not established"
                seen += 1
    assert seen == 27


def test_real_flow_from_a_fixed_head_supply_keeps_its_verdict():
    # Node 2 held 0.5 m above the reference: pipe 2 carries real flow (2 -> 0).
    seg = dict(length_m=200, service="general_water")
    pipes = [{"from": "0", "to": "1", **seg}, {"from": "2", "to": "1", **seg},
             {"from": "0", "to": "2", **seg}]
    r = ring_main_mesh(inner_diameter_m=0.3, roughness_m=4.5e-5, density_kg_m3=1025,
                       kinematic_viscosity_m2_s=1.19e-6, pipes=pipes, supply_node="0",
                       offtakes_m3_h={"1": 10}, supply_heads_m={"2": 0.5})
    assert abs(r["pipes"][2]["flow_m3_h"]) > 1
    assert r["pipes"][2]["velocity_check"]["status"] == "within"


def test_fire_water_ring_between_equal_head_supplies_is_not_a_velocity_pass():
    # 25 m2 x 20/3 L/min/m2 x 60 / 1000 = 10 m3/h, all taken at node 1.
    seg = dict(length_m=200, service="general_water")
    ring = dict(inner_diameter_m=0.3, roughness_m=4.5e-5, density_kg_m3=1025,
                kinematic_viscosity_m2_s=1.19e-6, supply_node="0",
                pipes=[{"from": "0", "to": "1", **seg}, {"from": "2", "to": "1", **seg},
                       {"from": "0", "to": "2", **seg}],
                offtakes_m3_h={"1": 10.0}, supply_heads_m={"2": 0.0})
    out = fire_water_demand(
        deluge_zones=[{"name": "a", "area_m2": 25.0, "application_rate_lpm_m2": 20 / 3}],
        rate_basis={"standard": "user basis", "edition": "project", "clause": "rate table"},
        ring_main=ring)
    assert out["demand_m3_h"] == pytest.approx(10.0, rel=1e-12)
    cross = out["ring_main"]["pipes"][2]
    assert 1e-10 < cross["head_loss_m"] <= 1e-9
    assert abs(cross["flow_m3_h"]) <= 1e-6 * 10
    assert cross["velocity_check"] == {"status": "not established", "gap": "no flow"}
