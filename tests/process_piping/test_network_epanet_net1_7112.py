# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""solve_network against EPANET 2.2 on the published Net1 pipe loops (#7112).

Network: EPANET Example Network 1 (Net1.inp, OpenWaterAnalytics/EPANET),
eleven Hazen-Williams pipes with C = 100 and three loops; the pump, tank and
pipe 110 are removed and node 10 is a 1000 ft fixed-head node feeding the
1100 gpm base demand. The reference flows and heads in
``data/epanet_net1_reference.json`` come from EPANET 2.2 through
``tests/process_piping/data/epanet_net1_reference.py``. This is a cross-solver check of
the same equations, not physical validation.

Tolerances: EPANET writes Hazen-Williams with 4.727 in US units and
D^4.871; the package uses 10.67 and D^4.8704 in SI. The two forms differ by
under 0.1 % in head loss, so flows are compared at 0.1 % relative and heads at
5 mm (the largest head loss in the network is 5.6 m).
"""
import json
from pathlib import Path

import pytest

from digitalmodel.process_piping.hydraulics import Pipe, solve_network

REFERENCE = json.loads(
    (Path(__file__).parent / "data" / "epanet_net1_reference.json").read_text(encoding="utf-8")
)
FT = 0.3048  # m per international foot
IN = 0.0254  # m per inch
GPM = 0.003785411784 / 60.0  # m3/s per US gallon per minute
# Net1.inp [PIPES]: id, node 1, node 2, length (ft), diameter (in); C = 100 for every pipe.
PIPES = (
    ("10", "10", "11", 10530, 18), ("11", "11", "12", 5280, 14), ("12", "12", "13", 5280, 10),
    ("21", "21", "22", 5280, 10), ("22", "22", "23", 5280, 12), ("31", "31", "32", 5280, 6),
    ("111", "11", "21", 5280, 10), ("112", "12", "22", 5280, 12), ("113", "13", "23", 5280, 8),
    ("121", "21", "31", 5280, 8), ("122", "22", "32", 5280, 6),
)
# Net1.inp [JUNCTIONS] base demands (gpm).
DEMANDS_GPM = {"11": 150, "12": 150, "13": 100, "21": 150, "22": 200, "23": 150,
               "31": 100, "32": 100}


def _solve():
    pipes = [Pipe(a, b, length * FT, diameter * IN, hazen_williams_c=100.0, name=name)
             for name, a, b, length, diameter in PIPES]
    demands = {node: q * GPM for node, q in DEMANDS_GPM.items()}
    demands["10"] = -sum(demands.values())
    return solve_network(pipes, demands, reference_node="10", reference_head_m=1000.0 * FT)


def test_network_has_the_three_net1_loops():
    assert len(_solve().loops) == 3


@pytest.mark.parametrize("name", [p[0] for p in PIPES])
def test_pipe_flow_matches_epanet(name):
    assert _solve().flow(name) == pytest.approx(REFERENCE["flows_m3_s"][name], rel=1e-3)


@pytest.mark.parametrize("node", sorted(DEMANDS_GPM))
def test_node_head_matches_epanet(node):
    assert _solve().node_heads_m[node] == pytest.approx(REFERENCE["heads_m"][node], abs=5e-3)


def test_inflow_is_the_1100_gpm_base_demand():
    assert _solve().flow("10") == pytest.approx(1100 * GPM, rel=1e-12)
