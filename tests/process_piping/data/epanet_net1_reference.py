# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Regenerate the EPANET reference solution of the Net1 pipe loops (#7112).

Source network: EPANET Example Network 1, ``example-networks/Net1.inp`` of
github.com/OpenWaterAnalytics/EPANET (branch dev, retrieved 2026-12-25).
The pump 9, reservoir 9, tank 2 and tank pipe 110 are removed and node 10
becomes a fixed-head reservoir at 1000 ft, so the 1100 gpm base demand of
the eight junctions enters at node 10. The eleven Hazen-Williams pipes (C = 100)
and the three loops are kept as published. EPANET 2.2 solves it through the
``wntr`` package (an optional tool, not a repository dependency).

Usage: python tests/process_piping/data/epanet_net1_reference.py Net1.inp OUT.json
"""
import json
import sys

import wntr  # optional: pip install wntr


def main(inp_path, out_path):
    wn = wntr.network.WaterNetworkModel(inp_path)
    for name in list(wn.control_name_list):
        wn.remove_control(name)
    wn.remove_link("9")
    wn.remove_link("110")
    wn.remove_node("2")
    wn.remove_node("9")
    wn.remove_link("10")
    wn.remove_node("10")
    wn.add_reservoir("10", base_head=1000.0 * 0.3048)
    wn.add_pipe("10", "10", "11", length=10530 * 0.3048, diameter=18 * 0.0254,
                roughness=100, minor_loss=0)
    wn.options.time.duration = 0
    wn.options.hydraulic.accuracy = 1e-8
    wn.options.hydraulic.trials = 200
    res = wntr.sim.EpanetSimulator(wn).run_sim(file_prefix="net1_reference")
    flows = res.link["flowrate"].iloc[0]
    heads = res.node["head"].iloc[0]
    out = {
        "source": "EPANET Example Network 1 (Net1.inp, OpenWaterAnalytics/EPANET, branch dev, "
                  "retrieved 2026-12-25), pump, tank and pipe 110 removed, node 10 a 1000 ft "
                  "reservoir",
        "solver": f"EPANET 2.2 through wntr {wntr.__version__}, accuracy 1e-8",
        "flows_m3_s": {k: round(float(v), 9) for k, v in sorted(flows.items())},
        "heads_m": {k: round(float(v), 4) for k, v in sorted(heads.items())},
    }
    with open(out_path, "w", encoding="utf-8") as fh:
        json.dump(out, fh, indent=1, sort_keys=True)
        fh.write("\n")


if __name__ == "__main__":
    main(sys.argv[1], sys.argv[2])
