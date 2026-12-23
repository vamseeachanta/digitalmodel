#!/usr/bin/env python
"""Capture Deckhand ``jtube_pull_in`` outputs at J-tube and I-tube lookup table nodes.

Usage:
    python scripts/lookup/capture_jtube_deckhand.py --live https://www.aceengineer.com/api/mcp

Writes ``tests/lookup/data/jtube_deckhand_cells.json``: for each node the tool
arguments and the tool's own numbers, copied unrounded. Standard library only.
"""

from __future__ import annotations

import argparse
import datetime
import json
import time
from pathlib import Path
from urllib.request import Request, urlopen

ROOT = Path(__file__).resolve().parents[2]
OUT = ROOT / "tests" / "lookup" / "data" / "jtube_deckhand_cells.json"
BASIS = "lookup table node, not a design value"

# (table, inputs) at nodes of the base grids; see digitalmodel.lookup.jtube.AXES.
NODES = [
    ("jtube", dict(bend_angle_deg=90.0, bend_radius_m=3.0, mu=0.25, w_kn_m=1.0, tube_length_m=50.0, back_tension_kn=100.0)),
    ("jtube", dict(bend_angle_deg=90.0, bend_radius_m=10.0, mu=0.5, w_kn_m=5.0, tube_length_m=50.0, back_tension_kn=1.0)),
    ("jtube", dict(bend_angle_deg=30.0, bend_radius_m=300.0, mu=1.0, w_kn_m=20.0, tube_length_m=1000.0, back_tension_kn=10.0)),
    ("jtube", dict(bend_angle_deg=45.0, bend_radius_m=10.0, mu=0.0, w_kn_m=1.0, tube_length_m=50.0, back_tension_kn=10.0)),
    ("jtube", dict(bend_angle_deg=60.0, bend_radius_m=30.0, mu=2.0, w_kn_m=0.0, tube_length_m=1.0, back_tension_kn=1000.0)),
    ("jtube", dict(bend_angle_deg=5.0, bend_radius_m=1.0, mu=0.05, w_kn_m=0.1, tube_length_m=1.0, back_tension_kn=10000.0)),
    ("jtube", dict(bend_angle_deg=1.0, bend_radius_m=30.0, mu=0.1, w_kn_m=0.01, tube_length_m=1000.0, back_tension_kn=0.0)),
    ("jtube_buoyant", dict(bend_angle_deg=60.0, bend_radius_m=10.0, mu=0.5, w_kn_m=-0.1, tube_length_m=50.0, back_tension_kn=10.0)),
    ("jtube_buoyant", dict(bend_angle_deg=90.0, bend_radius_m=3.0, mu=0.1, w_kn_m=-1.0, tube_length_m=200.0, back_tension_kn=10.0)),
    ("itube", dict(inclination_deg=60.0, mu=0.25, w_kn_m=1.0, tube_length_m=200.0, back_tension_kn=100.0)),
    ("itube", dict(inclination_deg=90.0, mu=0.5, w_kn_m=5.0, tube_length_m=1000.0, back_tension_kn=1000.0)),
    ("itube", dict(inclination_deg=0.0, mu=1.0, w_kn_m=20.0, tube_length_m=10.0, back_tension_kn=0.0)),
]


def tool_args(table: str, p: dict) -> dict:
    if table == "itube":
        path = [{"kind": "straight", "length_m": p["tube_length_m"], "inclination_deg": p["inclination_deg"]}]
        length = p["tube_length_m"]
    else:
        import math

        start = 90.0 - p["bend_angle_deg"]
        path = [
            {"kind": "bend", "radius_m": p["bend_radius_m"], "start_inclination_deg": start, "end_inclination_deg": 90.0},
            {"kind": "straight", "length_m": p["tube_length_m"], "inclination_deg": 90.0},
        ]
        length = p["bend_radius_m"] * math.radians(p["bend_angle_deg"]) + p["tube_length_m"]
    return {
        "path": path,
        "line": [{"name": "line", "length_m": length, "submerged_weight_kn_m": p["w_kn_m"]}],
        "friction_coefficient": p["mu"],
        "friction_basis": BASIS,
        "back_tension_kn": p["back_tension_kn"],
        "back_tension_basis": BASIS,
        "radial_clearance_m": 0.0,
        "radial_clearance_basis": BASIS,
    }


def rpc(url, request_id, method, params):
    body = dict(jsonrpc="2.0", id=request_id, method=method, params=params)
    request = Request(url, data=json.dumps(body, allow_nan=False).encode(),
                      headers={"Content-Type": "application/json",
                               "Accept": "application/json, text/event-stream"})
    time.sleep(0.4)
    with urlopen(request, timeout=30) as response:
        if response.headers.get_content_type() == "text/event-stream":
            for line in response:
                if line.startswith(b"data:"):
                    msg = json.loads(line[5:].strip())
                    if msg.get("id") == request_id:
                        break
            else:
                raise ValueError("No matching JSON-RPC response")
        else:
            msg = json.load(response)
    if msg.get("id") != request_id or "error" in msg:
        raise ValueError(f"RPC {request_id} failed: {msg.get('error')}")
    return msg["result"]


def main(argv=None):
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--live", required=True)
    ap.add_argument("--raw", help="also write the first raw reply here (outside the repository)")
    args = ap.parse_args(argv)
    cells, server = [], None
    for i, (table, p) in enumerate(NODES, start=2):
        a = tool_args(table, p)
        reply = rpc(args.live, i, "tools/call", {"name": "jtube_pull_in", "arguments": a})
        if args.raw and i == 2:
            Path(args.raw).write_text(json.dumps(reply, indent=1), encoding="utf-8")
        text = reply["content"][0]["text"]
        cell = {"table": table, "inputs": p, "tool_args": a}
        if reply.get("isError"):
            cell["refused"] = text
        else:
            doc = reply.get("structuredContent") or json.loads(text)
            server = server or doc.get("code") or doc.get("server")
            res = doc["result"]
            cell.update(
                refused=None,
                top_tension_kn=res["top_tension_kn"],
                components_kn=res["components_kn"],
                max_bend_contact_kn_m=res["max_bend_contact_kn_m"],
                rise_m=res["rise_m"],
                path_length_m=res["path_length_m"],
                bend_contact=[{k: s.get(k) for k in ("intrados_contact", "extrados_contact",
                                                     "contact_switch_inclinations_deg")}
                              for s in res["segments"] if s["kind"] == "bend"],
                warnings=doc.get("warnings"),
            )
        cells.append(cell)
    doc = {
        "note": ("Deckhand MCP tool jtube_pull_in, a JavaScript port of "
                 "digitalmodel jtube_pull_in, called by this script over JSON-RPC "
                 f"on {datetime.date.today().isoformat()} at {len(cells)} lookup table nodes. "
                 "Values are the tool's own output, unrounded."),
        "server": server,
        "cells": cells,
    }
    with open(OUT, "w", encoding="utf-8", newline="\n") as fh:
        fh.write(json.dumps(doc, indent=1) + "\n")
    print(json.dumps({"server": server, "n": len(cells),
                      "refused": [c["table"] for c in cells if c["refused"]]}, indent=1))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
