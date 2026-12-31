#!/usr/bin/env python
"""Capture Deckhand ``scatter_workability`` and ``weather_window`` results at weather table nodes.

Usage:
    python scripts/lookup/capture_weather_deckhand.py --server <folder>/mcp-server/local.js
        --commit <website commit> [--out tests/lookup/data/weather_deckhand_cells.json]

``local.js`` is the aceengineer-website MCP server at the commit the public
service reports (``git archive <commit> mcp-server``); it answers JSON-RPC
lines on stdin and makes no network call. Each case is a node of the
``scatter_ndbc``, ``scatter_default`` or ``persistence_tool`` table.
"""

from __future__ import annotations

import argparse
import json
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "src"))

from digitalmodel.lookup import weather as wl  # noqa: E402

OUT = ROOT / "tests" / "lookup" / "data" / "weather_deckhand_cells.json"

SCATTER_HS = [0.5, 1.0, 1.5 * (1 - 1e-8), 1.5, 2.0, 2.5, 3.0, 4.0, 6.0, 8.0]
SCATTER_TP = [6.0, 8.0, 10.0, 12.0, 25.0]
DEFAULT_HS = [1.0, 2.0, 3.0, 6.0]
TOOL_HS = [1.0, 1.5, 2.0, 2.5, 3.0]
TOOL_D = [3.0, 12.0, 24.0, 48.0]
TOOL_C = [0.0, 6.0]


def cases() -> list:
    out = []
    hs_b, tp_b, counts = wl.scatter("ndbc")
    for hs in SCATTER_HS:
        for tp in SCATTER_TP:
            out.append({"tool": "scatter_workability", "table": "scatter_ndbc",
                        "node": {"hs_limit_m": hs, "tp_limit_s": tp}, "column": "op_dm_pct",
                        "args": {"Hs": list(hs_b), "Tp": list(tp_b), "counts": [list(r) for r in counts],
                                 "limits": wl.per_tp_limits(tp_b, hs, tp)}})
        out.append({"tool": "scatter_workability", "table": "scatter_ndbc",
                    "node": {"hs_limit_m": hs, "tp_limit_s": 25.0}, "column": "op_dm_hs_only_pct",
                    "args": {"Hs": list(hs_b), "Tp": list(tp_b), "counts": [list(r) for r in counts],
                             "limits": hs}})
    hs_d, tp_d, counts_d = wl.scatter("default")
    for hs in DEFAULT_HS:
        out.append({"tool": "scatter_workability", "table": "scatter_default",
                    "node": {"hs_limit_m": hs, "tp_limit_s": 25.0}, "column": "op_dm_hs_only_pct",
                    "args": {"Hs": list(hs_d), "Tp": list(tp_d), "counts": [list(r) for r in counts_d],
                             "limits": hs}})
    series = wl._tool_series()
    for hs in TOOL_HS:
        for d in TOOL_D:
            for c in TOOL_C:
                out.append({"tool": "weather_window", "table": "persistence_tool",
                            "node": {"hs_limit_m": hs, "duration_h": d, "contingency_h": c},
                            "args": {"hs_series_m": series, "time_step_hours": 3,
                                     "hs_limit_m": hs, "required_duration_hours": d + c}})
    return out


def run(server: Path, items: list) -> list:
    lines = [json.dumps({"jsonrpc": "2.0", "id": 0, "method": "initialize",
                         "params": {"protocolVersion": "2025-06-18", "capabilities": {},
                                    "clientInfo": {"name": "lookup-capture", "version": "1"}}})]
    for k, c in enumerate(items, start=1):
        lines.append(json.dumps({"jsonrpc": "2.0", "id": k, "method": "tools/call",
                                 "params": {"name": c["tool"], "arguments": c["args"]}}))
    proc = subprocess.run(["node", str(server)], input="\n".join(lines) + "\n", capture_output=True,
                          text=True, encoding="utf-8", timeout=600, check=True)
    replies = {}
    for line in proc.stdout.splitlines():
        if not line.startswith("{"):
            continue
        msg = json.loads(line)
        replies[msg.get("id")] = msg
    out = []
    for k, c in enumerate(items, start=1):
        msg = replies[k]
        content = msg["result"]["content"][0]["text"]
        body = json.loads(content)
        out.append({k2: v for k2, v in c.items() if k2 != "args"} | {
            "args": {a: v for a, v in c["args"].items() if a not in ("hs_series_m", "counts", "Hs", "Tp")},
            "is_error": bool(msg["result"].get("isError")),
            "result": body.get("result"),
            "warnings": body.get("warnings"),
        })
    return out


def main(argv=None):
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--server", type=Path, required=True)
    ap.add_argument("--commit", required=True)
    ap.add_argument("--out", type=Path, default=OUT)
    args = ap.parse_args(argv)
    items = cases()
    doc = {
        "source": "aceengineer-website mcp-server/local.js",
        "website_commit": args.commit,
        "excerpt": dict(wl.TOOL_EXCERPT),
        "cells": run(args.server, items),
    }
    args.out.parent.mkdir(parents=True, exist_ok=True)
    args.out.write_text(json.dumps(doc, indent=1) + "\n", encoding="utf-8", newline="\n")
    print(f"{args.out}: {len(doc['cells'])} cells")


if __name__ == "__main__":
    main()
