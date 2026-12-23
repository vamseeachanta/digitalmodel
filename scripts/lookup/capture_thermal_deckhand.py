#!/usr/bin/env python
"""Capture the Deckhand MCP tool ``thermal_growth`` at nodes of the thermal expansion table.

Usage:
    python scripts/lookup/capture_thermal_deckhand.py [--url https://www.aceengineer.com/api/mcp]

For each chosen node the tool is asked for the free growth of the node's
anchor length (L = L_a, alpha, dT). The answers are written to
``tests/lookup/data/thermal_deckhand_cells.json``; the test and the build
script compare them with the table's ``free_growth_anchor_m`` and, where the
pressure rise is zero, with twice ``end_expansion_m``.
"""

from __future__ import annotations

import argparse
import datetime as dt
import itertools
import json
import sys
import urllib.request
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "src"))

from digitalmodel.lookup import thermal_expansion as te  # noqa: E402

OUT = ROOT / "tests" / "lookup" / "data" / "thermal_deckhand_cells.json"
TOOL_MAX_LENGTH_M = 100_000.0  # the tool's input limit


def nodes() -> list[dict]:
    """24 nodes of the base grid whose anchor length is inside the tool's limit."""
    picked = []
    for d_t, dp, od, dt_ratio, mu, w in itertools.product(
        (25.0, 100.0, 200.0), (0.0, 20.0), (0.3239, 0.6096), (20.0, 35.0), (0.3, 1.0), (10_000.0,)
    ):
        point = {"delta_t_k": d_t, "delta_p_mpa": dp, "od_m": od, "d_over_t": dt_ratio,
                 "smys_mpa": 450.0, "axial_friction": mu, "submerged_weight_n_m": w}
        if te.thermal_cell(**point)["anchor_length_m"] <= TOOL_MAX_LENGTH_M:
            picked.append(point)
    return picked[:24]


def call(url: str, rid: int, args: dict) -> dict:
    body = json.dumps({"jsonrpc": "2.0", "id": rid, "method": "tools/call",
                       "params": {"name": "thermal_growth", "arguments": args}}).encode()
    req = urllib.request.Request(url, data=body, method="POST", headers={
        "Content-Type": "application/json", "Accept": "application/json, text/event-stream",
        "User-Agent": "digitalmodel-lookup-check"})
    with urllib.request.urlopen(req, timeout=60) as resp:
        text = resp.read().decode("utf-8")
    if text.lstrip().startswith("event:") or "data:" in text[:20]:
        text = next(line[5:] for line in text.splitlines() if line.startswith("data:"))
    return json.loads(text)


def main(argv=None):
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--url", default="https://www.aceengineer.com/api/mcp")
    args = ap.parse_args(argv)
    cells = []
    for i, point in enumerate(nodes(), start=1):
        la = te.thermal_cell(**point)["anchor_length_m"]
        tool_args = {"length_m": la, "expansion_coefficient_per_c": te.ALPHA_PER_K,
                     "temperature_change_c": point["delta_t_k"]}
        reply = call(args.url, i, tool_args)
        result = reply["result"]
        payload = result.get("structuredContent")
        if payload is None:
            payload = json.loads(result["content"][0]["text"])
        cells.append({"inputs": point, "tool_arguments": tool_args,
                      "free_growth_m": payload["result"]["free_growth_m"],
                      "thermal_strain": payload["result"]["thermal_strain"],
                      "warnings": payload.get("warnings", [])})
    doc = {"tool": "thermal_growth", "url": args.url,
           "captured": dt.datetime.now(dt.timezone.utc).strftime("%Y-%m-%dT%H:%MZ"),
           "cells": cells}
    OUT.write_text(json.dumps(doc, indent=1) + "\n", encoding="utf-8", newline="\n")
    print(f"{len(cells)} cells -> {OUT}")


if __name__ == "__main__":
    main()
