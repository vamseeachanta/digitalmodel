#!/usr/bin/env python
"""Capture Deckhand ``ovality_collapse`` answers for cells of the ovality collapse table.

Usage:
    python scripts/lookup/capture_ovality_collapse_deckhand.py --server <mcp-server folder>
        --commit <website commit> [--out tests/lookup/data/ovality_collapse_deckhand_cells.json]

``--server`` is the ``mcp-server`` folder of the aceengineer-website commit
that the public service reports (``git archive <commit> mcp-server``). The
script starts ``node <server>/local.js`` (the hosted handler over stdio, no
network) and sends one ``tools/call`` per case. Each table cell is sent twice:

* ``smys``: ``smys_mpa`` = SMYS, as a user would enter it;
* ``fy_fab``: ``smys_mpa`` = (0.96 SMYS) alpha_fab, the module's f_y alpha_fab.

The tool applies no alpha_U and no alpha_fab, so only the second form can
equal :func:`dnv_collapse_pressure`; the first shows the size of the
difference (aceengineer-website #510).
"""

from __future__ import annotations

import argparse
import json
import random
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "src"))
sys.path.insert(0, str(Path(__file__).resolve().parent))

from build_ovality_collapse_table import HAND_CELLS  # noqa: E402  (same folder)
from digitalmodel.lookup import ovality_collapse as oc  # noqa: E402
from digitalmodel.subsea.pipeline.pipeline_pressure import ALPHA_U  # noqa: E402

EXTRA = [  # edges: zero ovality, the 0.005 floor either side, the tool's 0.05 limit
    {"D_t": 20.0, "ovality": 0.0, "smys_mpa": 450.0, "alpha_fab": 1.0},
    {"D_t": 20.0, "ovality": 0.005 - 5e-7, "smys_mpa": 450.0, "alpha_fab": 1.0},
    {"D_t": 20.0, "ovality": 0.005, "smys_mpa": 450.0, "alpha_fab": 1.0},
    {"D_t": 100.0, "ovality": 0.05, "smys_mpa": 555.0, "alpha_fab": 0.85},
    {"D_t": 5.0, "ovality": 0.05, "smys_mpa": 245.0, "alpha_fab": 0.85},
]


def cases(n: int = 40, seed: int = 21) -> list:
    if type(n) is not int or n < 0:
        raise ValueError("n must be a nonnegative integer")
    rng = random.Random(seed)
    ax = oc.axes()
    cells = [{a: rng.choice(v) for a, v in ax.items()} for _ in range(n)]
    out = []
    for c in list(HAND_CELLS) + EXTRA + cells:
        for form in ("smys", "fy_fab"):
            smys = c["smys_mpa"] if form == "smys" else c["smys_mpa"] * ALPHA_U * c["alpha_fab"]
            out.append({"cell": dict(c), "form": form, "arguments": {
                "outside_diameter_m": oc.D_M,
                "wall_thickness_m": oc.D_M / c["D_t"],
                "smys_mpa": smys,
                "youngs_modulus_mpa": oc.E_MPA,
                "poisson_ratio": oc.NU,
                "ovality_fraction": c["ovality"],
            }})
    return out


def main(argv=None):
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--server", required=True)
    ap.add_argument("--commit", required=True)
    ap.add_argument("--out", default=str(ROOT / "tests" / "lookup" / "data"
                                         / "ovality_collapse_deckhand_cells.json"))
    args = ap.parse_args(argv)
    cs = cases()
    lines = [json.dumps({"jsonrpc": "2.0", "id": 0, "method": "initialize", "params": {
        "protocolVersion": "2025-06-18", "capabilities": {},
        "clientInfo": {"name": "lookup-capture", "version": "1"}}})]
    for i, c in enumerate(cs, start=1):
        lines.append(json.dumps({"jsonrpc": "2.0", "id": i, "method": "tools/call",
                                 "params": {"name": "ovality_collapse",
                                            "arguments": c["arguments"]}}))
    proc = subprocess.run(["node", str(Path(args.server) / "local.js")],
                          input="\n".join(lines) + "\n", capture_output=True, text=True,
                          timeout=300, check=False)
    if proc.returncode:
        raise RuntimeError(f"Local server exited with status {proc.returncode}")
    replies = {}
    for line in proc.stdout.splitlines():
        msg = json.loads(line)
        replies[msg.get("id")] = msg
    for i, c in enumerate(cs, start=1):
        msg = replies.get(i, {})
        body = json.loads(msg["result"]["content"][0]["text"]) if "result" in msg else {}
        c["result"] = body.get("result")
        c["error"] = msg.get("error") or (None if body.get("result") else body)
    if any(c["error"] or not c["result"] for c in cs):
        raise RuntimeError("Incomplete capture, leaving the previous fixture unchanged")
    doc = {"tool": "ovality_collapse", "website_commit": args.commit,
           "server": "mcp-server/local.js at that commit", "cases": cs}
    Path(args.out).write_text(json.dumps(doc, indent=1) + "\n", encoding="utf-8", newline="\n")
    print(len(cs), "cases;", sum(1 for c in cs if c["result"]), "answered")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
