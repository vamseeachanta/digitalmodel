#!/usr/bin/env python
"""Build the single-line catenary lookup table, check its invariants, time it, chart it.

Usage:
    python scripts/lookup/build_catenary_table.py [--out reports/lookup/catenary]
        [--docs docs/lookup/catenary] [--max-cells 60000] [--no-chart]
        [--website PATH_TO_aceengineer-website]

Writes the table (CSV, Parquet when pyarrow imports, meta JSON) and the full
violation list to ``--out`` (ignored by git), and ``summary.json`` plus the chart
``catenary_tension_vs_offset.png`` to ``--docs``. With ``--website`` the public
``mooring_catenary`` tool (``mcp-server/tools/mooring-catenary.js``, run by
``node``) is evaluated at one EA per distinct input and compared with it.
"""

from __future__ import annotations

import argparse
import json
import math
import random
import subprocess
import sys
import tempfile
import time
import warnings
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "src"))

from digitalmodel.lookup import check, lookup, save  # noqa: E402
from digitalmodel.lookup import catenary  # noqa: E402

_NODE = r"""
const tool = require(process.argv[2]);
const cells = JSON.parse(require('fs').readFileSync(process.argv[3], 'utf8'));
const pairs = {fairlead_tension_kn: 'fairlead_tension_kn', arc_length_m: 'arc_length_m',
  span_m: 'horizontal_distance_m', grounded_length_m: 'grounded_length_m',
  fairlead_angle_deg: 'fairlead_angle_deg'};
const out = {compared: 0, lift_off_refused: 0, lift_off_accepted: [], valid_refused: [], worst_rel: {}};
for (const c of cells) {
  const args = {horizontal_tension_kn: c.h_kn, height_m: c.depth_m, length_m: c.length_m,
    submerged_weight_kg_per_m: c.weight_kg_m};
  let r = null, err = null;
  try { r = tool.compute(args).result; } catch (e) {
    if (!e.message?.includes('suspended arc length')) throw e;
    err = e.message;
  }
  if (c.lifted_off) { if (err) out.lift_off_refused++; else out.lift_off_accepted.push(args); continue; }
  if (err) { out.valid_refused.push({args, err}); continue; }
  out.compared++;
  for (const [k, t] of Object.entries(pairs)) {
    if (!Number.isFinite(r[t]) || !Number.isFinite(c[k])) throw new Error('Invalid ' + k);
    const rel = Math.abs(r[t] - c[k]) / Math.max(Math.abs(c[k]), 1e-12);
    if (!(k in out.worst_rel) || rel > out.worst_rel[k]) out.worst_rel[k] = rel;
  }
}
out.lift_off_accepted = out.lift_off_accepted.length;
out.valid_refused = out.valid_refused.length;
console.log(JSON.stringify(out));
"""


def _time_lookups(table, n=2000, seed=6135):
    if type(n) is not int or not 1 <= n <= sys.maxsize:
        raise ValueError("n must be a positive sample count within the platform size limit")
    rng = random.Random(seed)
    pts = []
    for _ in range(n):
        pts.append({
            "weight_kg_m": 10 ** rng.uniform(1.0, math.log10(700.0)),
            "ea_kn": 10 ** rng.uniform(5.0, math.log10(2.0e6)),
            "depth_m": rng.uniform(50.0, 2000.0),
            "h_kn": 10 ** rng.uniform(1.0, 4.0),
            "length_m": rng.uniform(200.0, 6000.0),
        })
    t0 = time.perf_counter()
    for p in pts:
        lookup(table, p, ["fairlead_tension_kn"])
    t_lookup = (time.perf_counter() - t0) / n
    t0 = time.perf_counter()
    for p in pts:
        catenary.catenary_cell(**p)
    t_direct = (time.perf_counter() - t0) / n
    errs = []
    for p in pts:
        lr = lookup(table, p, ["fairlead_tension_kn"])
        if lr.trusted and not any(lr.flags[key] for key in catenary.FLAGS):
            direct = catenary.catenary_cell(**p)["fairlead_tension_kn"]
            errs.append(abs(lr.values["fairlead_tension_kn"] / direct - 1))
    errs.sort()
    return {
        "points": n,
        "lookup_us": t_lookup * 1e6,
        "direct_call_us": t_direct * 1e6,
        "trusted_points_away_from_flags": len(errs),
        "rel_error_fairlead_tension_median": errs[len(errs) // 2] if errs else None,
        "rel_error_fairlead_tension_p99": errs[int(0.99 * (len(errs) - 1))] if errs else None,
        "rel_error_fairlead_tension_max": errs[-1] if errs else None,
    }


def _website(table, website: Path) -> dict:
    tool = website.resolve() / "mcp-server" / "tools" / "mooring-catenary.js"
    rev = subprocess.run(["git", "-C", str(website), "rev-parse", "HEAD"], capture_output=True,
                         text=True, check=True).stdout.strip()
    keys = ("weight_kg_m", "depth_m", "h_kn", "length_m", "fairlead_tension_kn", "arc_length_m",
            "span_m", "grounded_length_m", "fairlead_angle_deg", "lifted_off")
    # EA does not enter the tool (inextensible), so one EA value covers every cell it sees.
    ea0 = table.axes["ea_kn"][0]
    cells = [{k: (None if isinstance(r[k], float) and math.isnan(r[k]) else r[k]) for k in keys}
             for r in table if r["ea_kn"] == ea0]
    with tempfile.TemporaryDirectory() as tmp:
        data, script = Path(tmp) / "cells.json", Path(tmp) / "compare.js"
        data.write_text(json.dumps(cells), encoding="utf-8")
        script.write_text(_NODE, encoding="utf-8")
        res = subprocess.run(["node", str(script), str(tool), str(data)], capture_output=True,
                             text=True, check=True)
    out = json.loads(res.stdout)
    out.update({"website_revision": rev, "tool_file": "mcp-server/tools/mooring-catenary.js",
                "cells_sent": len(cells), "ea_kn": ea0})
    return out


def _chart(table, path):
    import matplotlib

    matplotlib.use("Agg")
    import matplotlib.pyplot as plt

    fig, ax = plt.subplots(figsize=(7.0, 4.2), dpi=110)
    sel = dict(ea_kn=table.axes["ea_kn"][-1], depth_m=300.0, length_m=1000.0)
    colors = ["#1f77b4", "#ff7f0e", "#2ca02c", "#d62728", "#9467bd"]
    for w, c in zip(catenary.weight_axis(), colors):
        rows = sorted((r for r in table if r["weight_kg_m"] == w and r["status"] == "ok"
                       and all(r[k] == v for k, v in sel.items())), key=lambda r: r["h_kn"])
        if not rows:
            continue
        ax.plot([r["anchor_offset_m"] for r in rows], [r["fairlead_tension_kn"] for r in rows],
                marker=".", color=c, linewidth=1.4, label=f"{w:g} kg/m")
    ax.set_yscale("log")
    ax.set_xlabel("anchor to fairlead offset X = grounded length + span, m")
    ax.set_ylabel("fairlead tension, kN")
    ax.set_title("Grounded catenary: depth 300 m, line 1,000 m\n"
                 "Curves end at the last grounded sample", fontsize=9)
    ax.legend(fontsize=8, title="submerged weight", title_fontsize=8, loc="upper left", ncol=3)
    ax.grid(alpha=0.3, which="both")
    fig.tight_layout()
    fig.savefig(path, dpi=110)
    plt.close(fig)
    return {"path": Path(path).name, **sel, "bytes": Path(path).stat().st_size}


def _violations_by_invariant(report):
    return {name: sum(1 for v in report.violations if v.invariant == name)
            for name in report.checked}


def main(argv=None):
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--out", default=str(ROOT / "reports" / "lookup" / "catenary"))
    ap.add_argument("--docs", default=str(ROOT / "docs" / "lookup" / "catenary"))
    ap.add_argument("--max-cells", type=int, default=60_000)
    ap.add_argument("--no-chart", action="store_true")
    ap.add_argument("--website", type=Path, default=None)
    args = ap.parse_args(argv)
    warnings.simplefilter("ignore")
    out, docs = Path(args.out), Path(args.docs)
    out.mkdir(parents=True, exist_ok=True)
    docs.mkdir(parents=True, exist_ok=True)
    invariants = catenary.catenary_invariants()

    t0 = time.perf_counter()
    base = catenary.build_table(refine=False)
    t_base = time.perf_counter() - t0
    base_report = check(base, invariants)

    t0 = time.perf_counter()
    table = catenary.build_table(max_cells=args.max_cells)
    t_full = time.perf_counter() - t0
    report = check(table, invariants)
    save(table, out / "catenary_table")
    (out / "violations.json").write_text(json.dumps(
        [{"invariant": v.invariant, "cells": v.cells, "detail": v.detail}
         for v in report.violations], indent=1), encoding="utf-8")

    status = {}
    for r in table:
        status[r["status"]] = status.get(r["status"], 0) + 1
    summary = {
        "function": table.meta["function"],
        "model": table.meta["model"],
        "gravity_m_s2": catenary.G,
        "near_liftoff_fraction": catenary.NEAR_LIFTOFF_FRACTION,
        "base_grid": {
            "axes": {k: len(v) for k, v in base.axes.items()},
            "cells": len(base),
            "build_seconds": t_base,
            "violations": _violations_by_invariant(base_report),
        },
        "refined_table": {
            "axes": {k: len(v) for k, v in table.axes.items()},
            "axis_values": table.axes,
            "cells": len(table),
            "status": status,
            "near_liftoff_cells": sum(1 for r in table if r["near_liftoff"] and r["status"] == "ok"),
            "build_seconds": t_full,
            "refine_capped": bool(table.meta.get("refine_capped")),
            "violations": _violations_by_invariant(report),
            "checked": report.checked,
        },
        "issue_wording_invariant_3": catenary.issue_wording_counts(table),
        "timing": _time_lookups(table),
    }
    if args.website:
        summary["website_tool"] = _website(table, args.website)
    if not args.no_chart:
        summary["chart"] = _chart(table, docs / "catenary_tension_vs_offset.png")
    (docs / "summary.json").write_text(json.dumps(summary, indent=1) + "\n", encoding="utf-8")
    print(json.dumps({k: summary[k] for k in ("base_grid", "issue_wording_invariant_3")}, indent=1))
    print(json.dumps({k: v for k, v in summary["refined_table"].items() if k != "axis_values"},
                     indent=1))
    print(json.dumps(summary.get("website_tool"), indent=1))
    if args.website:
        tool = summary["website_tool"]
        if (tool["lift_off_accepted"] or tool["valid_refused"]
                or max(tool["worst_rel"].values(), default=0) > 1e-12):
            return 1
    return 0 if base_report.ok and report.ok else 1


if __name__ == "__main__":
    raise SystemExit(main())
