#!/usr/bin/env python
"""Build the corroded-pipe remaining-strength lookup tables (B31G, Modified B31G, DNV-RP-F101).

Usage:
    python scripts/lookup/build_corroded_capacity_table.py [--out reports/lookup/corroded_capacity]
        [--docs docs/lookup/corroded_capacity] [--max-cells 600000]

Writes the full table and the dense ratio table (CSV, Parquet when pyarrow
imports, meta JSON) and the violation lists to ``--out`` (ignored by git), and
``summary.json`` to ``--docs``.
"""

from __future__ import annotations

import argparse
import json
import math
import random
import sys
import time
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "src"))

from digitalmodel.lookup import corroded_capacity as cc  # noqa: E402
from digitalmodel.lookup.invariants import check  # noqa: E402
from digitalmodel.lookup.table import lookup, save, spread  # noqa: E402

#: Cells checked by hand in docs/lookup/corroded_capacity/README.md (all are grid nodes).
HAND_CELLS = [
    {"d_t": 0.5, "L_ratio": 1.0, "D_t": 50.0, "D_in": 24.0, "smys_psi": 52_000.0},
    {"d_t": 0.6, "L_ratio": 5.0, "D_t": 40.0, "D_in": 48.0, "smys_psi": 60_000.0},
    {"d_t": 0.4, "L_ratio": 3.0, "D_t": 30.0, "D_in": 24.0, "smys_psi": 65_000.0},
    {"d_t": 0.7, "L_ratio": 10.0, "D_t": 15.0, "D_in": 4.5, "smys_psi": 42_000.0},
    {"d_t": 0.5, "L_ratio": 2.0, "D_t": 20.0, "D_in": 24.0, "smys_psi": 70_000.0},
    {"d_t": 0.3, "L_ratio": 2.0, "D_t": 30.0, "D_in": 24.0, "smys_psi": 65_000.0},
    {"d_t": 1.0, "L_ratio": 2.0, "D_t": 50.0, "D_in": 24.0, "smys_psi": 65_000.0},
]
HAND_KEYS = ("b31g_pf_psi", "b31g_intact_psi", "mb31g_pf_psi", "mb31g_intact_psi",
             "dnvb_cap_psi", "dnvb_intact_psi", "dnvb_Q", "dnva_low_psi", "dnva_normal_psi",
             "dnva_high_psi", "z")
TIMED = ("b31g_pf_psi", "mb31g_pf_psi", "dnvb_cap_psi", "dnva_normal_psi")


def _ranges(violations, name, axes):
    cells = [c for v in violations if v.invariant == name for c in v.cells]
    out = {"count": sum(1 for v in violations if v.invariant == name), "cells": len(cells)}
    for a in axes:
        out[a] = [min(c[a] for c in cells), max(c[a] for c in cells)]
    return out


def _report(table, name):
    rep = check(table, cc.invariants())
    return rep, {
        "axes": {k: len(v) for k, v in table.axes.items()},
        "axis_ranges": {k: [v[0], v[-1]] for k, v in table.axes.items()},
        "cells": len(table),
        "refine_passes": table.meta["refine_passes"],
        "refine_capped": table.meta["refine_capped"],
        "invariants": len(rep.checked),
        "violations": {k: v for k, v in rep.counts().items() if v},
        "violating_cells": len(rep.cells()),
        "regions": {n: _ranges(rep.violations, n, table.inputs)
                    for n, c in rep.counts().items() if c},
    }


def _through_wall(table):
    """Largest fraction of intact at d = t, and the z range of positive cells, per method."""
    out = {}
    for key, (col, intact) in cc.METHODS.items():
        rows = [r for r in table if r["d_t"] == 1.0]
        pos = [r for r in rows if r[col] > cc.ZERO_FRACTION * r[intact]]
        out[col] = {
            "cells_at_d_eq_t": len(rows),
            "positive_cells": len(pos),
            "max_fraction_of_intact": max((r[col] / r[intact] for r in pos), default=0.0),
            "min_fraction_of_intact": min((r[col] / r[intact] for r in pos), default=0.0),
            "z_range_positive": ([min(r["z"] for r in pos), max(r["z"] for r in pos)]
                                 if pos else None),
        }
    return out


def _random_points(table, n, seed):
    rng = random.Random(seed)
    ax = table.axes
    grades = ax["smys_psi"]
    pts = []
    for _ in range(n):
        p = {
            "d_t": rng.uniform(0.0, 0.8),
            "L_ratio": math.exp(rng.uniform(math.log(ax["L_ratio"][0]), math.log(ax["L_ratio"][-1]))),
            "D_t": math.exp(rng.uniform(math.log(ax["D_t"][0]), math.log(ax["D_t"][-1]))),
            "D_in": rng.uniform(ax["D_in"][0], ax["D_in"][-1]),
            "smys_psi": rng.choice(grades),
        }
        pts.append(p)
    return pts


def _errors(table, pts, cols):
    errs = {c: [] for c in cols}
    for p in pts:
        lr = lookup(table, p, cols)
        if not lr.trusted:
            continue
        d = cc.cell(**p)
        for c in cols:
            if d[c] > 0:
                errs[c].append(abs(lr.values[c] / d[c] - 1.0))
    out = {}
    for c, e in errs.items():
        e.sort()
        out[c] = {"points": len(e), "median": e[len(e) // 2], "p99": e[int(0.99 * (len(e) - 1))],
                  "max": e[-1]}
    return out


def _timing(table, ratio, n=2000, seed=27):
    pts = _random_points(table, n, seed)
    t0 = time.perf_counter()
    for p in pts:
        lookup(table, p, list(TIMED))
    t_lookup = (time.perf_counter() - t0) / n
    t0 = time.perf_counter()
    for p in pts:
        cc.cell(**p)
    t_direct = (time.perf_counter() - t0) / n
    rpts = [dict(p, **cc.RATIO_SLICE) for p in pts]
    return {
        "points": n,
        "lookup_us": t_lookup * 1e6,
        "direct_cell_us": t_direct * 1e6,
        "full_table_rel_error": _errors(table, pts, list(TIMED)),
        "ratio_table_rel_error": _errors(ratio, rpts, list(cc.RATIOS)),
    }


def main(argv=None):
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--out", default=str(ROOT / "reports" / "lookup" / "corroded_capacity"))
    ap.add_argument("--docs", default=str(ROOT / "docs" / "lookup" / "corroded_capacity"))
    ap.add_argument("--max-cells", type=int, default=600_000)
    args = ap.parse_args(argv)
    out, docs = Path(args.out), Path(args.docs)
    out.mkdir(parents=True, exist_ok=True)
    docs.mkdir(parents=True, exist_ok=True)

    t0 = time.perf_counter()
    base = cc.build_table(refine=False)
    t_base = time.perf_counter() - t0
    t0 = time.perf_counter()
    table = cc.build_table(max_cells=args.max_cells)
    t_build = time.perf_counter() - t0
    t0 = time.perf_counter()
    ratio = cc.build_ratio_table()
    t_ratio = time.perf_counter() - t0

    paths = save(table, out / "corroded_capacity_table")
    rpaths = save(ratio, out / "corroded_capacity_ratio_table")
    _, base_doc = _report(base, "base")
    rep, full_doc = _report(table, "full")
    rrep, ratio_doc = _report(ratio, "ratio")
    for name, r in (("violations", rep), ("ratio_violations", rrep)):
        (out / f"{name}.json").write_text(
            json.dumps([v.__dict__ for v in r.violations], indent=0, default=str),
            encoding="utf-8")
    base_doc["build_seconds"] = t_base
    full_doc["build_seconds"] = t_build
    full_doc["file_bytes"] = {k: Path(p).stat().st_size for k, p in paths.items()}
    ratio_doc["build_seconds"] = t_ratio
    ratio_doc["file_bytes"] = {k: Path(p).stat().st_size for k, p in rpaths.items()}

    capture = json.loads((docs / "deckhand_capture.json").read_text(encoding="utf-8"))
    tool = cc.tool_check(capture["cases"])
    probes = cc.run_range_probes()
    summary = {
        "fixed": {k: v for k, v in table.meta.items()
                  if k not in ("cells", "function_calls", "build_seconds", "refine_passes",
                               "refine_capped", "max_cells")},
        "total_cells": len(table) + len(ratio),
        "base_grid": base_doc,
        "full_table": full_doc,
        "ratio_table": ratio_doc,
        "through_wall": _through_wall(table),
        "hand_cells": [dict(c, **{k: cc.cell(**c)[k] for k in HAND_KEYS}) for c in HAND_CELLS],
        "spread_example": spread(
            table, {"d_t": 0.45, "L_ratio": 2.5, "D_t": 36.0, "D_in": 24.0, "smys_psi": 65_000.0},
            "mb31g_pf_psi", hold=("smys_psi", "D_in")),
        "timing": _timing(table, ratio),
        "tool_check": {k: tool[k] for k in ("cases", "values_compared", "max_rel_difference")}
        | {"mismatches": len(tool["mismatches"]),
           "tool_refused": sum(1 for c in capture["cases"] if c.get("refused")),
           "website_commit": capture["website_commit"]},
        "range_probes": {
            "probes": len(cc.range_probes()),
            "calls": len(probes),
            "unexpected": [p for p in probes if p["expected"] != p["got"]],
        },
        "numpy_max_rel_difference": cc.numpy_probe(),
    }
    _write(docs / "summary.json", summary)
    for name, d in (("full", full_doc), ("ratio", ratio_doc)):
        print(name, d["cells"], d["axes"], d["refine_passes"], d["refine_capped"],
              round(d["build_seconds"], 1), "s", d["violating_cells"], d["violations"])
    print(json.dumps(summary["timing"], indent=1))
    print(json.dumps(summary["through_wall"], indent=1))
    return 0


def _write(path: Path, doc: dict) -> None:
    with open(path, "w", encoding="utf-8", newline="\n") as fh:
        fh.write(json.dumps(doc, indent=1, default=float) + "\n")


if __name__ == "__main__":
    raise SystemExit(main())
