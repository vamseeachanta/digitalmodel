#!/usr/bin/env python
"""Build the propagating buckle and buckle arrestor lookup table.

Usage:
    python scripts/lookup/build_f101_propagation_table.py [--out reports/lookup/f101_propagation]
        [--docs docs/lookup/f101_propagation] [--max-cells 150000]

Writes the table (CSV, Parquet when pyarrow imports, meta JSON) and the full
violation list to ``--out`` (ignored by git), and ``summary.json`` to ``--docs``.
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

from digitalmodel.code_checks import dnv_os_f101 as cc  # noqa: E402
from digitalmodel.lookup import f101_propagation as fp  # noqa: E402
from digitalmodel.lookup.invariants import check  # noqa: E402
from digitalmodel.lookup.table import lookup, save, spread  # noqa: E402
from digitalmodel.subsea.pipeline import pipeline_pressure as pp  # noqa: E402

#: Cells checked by hand in docs/lookup/f101_propagation/README.md.
HAND_CELLS = [
    {"D_t": 20.0, "smys_mpa": 450.0, "alpha_fab": 1.0, "depth_m": 1000.0},
    {"D_t": 30.0, "smys_mpa": 360.0, "alpha_fab": 0.93, "depth_m": 150.0},
    {"D_t": 45.0, "smys_mpa": 555.0, "alpha_fab": 0.85, "depth_m": 500.0},
    {"D_t": 15.0, "smys_mpa": 245.0, "alpha_fab": 1.0, "depth_m": 2000.0},
    {"D_t": 12.0, "smys_mpa": 450.0, "alpha_fab": 0.85, "depth_m": 4000.0},
    {"D_t": 6.0, "smys_mpa": 450.0, "alpha_fab": 1.0, "depth_m": 0.0},
]
HAND_KEYS = ("t_m", "p_e_mpa", "p_pr_mpa", "p_pr_design_mpa", "util", "dnv_arrestor_depth_m",
             "p_c_mpa", "api_p_p_mpa", "api_util", "api_arrestor_depth_m",
             "dnv_arrestor_needed", "api_arrestor_needed")


def _ranges(violations, name, axes):
    cells = [c for v in violations if v.invariant == name for c in v.cells]
    out = {"count": sum(1 for v in violations if v.invariant == name), "cells": len(cells)}
    for a in axes:
        out[a] = [min(c[a] for c in cells), max(c[a] for c in cells)]
    return out


def crossings():
    """D/t below which propagation exceeds collapse, per SMYS and alpha_fab (bisection)."""
    out = []
    for smys in (245.0, 360.0, 450.0, 555.0):
        for af in (0.85, 0.93, 1.0):
            dnv = fp.dt_below_crossing(lambda x: fp.cell(x, smys, af, 0.0)["ppr_over_pc"])
            api = fp.dt_below_crossing(lambda x: fp.cell(x, smys, af, 0.0)["api_pp_over_pc"])
            out.append({"smys_mpa": smys, "alpha_fab": af, "dnv_D_t": dnv, "api_D_t": api})
    return out


def _time_lookups(table, n=2000, seed=16):
    rng = random.Random(seed)
    lo = {a: v[0] for a, v in table.axes.items()}
    hi = {a: v[-1] for a, v in table.axes.items()}
    pts = []
    for _ in range(n):
        p = {a: rng.uniform(lo[a], hi[a]) for a in table.inputs}
        p["D_t"] = math.exp(rng.uniform(math.log(lo["D_t"]), math.log(hi["D_t"])))
        pts.append(p)
    cols = ["p_pr_mpa", "util", "api_p_p_mpa", "api_util"]
    t0 = time.perf_counter()
    for p in pts:
        lookup(table, p, cols)
    t_lookup = (time.perf_counter() - t0) / n
    t0 = time.perf_counter()
    direct = [fp.cell(**p) for p in pts]
    t_direct = (time.perf_counter() - t0) / n
    errs = {c: [] for c in cols}
    for p, d in zip(pts, direct):
        lr = lookup(table, p, cols)
        for c in cols:
            if d[c] != 0.0:
                errs[c].append(abs(lr.values[c] / d[c] - 1.0))
    out = {"points": n, "lookup_us": t_lookup * 1e6, "direct_call_us": t_direct * 1e6}
    for c, e in errs.items():
        e.sort()
        out[f"rel_error_{c}_median"] = e[len(e) // 2]
        out[f"rel_error_{c}_p99"] = e[int(0.99 * (len(e) - 1))]
        out[f"rel_error_{c}_max"] = e[-1]
    return out


def _arrestor_depth_slice(base):
    """Base-grid DNV and API arrestor depths (m), seamless, by D/t and SMYS."""
    out = []
    for dt in fp.axes()["D_t"]:
        line = {"D_t": dt}
        for s in fp.axes()["smys_mpa"]:
            r = base[base.index[base.key({"D_t": dt, "smys_mpa": s, "alpha_fab": 1.0,
                                          "depth_m": 0.0})]]
            line[f"dnv_{s:g}"] = round(r["dnv_arrestor_depth_m"], 1)
            line[f"api_{s:g}"] = round(r["api_arrestor_depth_m"], 1)
        out.append(line)
    return out


def main(argv=None):
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--out", default=str(ROOT / "reports" / "lookup" / "f101_propagation"))
    ap.add_argument("--docs", default=str(ROOT / "docs" / "lookup" / "f101_propagation"))
    ap.add_argument("--max-cells", type=int, default=150_000)
    args = ap.parse_args(argv)
    out, docs = Path(args.out), Path(args.docs)
    out.mkdir(parents=True, exist_ok=True)
    docs.mkdir(parents=True, exist_ok=True)

    t0 = time.perf_counter()
    base = fp.build_table(refine=False)
    t_base = time.perf_counter() - t0
    t0 = time.perf_counter()
    table = fp.build_table(max_cells=args.max_cells)
    t_build = time.perf_counter() - t0
    paths = save(table, out / "f101_propagation_table")
    report = check(table, fp.invariants())
    base_report = check(base, fp.invariants())
    (out / "violations.json").write_text(
        json.dumps([v.__dict__ for v in report.violations], indent=0, default=str),
        encoding="utf-8",
    )
    in_range = [r for r in table if r["in_dnv_dt_range"]]
    hand_rows = [dict(c, **{k: fp.cell(**c)[k] for k in HAND_KEYS}) for c in HAND_CELLS]
    summary = {
        "fixed": {k: v for k, v in table.meta.items()
                  if k not in ("cells", "function_calls", "build_seconds")},
        "base_grid": {
            "axes": {k: len(v) for k, v in base.axes.items()},
            "cells": len(base),
            "build_seconds": t_base,
            "violations": base_report.counts(),
            "violating_cells": len(base_report.cells()),
        },
        "refined_grid": {
            "axes": {k: len(v) for k, v in table.axes.items()},
            "axis_ranges": {k: [v[0], v[-1]] for k, v in table.axes.items()},
            "cells": len(table),
            "refine_passes": table.meta["refine_passes"],
            "refine_capped": table.meta["refine_capped"],
            "build_seconds": t_build,
            "file_bytes": {k: Path(p).stat().st_size for k, p in paths.items()},
            "violations": report.counts(),
            "violating_cells": len(report.cells()),
            "regions": {n: _ranges(report.violations, n, table.inputs)
                        for n, c in report.counts().items() if c},
            "cells_in_dnv_dt_range": len(in_range),
            "violating_cells_in_dnv_dt_range": sum(
                1 for c in report.cells() if fp.DT_RANGE[0] < c["D_t"] < fp.DT_RANGE[1]),
            "dnv_arrestor_needed_cells": sum(1 for r in table if r["dnv_arrestor_needed"]),
            "api_arrestor_needed_cells": sum(1 for r in table if r["api_arrestor_needed"]),
            "flag_disagree_dnv_api_cells": sum(
                1 for r in table if r["dnv_arrestor_needed"] != r["api_arrestor_needed"]),
            "max_ppr_over_pc_in_dnv_dt_range": max(r["ppr_over_pc"] for r in in_range),
        },
        "crossings": crossings(),
        "hand_cells": hand_rows,
        "arrestor_depth_slice_seamless": _arrestor_depth_slice(base),
        "spread_example": spread(
            table, {"D_t": 27.0, "smys_mpa": 450.0, "alpha_fab": 1.0, "depth_m": 700.0},
            "util", hold=("smys_mpa", "alpha_fab")),
        "timing": _time_lookups(table),
        "minimum_ovality": cc.MINIMUM_OVALITY,
        "api_arrestor_factor": pp.FP_ARRESTOR,
    }
    _write(docs / "summary.json", summary)
    rg = summary["refined_grid"]
    print(rg["cells"], rg["axes"], rg["refine_passes"], rg["refine_capped"],
          round(t_build, 1), "s", rg["violating_cells"],
          {k: v for k, v in rg["violations"].items() if v})
    print(json.dumps(summary["timing"], indent=1))
    return 0


def _write(path: Path, doc: dict) -> None:
    with open(path, "w", encoding="utf-8", newline="\n") as fh:
        fh.write(json.dumps(doc, indent=1, default=float) + "\n")


if __name__ == "__main__":
    raise SystemExit(main())
