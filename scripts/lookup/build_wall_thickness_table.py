#!/usr/bin/env python
"""Build the pressure-containment wall thickness lookup tables and check their invariants.

Usage:
    python scripts/lookup/build_wall_thickness_table.py [--out reports/lookup/wall_thickness]
        [--docs docs/lookup/wall_thickness] [--max-cells 40000]

Writes each table (CSV, Parquet when pyarrow imports, meta JSON) and the full
violation list to ``--out`` (ignored by git), and ``summary.json`` to ``--docs``.
"""

from __future__ import annotations

import argparse
import json
import random
import statistics
import sys
import time
import warnings
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "src"))

from digitalmodel.lookup import check, lookup, save  # noqa: E402
from digitalmodel.lookup import wall_thickness as wt  # noqa: E402


def _code(name):
    return "dnv" if name.startswith("dnv") else name


def _flag(name):
    return "half_D" if name.startswith("dnv") else "refused"


def _region(table, violations, name):
    cells = [v.cells[0] for v in violations if v.invariant == name]
    if not cells:
        return {"count": 0}
    rows = [table[table.index[table.key(c)]] for c in cells]
    out = {"count": len(rows)}
    for a in table.inputs:
        out[a] = sorted({r[a] for r in rows})
    out["with_ca_0"] = sum(1 for r in rows if r["ca_mm"] == 0.0)
    out["with_ca_0_and_derating_0"] = sum(
        1 for r in rows if r["ca_mm"] == 0.0 and r.get("derating_mpa", 0.0) == 0.0)
    if "fab_pct" in table.inputs:
        out["with_ca_0_and_fab_0"] = sum(
            1 for r in rows if r["ca_mm"] == 0.0 and r["fab_pct"] == 0.0)
    out["max_t_over_D"] = max(r["t_over_D"] for r in rows)
    return out


def _sample_point(table, rng):
    pt = {}
    for a in table.inputs:
        lo, hi = table.axes[a][0], table.axes[a][-1]
        if a in ("p_mpa", "d_mm"):
            pt[a] = lo * (hi / lo) ** rng.random()
        else:
            pt[a] = rng.uniform(lo, hi)
    return pt


def _accuracy(name, table, n=1000, seed=5):
    """Lookup against the direct call at random points away from flag boundaries."""
    rng = random.Random(seed)
    code, flag = _code(name), _flag(name)
    col = "t_mm" if code == "dnv" else "nominal_mm"
    cell = wt.dnv_cell if code == "dnv" else wt.b31_cell
    fixed = dict(table.fixed)
    pts = [_sample_point(table, rng) for _ in range(n)]
    t0 = time.perf_counter()
    res = [lookup(table, p, [col]) for p in pts]
    t_lookup = (time.perf_counter() - t0) / n
    t0 = time.perf_counter()
    direct = [cell(**p, **fixed) for p in pts]
    t_direct = (time.perf_counter() - t0) / n
    errs = []
    for lr, d in zip(res, direct):
        if lr.trusted and not lr.flags.get(flag) and not d[flag]:
            errs.append(abs(lr.values[col] / d[col] - 1.0))
    return {
        "points": n,
        "lookup_us": t_lookup * 1e6,
        "direct_call_us": t_direct * 1e6,
        **_error_stats(errs),
    }


def _error_stats(errs):
    """Median (mean of the two central values for an even count), p99 and max."""
    errs = sorted(errs)
    return {
        "trusted_points": len(errs),
        "rel_error_median": statistics.median(errs) if errs else None,
        "rel_error_p99": errs[int(0.99 * (len(errs) - 1))] if errs else None,
        "rel_error_max": errs[-1] if errs else None,
    }


def main(argv=None):
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--out", default=str(ROOT / "reports" / "lookup" / "wall_thickness"))
    ap.add_argument("--docs", default=str(ROOT / "docs" / "lookup" / "wall_thickness"))
    ap.add_argument("--max-cells", type=int, default=40_000)
    args = ap.parse_args(argv)
    warnings.simplefilter("ignore")
    out, docs = Path(args.out), Path(args.docs)
    out.mkdir(parents=True, exist_ok=True)
    docs.mkdir(parents=True, exist_ok=True)

    t0 = time.perf_counter()
    base = wt.build_all(refine=False)
    t_base = time.perf_counter() - t0
    t0 = time.perf_counter()
    tables = wt.build_all(max_cells=args.max_cells)
    t_build = time.perf_counter() - t0

    summary = {"tables": {}, "base_seconds": t_base, "build_seconds": t_build}
    all_violations = []
    for name, table in tables.items():
        code = _code(name)
        rep = check(table, wt.wall_invariants(code, table.inputs))
        base_rep = check(base[name], wt.wall_invariants(code, base[name].inputs))
        paths = save(table, out / f"{name}_table")
        all_violations += [dict(v.__dict__, table=name) for v in rep.violations]
        summary["tables"][name] = {
            "function": table.meta["function"],
            "fixed": table.fixed,
            "base_cells": len(base[name]),
            "base_violations": {k: c for k, c in base_rep.counts().items() if c},
            "axes": {a: len(v) for a, v in table.axes.items()},
            "axis_range": {a: [v[0], v[-1]] for a, v in table.axes.items()},
            "cells": len(table),
            "refine_passes": table.meta["refine_passes"],
            "refine_capped": table.meta["refine_capped"],
            "flagged_cells": sum(1 for r in table if r[_flag(name)]),
            **({"round_trips_run": len(table) - wt.round_trip_skipped(table),
                "round_trips_skipped": wt.round_trip_skipped(table)}
               if code == "dnv" else {}),
            "invariants_checked": rep.checked,
            "violations": {k: c for k, c in rep.counts().items() if c},
            "violating_cells": len(rep.cells()),
            "regions": {k: _region(table, rep.violations, k)
                        for k, c in rep.counts().items() if c},
            "file_bytes": {k: Path(p).stat().st_size for k, p in paths.items()},
            "accuracy": _accuracy(name, table),
        }
    order, n_pairs = wt.check_class_ordering(tables)
    summary["dnv_class_ordering"] = {"pairs_checked": n_pairs, "violations": len(order)}
    all_violations += [dict(v.__dict__, table="dnv classes") for v in order]
    summary["total_cells"] = sum(len(t) for t in tables.values())
    summary["total_violating_cells"] = sum(
        s["violating_cells"] for s in summary["tables"].values())
    dnv = [s for s in summary["tables"].values() if "round_trips_run" in s]
    summary["dnv_round_trips_run"] = sum(s["round_trips_run"] for s in dnv)
    summary["dnv_round_trips_skipped"] = sum(s["round_trips_skipped"] for s in dnv)
    (out / "violations.json").write_text(
        json.dumps(all_violations, indent=0, default=str), encoding="utf-8")
    (docs / "summary.json").write_text(
        json.dumps(summary, indent=1, default=float) + "\n", encoding="utf-8", newline="\n")
    print(json.dumps(summary, indent=1, default=float))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
