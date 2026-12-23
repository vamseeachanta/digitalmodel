#!/usr/bin/env python
"""Build the DNV-RP-C203 S-N fatigue life lookup tables and check their invariants.

Usage:
    python scripts/lookup/build_sn_c203_table.py [--out reports/lookup/sn_c203]
        [--docs docs/lookup/sn_c203] [--max-cells 20000] [--workers 6]

One table per curve class (14). Writes each table (CSV, Parquet when pyarrow
imports, meta JSON) and the full violation list to ``--out`` (ignored by git),
and ``summary.json`` to ``--docs``.
"""

from __future__ import annotations

import argparse
import json
import math
import random
import sys
import time
import warnings
from concurrent.futures import ProcessPoolExecutor
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "src"))

from digitalmodel.lookup import check, save  # noqa: E402
from digitalmodel.lookup import sn_c203 as sn  # noqa: E402


def _region(violations, table, name):
    rows = [table[table.index[table.key(c)]] for v in violations if v.invariant == name for c in v.cells]
    if not rows:
        return {"count": 0}
    refused = {k: sum(1 for r in rows if r[f"refused_{k}"]) for k in sn.ENV_KEYS.values()}
    return {
        "count": sum(1 for v in violations if v.invariant == name),
        "cells": len(rows),
        "hot_spot_stress_mpa": [min(r["hot_spot_stress"] for r in rows), max(r["hot_spot_stress"] for r in rows)],
        "applied_stress_mpa": [min(r["applied_stress"] for r in rows), max(r["applied_stress"] for r in rows)],
        "thickness_mm": [min(r["thickness_mm"] for r in rows), max(r["thickness_mm"] for r in rows)],
        "cells_refused_by_module": refused,
        "max_ratio": max(v.values[1] / v.values[0] if "non-increasing" in name else v.values[0] / v.values[1]
                         for v in violations if v.invariant == name),
    }


def _knee_steps(cls):
    """N just below and at the knee stress (SCF 1, t 25 mm), per bilinear environment."""
    p = sn.boundary_probes(cls)
    out = {}
    for key in ("air", "cp"):
        at = sn.sn_cell(p[f"knee_{key}"], 25.0, 1.0, weld_class=cls)[f"N_{key}"]
        below = sn.sn_cell(p[f"knee_{key}_below"], 25.0, 1.0, weld_class=cls)[f"N_{key}"]
        out[key] = {"knee_stress_mpa": p[f"knee_{key}"], "N_at_knee": at, "N_just_below": below,
                    "rise_with_stress_pct": 100.0 * (at / below - 1.0)}
    return out


def _benchmark_classes(loaded):
    """Classes to sample: the loaded ones, in CLASSES order (so a full run draws the same points)."""
    return [c for c in sn.CLASSES if c in set(loaded)]


def _time_lookups(tables, n=600, seed=169):
    rng = random.Random(seed)
    classes = _benchmark_classes(tables)
    pts = []
    for _ in range(n):
        pts.append((rng.choice(classes), rng.choice(sn.ENVIRONMENTS), 10 ** rng.uniform(0.0, 3.0),
                    10 ** rng.uniform(math.log10(3.0), math.log10(200.0)), rng.uniform(1.0, 5.0)))
    t0 = time.perf_counter()
    looked = [sn.sn_lookup(tables, *p) for p in pts]
    t_lookup = (time.perf_counter() - t0) / n
    t0 = time.perf_counter()
    direct = [sn.sn_cell(p[2], p[3], p[4], weld_class=p[0]) for p in pts]
    t_direct = (time.perf_counter() - t0) / n
    errs = []
    for p, lr, d in zip(pts, looked, direct):
        if lr["trusted"]:
            errs.append(abs(lr["log10_N"] - d[f"log10_N_{sn.ENV_KEYS[p[1]]}"]))
    errs.sort()
    return {
        "points": n,
        "lookup_us": t_lookup * 1e6,
        "direct_call_us": t_direct * 1e6,
        "trusted_points": len(errs),
        "abs_error_log10_N_median": errs[len(errs) // 2] if errs else None,
        "abs_error_log10_N_p99": errs[int(0.99 * (len(errs) - 1))] if errs else None,
        "abs_error_log10_N_max": errs[-1] if errs else None,
    }


def _build_one(args):
    cls, max_cells, out = args
    warnings.simplefilter("ignore")
    t0 = time.perf_counter()
    base = sn.build_table(cls, refine=False)
    t_base = time.perf_counter() - t0
    t0 = time.perf_counter()
    table = sn.build_table(cls, max_cells=max_cells)
    t_build = time.perf_counter() - t0
    paths = save(table, Path(out) / f"sn_c203_{cls}")
    rep = check(table, sn.sn_invariants())
    base_rep = check(base, sn.sn_invariants())
    return cls, {
        "base_grid": {"axes": {k: len(v) for k, v in base.axes.items()}, "cells": len(base),
                      "build_seconds": t_base, "violations": base_rep.counts(),
                      "violating_cells": len(base_rep.cells())},
        "refined_grid": {"axes": {k: len(v) for k, v in table.axes.items()}, "cells": len(table),
                         "refine_passes": table.meta["refine_passes"],
                         "refine_capped": table.meta["refine_capped"], "build_seconds": t_build,
                         "file_bytes": {k: Path(p).stat().st_size for k, p in paths.items()},
                         "violations": rep.counts(), "violating_cells": len(rep.cells()),
                         "regions": {name: _region(rep.violations, table, name)
                                     for name, c in rep.counts().items() if c}},
        "boundary_probes_mpa": sn.boundary_probes(cls),
        "knee_steps": _knee_steps(cls),
        "thickness_exponent_k": table.meta["thickness_exponent_k"],
    }, [dict(v.__dict__, weld_class=cls) for v in rep.violations]


def main(argv=None):
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--out", default=str(ROOT / "reports" / "lookup" / "sn_c203"))
    ap.add_argument("--docs", default=str(ROOT / "docs" / "lookup" / "sn_c203"))
    ap.add_argument("--max-cells", type=int, default=20_000)
    ap.add_argument("--workers", type=int, default=6)
    ap.add_argument("--classes", nargs="*", default=list(sn.CLASSES), type=str.upper)
    args = ap.parse_args(argv)
    warnings.simplefilter("ignore")
    out, docs = Path(args.out), Path(args.docs)
    out.mkdir(parents=True, exist_ok=True)
    docs.mkdir(parents=True, exist_ok=True)

    t0 = time.perf_counter()
    jobs = [(c, args.max_cells, str(out)) for c in args.classes]
    per_class, violations = {}, []
    with ProcessPoolExecutor(max_workers=args.workers) as ex:
        for cls, doc, viol in ex.map(_build_one, jobs):
            per_class[cls] = doc
            violations.extend(viol)
            print(f"{cls}: {doc['refined_grid']['cells']} cells, "
                  f"{doc['refined_grid']['violating_cells']} violating", flush=True)
    wall = time.perf_counter() - t0
    (out / "violations.json").write_text(json.dumps(violations, indent=0, default=str) + "\n",
                                         encoding="utf-8", newline="\n")

    from digitalmodel.lookup.table import read_csv

    tables = {c: read_csv(out / f"sn_c203_{c}.csv") for c in args.classes}
    names = [inv.name for inv in sn.sn_invariants()]
    totals = {n: sum(d["refined_grid"]["violations"].get(n, 0) for d in per_class.values()) for n in names}
    summary = {
        "function": "digitalmodel.fatigue.weld_fatigue_quickcheck.weld_fatigue_quickcheck",
        "edition": "DNV-RP-C203 (October 2011), values in digitalmodel.fatigue.c203_sn_tables",
        "fixed": {"n_design_cycles": sn.N_DESIGN, "screen_floor_cycles": sn.SCREEN_FLOOR_CYCLES,
                  "t_ref_mm": sn.T_REF_MM, "design_life_years": 1.0, "block_years": 1.0,
                  "allowable_damage": 1.0},
        "base_axes": {"stress_range": list(sn.STRESS_AXIS), "thickness_mm": list(sn.THICKNESS_AXIS),
                      "scf": list(sn.SCF_AXIS)},
        "max_cells_per_class": args.max_cells,
        "cells": sum(d["refined_grid"]["cells"] for d in per_class.values()),
        "base_cells": sum(d["base_grid"]["cells"] for d in per_class.values()),
        "violation_totals": totals,
        "violating_cells": sum(d["refined_grid"]["violating_cells"] for d in per_class.values()),
        "build_wall_seconds": wall,
        "lookup_timing": _time_lookups(tables),
        "classes": per_class,
    }
    (docs / "summary.json").write_text(json.dumps(summary, indent=1, default=str) + "\n", encoding="utf-8", newline="\n")
    print(json.dumps({k: summary[k] for k in ("cells", "base_cells", "violation_totals", "violating_cells",
                                               "build_wall_seconds", "lookup_timing")}, indent=1))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
