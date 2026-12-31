#!/usr/bin/env python
"""Build the ovality collapse lookup table (pilot P14).

Usage:
    python scripts/lookup/build_ovality_collapse_table.py [--out reports/lookup/ovality_collapse]
        [--docs docs/lookup/ovality_collapse] [--max-cells 200000]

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
import warnings
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "src"))

from digitalmodel.common.limits import within_limit  # noqa: E402
from digitalmodel.lookup import check, lookup, save, spread  # noqa: E402
from digitalmodel.lookup import ovality_collapse as oc  # noqa: E402

#: Cells checked by hand in docs/lookup/ovality_collapse/README.md.
HAND_CELLS = [
    {"D_t": 20.0, "ovality": 0.01, "smys_mpa": 450.0, "alpha_fab": 1.0},
    {"D_t": 30.0, "ovality": 0.02, "smys_mpa": 360.0, "alpha_fab": 0.93},
    {"D_t": 45.0, "ovality": 0.005, "smys_mpa": 485.0, "alpha_fab": 0.85},
    {"D_t": 12.0, "ovality": 0.03, "smys_mpa": 555.0, "alpha_fab": 1.0},
    {"D_t": 60.0, "ovality": 0.0, "smys_mpa": 245.0, "alpha_fab": 0.93},
]
HAND_KEYS = ("p_el_mpa", "p_p_mpa", "p_c_mpa", "p_c_round_mpa", "p_c_floor_mpa", "knockdown",
             "p_c_check_mpa", "p_allow_normal_mpa", "api_p_c_mpa", "api_g",
             "api_p_allow_seamless_mpa", "p_c_6009_mpa")
LOOKUP_COLUMNS = ("p_c_mpa", "knockdown", "p_allow_normal_mpa", "api_p_allow_seamless_mpa")


def _ranges(violations, name, axes):
    cells = [c for v in violations if v.invariant == name for c in v.cells]
    out = {"count": sum(1 for v in violations if v.invariant == name), "cells": len(cells)}
    for a in axes:
        out[a] = [min(c[a] for c in cells), max(c[a] for c in cells)]
    return out


def _time_lookups(table, n=2000, seed=21):
    if type(n) is not int or n <= 0:
        raise ValueError("n must be a positive integer")
    rng = random.Random(seed)
    lo = {a: v[0] for a, v in table.axes.items()}
    hi = {a: v[-1] for a, v in table.axes.items()}
    pts = []
    for _ in range(n):
        p = {a: rng.uniform(lo[a], hi[a]) for a in table.inputs}
        p["D_t"] = math.exp(rng.uniform(math.log(lo["D_t"]), math.log(hi["D_t"])))
        pts.append(p)
    t0 = time.perf_counter()
    for p in pts:
        lookup(table, p, ["p_c_mpa"])
    t_lookup = (time.perf_counter() - t0) / n
    t0 = time.perf_counter()
    direct = [oc.cell(**p) for p in pts]
    t_direct = (time.perf_counter() - t0) / n
    out = {"points": n, "lookup_us": t_lookup * 1e6, "direct_cell_us": t_direct * 1e6}
    for c in LOOKUP_COLUMNS:
        e = sorted(abs(lookup(table, p, [c]).values[c] / d[c] - 1.0) for p, d in zip(pts, direct))
        out[f"rel_error_{c}_median"] = e[len(e) // 2]
        out[f"rel_error_{c}_p99"] = e[int(0.99 * (len(e) - 1))]
        out[f"rel_error_{c}_max"] = e[-1]
    return out


def _slice(table, col, fixed, rows_axis, cols_axis):
    out = []
    for rv in oc.axes()[rows_axis]:
        line = {rows_axis: rv}
        for cv in oc.axes()[cols_axis]:
            key = dict(fixed, **{rows_axis: rv, cols_axis: cv})
            line[f"{cv:g}"] = round(table[table.index[table.key(key)]][col], 4)
        out.append(line)
    return out


def _fab_overstatement(table):
    """Largest ratio of the design check's p_c to the characteristic at the cell's alpha_fab."""
    worst = None
    for r in table:
        x = r["p_c_check_mpa"] / r["p_c_floor_mpa"]
        if worst is None or x > worst[0]:
            worst = (x, table.inputs_of(r))
    flips = [r for r in table if r["pass_normal"]
             and not within_limit(r["p_water_mpa"], r["p_c_floor_mpa"] / (1.15 * 1.14))]
    return {"max_ratio": worst[0], "at": worst[1],
            "normal_class_pass_where_alpha_fab_fails_at_design_depth": len(flips)}


def main(argv=None):
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--out", default=str(ROOT / "reports" / "lookup" / "ovality_collapse"))
    ap.add_argument("--docs", default=str(ROOT / "docs" / "lookup" / "ovality_collapse"))
    ap.add_argument("--max-cells", type=int, default=200_000)
    args = ap.parse_args(argv)
    warnings.simplefilter("ignore")
    out, docs = Path(args.out), Path(args.docs)
    out.mkdir(parents=True, exist_ok=True)
    docs.mkdir(parents=True, exist_ok=True)

    t0 = time.perf_counter()
    base = oc.build_table(refine=False)
    t_base = time.perf_counter() - t0
    t0 = time.perf_counter()
    table = oc.build_table(max_cells=args.max_cells)
    t_build = time.perf_counter() - t0
    paths = save(table, out / "ovality_collapse_table")
    report = check(table, oc.invariants())
    base_report = check(base, oc.invariants())
    (out / "violations.json").write_text(
        json.dumps([v.__dict__ for v in report.violations], indent=0, default=str),
        encoding="utf-8")

    zero = oc.zero_ovality_rows(table)
    zero_char = max(abs(r["p_c_mpa"] / min(r["p_el_mpa"], r["p_p_mpa"]) - 1.0) for r in zero)
    floor_rel = max(abs(r["p_c_floor_mpa"] / r["p_c_6009_mpa"] - 1.0) for r in table)
    seamless_zero = [r for r in zero if r["alpha_fab"] == 1.0]
    check_rel_seamless = max(abs(r["p_c_check_mpa"] / r["p_c_6009_mpa"] - 1.0)
                             for r in seamless_zero)
    hand_rows = [dict(c, **{k: oc.cell(**c)[k] for k in HAND_KEYS}) for c in HAND_CELLS]
    broken = {n: c for n, c in report.counts().items() if c}
    summary = {
        "fixed": {k: v for k, v in table.meta.items()
                  if k not in ("cells", "function_calls", "build_seconds")},
        "base_grid": {
            "axes": {k: len(v) for k, v in base.axes.items()},
            "cells": len(base),
            "build_seconds": t_base,
            "violations": {n: c for n, c in base_report.counts().items() if c},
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
            "invariants_checked": len(report.checked),
            "violations": broken,
            "violating_cells": len(report.cells()),
            "regions": {n: _ranges(report.violations, n, table.inputs) for n in broken},
            "known_causes": {n: oc.known_cause(n) for n in broken},
        },
        "zero_ovality": {
            "cells": len(zero),
            "max_rel_characteristic_vs_min_pel_pp": zero_char,
            "max_rel_check_vs_6009_seamless": check_rel_seamless,
            "max_rel_check_vs_6009_all": max(abs(r["p_c_check_mpa"] / r["p_c_6009_mpa"] - 1.0)
                                             for r in zero),
        },
        "max_rel_floor_vs_6009_all_cells": floor_rel,
        "design_check_fabrication_factor": _fab_overstatement(table),
        "hand_cells": hand_rows,
        "slices": {
            "knockdown_X65_seamless_by_D_t_and_ovality": _slice(
                base, "knockdown", {"smys_mpa": 450.0, "alpha_fab": 1.0}, "D_t", "ovality"),
            "p_c_mpa_X65_seamless_by_D_t_and_ovality": _slice(
                base, "p_c_mpa", {"smys_mpa": 450.0, "alpha_fab": 1.0}, "D_t", "ovality"),
        },
        "spread_example": spread(
            table, {"D_t": 27.0, "ovality": 0.012, "smys_mpa": 450.0, "alpha_fab": 1.0},
            "p_c_mpa", hold=("smys_mpa", "alpha_fab")),
        "timing": _time_lookups(table),
    }
    (docs / "summary.json").write_text(
        json.dumps(summary, indent=1, default=float) + "\n", encoding="utf-8", newline="\n")
    print(json.dumps({k: summary[k] for k in ("base_grid", "zero_ovality",
                                               "max_rel_floor_vs_6009_all_cells",
                                               "design_check_fabrication_factor", "timing")},
                     indent=1, default=float))
    s = summary["refined_grid"]
    print(s["cells"], s["axes"], s["refine_passes"], s["refine_capped"], s["violating_cells"],
          s["violations"])
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
