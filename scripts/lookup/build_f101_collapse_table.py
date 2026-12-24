#!/usr/bin/env python
"""Build the DNV-ST-F101 collapse, propagation and combined-loading lookup tables.

Usage:
    python scripts/lookup/build_f101_collapse_table.py [--out reports/lookup/f101_collapse]
        [--docs docs/lookup/f101_collapse] [--max-cells 20000]

Writes both tables (CSV, Parquet when pyarrow imports, meta JSON) and the full
violation lists to ``--out`` (ignored by git), and ``summary.json`` to ``--docs``.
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

from digitalmodel.lookup import check, lookup, save, spread  # noqa: E402
from digitalmodel.lookup import f101_collapse as fc  # noqa: E402

#: Cells checked by hand in docs/lookup/f101_collapse/README.md.
HAND_CELLS = [
    {"D_t": 20.0, "ovality": 0.005, "smys_mpa": 450.0, "alpha_fab": 1.0},
    {"D_t": 30.0, "ovality": 0.01, "smys_mpa": 360.0, "alpha_fab": 0.93},
    {"D_t": 45.0, "ovality": 0.02, "smys_mpa": 450.0, "alpha_fab": 0.85},
    {"D_t": 12.0, "ovality": 0.03, "smys_mpa": 555.0, "alpha_fab": 1.0},
    {"D_t": 60.0, "ovality": 0.0025, "smys_mpa": 245.0, "alpha_fab": 0.93},
]
HAND_COMBINED = {"D_t": 30.0, "p_e_mpa": 10.0, "m_ratio": 0.4}

HAND_KEYS = ("p_el_mpa", "p_p_mpa", "f_0_used", "p_c_mpa", "p_c_st_mpa", "p_pr_mpa",
             "p_c_design_mpa", "p_pr_design_mpa", "collapse_util", "propagation_util",
             "combined_util_no_moment")


def _ranges(table, violations, name, axes):
    cells = [c for v in violations if v.invariant == name for c in v.cells]
    if not cells:
        return {"count": 0}
    out = {"count": sum(1 for v in violations if v.invariant == name), "cells": len(cells)}
    for a in axes:
        out[a] = [min(c[a] for c in cells), max(c[a] for c in cells)]
    return out


def _time_lookups(table, n=2000, seed=14):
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
    direct = [fc.collapse_cell(**p) for p in pts]
    t_direct = (time.perf_counter() - t0) / n
    errs = {"p_c_mpa": [], "p_pr_mpa": []}
    for p, d in zip(pts, direct):
        lr = lookup(table, p, list(errs))
        for c in errs:
            errs[c].append(abs(lr.values[c] / d[c] - 1.0))
    out = {"points": n, "lookup_us": t_lookup * 1e6, "direct_call_us": t_direct * 1e6}
    for c, e in errs.items():
        e.sort()
        out[f"rel_error_{c}_median"] = e[len(e) // 2]
        out[f"rel_error_{c}_p99"] = e[int(0.99 * (len(e) - 1))]
        out[f"rel_error_{c}_max"] = e[-1]
    return out


def _slice(table, cols, fixed, along_rows, along_cols, values):
    """Base-node slice: rows of ``along_rows`` by ``along_cols`` at ``fixed`` values."""
    out = []
    for rv in values[along_rows]:
        line = {along_rows: rv}
        for cv in values[along_cols]:
            key = dict(fixed, **{along_rows: rv, along_cols: cv})
            row = table[table.index[table.key(key)]]
            line[f"{cv:g}"] = round(row[cols], 4)
        out.append(line)
    return out


def main(argv=None):
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--out", default=str(ROOT / "reports" / "lookup" / "f101_collapse"))
    ap.add_argument("--docs", default=str(ROOT / "docs" / "lookup" / "f101_collapse"))
    ap.add_argument("--max-cells", type=int, default=20_000)
    ap.add_argument("--max-cells-combined", type=int, default=6_000)
    args = ap.parse_args(argv)
    warnings.simplefilter("ignore")
    out, docs = Path(args.out), Path(args.docs)
    out.mkdir(parents=True, exist_ok=True)
    docs.mkdir(parents=True, exist_ok=True)

    tables = {}
    for name, build, inv, kw in (
        ("collapse", fc.build_collapse_table, fc.collapse_invariants, args.max_cells),
        ("combined", fc.build_combined_table, fc.combined_invariants, args.max_cells_combined),
    ):
        t0 = time.perf_counter()
        base = build(refine=False)
        t_base = time.perf_counter() - t0
        t0 = time.perf_counter()
        table = build(max_cells=kw)
        t_build = time.perf_counter() - t0
        paths = save(table, out / f"f101_{name}_table")
        report = check(table, inv())
        base_report = check(base, inv())
        (out / f"violations_{name}.json").write_text(
            json.dumps([v.__dict__ for v in report.violations], indent=0, default=str),
            encoding="utf-8",
        )
        tables[name] = {
            "table": table,
            "base": base,
            "report": report,
            "summary": {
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
                    "regions": {n: _ranges(table, report.violations, n, table.inputs)
                                for n, c in report.counts().items() if c},
                },
            },
        }

    col, comb = tables["collapse"], tables["combined"]
    ratios = [r["combined_util_no_moment"] / r["collapse_util"] for r in col["table"]]
    flips = [r for r in comb["table"] if r["module_pass"] and not r["reference_pass"]]
    hand_rows = [
        dict(c, **{k: fc.collapse_cell(**c)[k] for k in HAND_KEYS}) for c in HAND_CELLS
    ]
    summary = {
        "fixed": {k: v for k, v in col["table"].meta.items()
                  if k not in ("cells", "function_calls", "build_seconds")},
        "combined_fixed": {k: comb["table"].meta[k] for k in (
            "smys_mpa", "alpha_fab", "ovality", "effective_tension", "internal_pressure")},
        "collapse": col["summary"],
        "combined": comb["summary"],
        "total_cells": len(col["table"]) + len(comb["table"]),
        "combined_over_collapse_util_no_moment": [min(ratios), max(ratios)],
        "combined_module_pass_reference_fail": {
            "cells": len(flips),
            "max_reference_util": max((r["reference_util"] for r in flips), default=None),
            "max_reference_over_module": max(
                (r["reference_util"] / r["module_util"] for r in flips), default=None),
        },
        "combined_disagreement_split": {
            "refined": fc.split_disagreements(comb["table"]),
            "base": fc.split_disagreements(comb["base"]),
        },
        "solver_agreement": {
            "refined_grid": fc.solver_agreement(col["table"]),
            # Derived from the stored hand rows below, so the two always agree.
            "hand_cells_rel": [abs(r["p_c_st_mpa"] / r["p_c_mpa"] - 1.0) for r in hand_rows],
        },
        "hand_cells": hand_rows,
        "hand_combined": dict(HAND_COMBINED, **fc.combined_cell(**HAND_COMBINED)),
        "slices": {
            "p_c_mpa_X65_seamless_by_D_t_and_ovality": _slice(
                col["base"], "p_c_mpa", {"smys_mpa": 450.0, "alpha_fab": 1.0}, "D_t",
                "ovality", fc.collapse_axes()),
            "p_pr_mpa_seamless_by_D_t_and_smys": _slice(
                col["base"], "p_pr_mpa", {"ovality": 0.005, "alpha_fab": 1.0}, "D_t",
                "smys_mpa", fc.collapse_axes()),
        },
        "spread_example": spread(
            col["table"], {"D_t": 27.0, "ovality": 0.012, "smys_mpa": 450.0, "alpha_fab": 1.0},
            "p_c_mpa", hold=("smys_mpa", "alpha_fab")),
        "timing": _time_lookups(col["table"]),
    }
    (docs / "summary.json").write_text(
        json.dumps(summary, indent=1, default=float) + "\n", encoding="utf-8"
    )
    print(json.dumps({k: summary[k] for k in (
        "total_cells", "combined_over_collapse_util_no_moment",
        "combined_module_pass_reference_fail", "solver_agreement", "timing")}, indent=1, default=float))
    for name in ("collapse", "combined"):
        s = tables[name]["summary"]["refined_grid"]
        print(name, s["cells"], s["axes"], s["refine_passes"], s["refine_capped"],
              s["violating_cells"], {k: v for k, v in s["violations"].items() if v})
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
