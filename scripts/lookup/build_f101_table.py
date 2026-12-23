#!/usr/bin/env python
"""Build the DNV-RP-F101 Part A lookup table, check its invariants, time it, chart it.

Usage:
    python scripts/lookup/build_f101_table.py [--out reports/lookup/f101]
        [--docs docs/lookup/f101] [--max-cells 20000] [--no-chart]

Writes the table (CSV, Parquet when pyarrow imports, meta JSON) and the full
violation list to ``--out`` (ignored by git), and ``summary.json`` plus the
chart ``f101_pressure_vs_depth.png`` to ``--docs``.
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
from digitalmodel.lookup import f101  # noqa: E402


def _region(violations, table, name):
    cells = [c for v in violations if v.invariant == name for c in v.cells]
    if not cells:
        return {"count": 0}
    rows = [table[table.index[table.key(c)]] for c in cells]
    out = {
        "count": sum(1 for v in violations if v.invariant == name),
        "d_t": [min(r["d_t"] for r in rows), max(r["d_t"] for r in rows)],
        "L_ratio": [min(r["L_ratio"] for r in rows), max(r["L_ratio"] for r in rows)],
        "D_t": sorted({r["D_t"] for r in rows}),
        "factored_depth_min": min(r["factored_depth"] for r in rows),
        "cells_beyond_depth_limit": sum(1 for r in rows if r["beyond_depth_limit"]),
        "cells_flagged": sum(1 for r in rows if r["flagged"]),
        "cells": len(rows),
        "max_ratio_p_allow_to_intact": max(r["ratio"] for r in rows),
    }
    return out


def _time_lookups(table, n=2000, seed=143):
    rng = random.Random(seed)
    pts = []
    for _ in range(n):
        pts.append(
            {
                "d_t": rng.uniform(0.0, 0.95),
                "L_ratio": 10 ** rng.uniform(-1.0, math.log10(20.0)),
                "D_t": rng.uniform(15.0, 60.0),
            }
        )
    t0 = time.perf_counter()
    for p in pts:
        lookup(table, p, ["p_allow_psi"])
    t_lookup = (time.perf_counter() - t0) / n
    t0 = time.perf_counter()
    for p in pts:
        f101.f101_cell(**p)
    t_direct = (time.perf_counter() - t0) / n
    # Interpolation error against the direct call, in cells away from flags.
    errs = []
    for p in pts:
        lr = lookup(table, p, ["ratio"])
        if lr.trusted and not lr.flags.get("beyond_depth_limit") and not lr.flags.get("flagged"):
            errs.append(abs(lr.values["ratio"] - f101.f101_cell(**p)["ratio"]))
    errs.sort()
    return {
        "points": n,
        "lookup_us": t_lookup * 1e6,
        "direct_call_us": t_direct * 1e6,
        "trusted_points_below_limit": len(errs),
        "abs_error_ratio_median": errs[len(errs) // 2] if errs else None,
        "abs_error_ratio_p99": errs[int(0.99 * (len(errs) - 1))] if errs else None,
        "abs_error_ratio_max": errs[-1] if errs else None,
    }


def _chart(table, path):
    import matplotlib

    matplotlib.use("Agg")
    import matplotlib.pyplot as plt

    D_t = 30.0
    Ls = []
    for target in (0.3, 1.0, 5.0):
        Ls.append(min(table.axes["L_ratio"], key=lambda v: abs(math.log(v / target))))
    colors = ["#1f77b4", "#d62728", "#2ca02c"]
    xs = [0.95 * i / 380 for i in range(381)]
    fig, ax = plt.subplots(figsize=(7.0, 4.2), dpi=110)
    intact = f101.f101_cell(0.0, 1.0, D_t)["p_intact_psi"]
    for L, c in zip(Ls, colors):
        vals, lo, hi = [], [], []
        for x in xs:
            s = spread(table, {"d_t": x, "L_ratio": L, "D_t": D_t}, "p_allow_psi", ring=1,
                       hold=("D_t",))
            vals.append(s["value"])
            lo.append(s["min"])
            hi.append(s["max"])
        ax.fill_between(xs, lo, hi, color=c, alpha=0.18, linewidth=0)
        ax.plot(xs, vals, color=c, linewidth=1.6, label=f"L/sqrt(Dt) = {L:.3g}")
    ax.axhline(intact, color="k", linestyle="--", linewidth=1.0, label="intact 2 t f_u/(D-t)")
    lim = f101.boundary_probes()["factored_depth_1"]
    ax.axvline(lim, color="0.4", linestyle=":", linewidth=1.0)
    ax.axvspan(lim, 0.95, color="0.5", alpha=0.08, linewidth=0)
    ax.text(lim, 1.47 * intact, " beyond the depth limit,\n gamma_d (d/t)* >= 1",
            fontsize=8, va="top", color="0.25")
    ax.axvline(0.85, color="0.6", linestyle="-.", linewidth=0.8)
    ax.text(0.85, 1.25 * intact, " d/t 0.85\n (flagged above)", fontsize=8, va="top",
            color="0.35")
    ax.set_ylim(0, 1.5 * intact)
    ax.set_xlim(0, 0.95)
    ax.set_xlabel("d/t")
    ax.set_ylabel("allowable pressure, psi")
    ax.set_title(
        "DNV-RP-F101 Part A on main: X65, D/t 30, normal class, StD 0.08\n"
        "line = lookup; band = min-max over neighbouring d/t and L cells",
        fontsize=9,
    )
    ax.legend(fontsize=8, loc="lower left", framealpha=0.95)
    ax.grid(alpha=0.3)
    fig.tight_layout()
    fig.savefig(path, dpi=110)
    plt.close(fig)
    return {"path": str(path), "L_ratio": Ls, "D_t": D_t, "bytes": Path(path).stat().st_size}


def main(argv=None):
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--out", default=str(ROOT / "reports" / "lookup" / "f101"))
    ap.add_argument("--docs", default=str(ROOT / "docs" / "lookup" / "f101"))
    ap.add_argument("--max-cells", type=int, default=20_000)
    ap.add_argument("--no-chart", action="store_true")
    args = ap.parse_args(argv)
    warnings.simplefilter("ignore")
    out, docs = Path(args.out), Path(args.docs)
    out.mkdir(parents=True, exist_ok=True)
    docs.mkdir(parents=True, exist_ok=True)

    t0 = time.perf_counter()
    base = f101.build_table(refine=False)
    t_base = time.perf_counter() - t0
    t0 = time.perf_counter()
    table = f101.build_table(max_cells=args.max_cells)
    t_build = time.perf_counter() - t0
    paths = save(table, out / "f101_table")
    sizes = {k: Path(p).stat().st_size for k, p in paths.items()}

    report = check(table, f101.f101_invariants())
    (out / "violations.json").write_text(
        json.dumps([v.__dict__ for v in report.violations], indent=0, default=str),
        encoding="utf-8",
    )
    base_report = check(base, f101.f101_invariants())
    cases = f101.review_cases()
    case_report = check(cases, f101.f101_invariants(with_axes=False))

    summary = {
        "function": table.meta["function"],
        "fixed": {k: table.meta[k] for k in (
            "grade", "smts_psi", "D_in", "edition", "safety_class",
            "measurement_method", "std_rel_depth")},
        "factors": {k: table[0][k] for k in ("gamma_m", "gamma_d", "epsilon_d")},
        "boundary_probes_d_t": f101.boundary_probes(),
        "base_grid": {
            "axes": {k: len(v) for k, v in base.axes.items()},
            "cells": len(base),
            "build_seconds": t_base,
            "violations": base_report.counts(),
            "violating_cells": len(base_report.cells()),
        },
        "refined_grid": {
            "axes": {k: len(v) for k, v in table.axes.items()},
            "cells": len(table),
            "refine_passes": table.meta["refine_passes"],
            "refine_capped": table.meta["refine_capped"],
            "build_seconds": t_build,
            "file_bytes": sizes,
            "violations": report.counts(),
            "violating_cells": len(report.cells()),
            "regions": {name: _region(report.violations, table, name) for name in report.checked},
        },
        "unflagged_violating_cells": sum(
            1 for c in report.cells() if not table[table.index[table.key(c)]]["flagged"]
        ),
        "violating_cells_below_depth_limit": sum(
            1 for c in report.cells()
            if not table[table.index[table.key(c)]]["beyond_depth_limit"]
        ),
        "review_cases": [
            {k: r[k] for k in ("case_name", "p_allow_psi", "p_intact_psi", "d_t_star",
                               "factored_depth", "flagged", "beyond_depth_limit")}
            | {"violations": sorted({v.invariant for v in case_report.violations
                                     if v.cells[0]["case"] == r["case"]})}
            for r in cases
        ],
        "timing": _time_lookups(table),
    }
    if not args.no_chart:
        summary["chart"] = _chart(table, docs / "f101_pressure_vs_depth.png")
        summary["chart"]["path"] = "f101_pressure_vs_depth.png"
    (docs / "summary.json").write_text(
        json.dumps(summary, indent=1, default=float) + "\n", encoding="utf-8"
    )
    print(json.dumps(summary, indent=1, default=float))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
