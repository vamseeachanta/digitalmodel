#!/usr/bin/env python
"""Build the weather-window and scatter-workability lookup tables (P14 module 28).

Usage:
    python scripts/lookup/build_weather_table.py [--out reports/lookup/weather]
        [--docs docs/lookup/weather] [--points 300]

Writes the five tables (CSV, Parquet when pyarrow imports, meta JSON) and the
violation lists to ``--out`` (ignored by git), and ``summary.json`` to ``--docs``.
"""

from __future__ import annotations

import argparse
import json
import math
import random
import statistics
import sys
import time
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "src"))

from digitalmodel.lookup import check, save  # noqa: E402
from digitalmodel.lookup import weather as wl  # noqa: E402

DECKHAND = ROOT / "tests" / "lookup" / "data" / "weather_deckhand_cells.json"


def _direct(name, point):
    if name.startswith("scatter"):
        return wl.scatter_cell(**point, scatter_name="ndbc" if name == "scatter_ndbc" else "default")
    return {"persistence": wl.persistence_cell, "access": wl.access_cell,
            "persistence_tool": wl.tool_cell}[name](**point)


def _row(table, point):
    return table[table.index[tuple(float(point[a]) for a in table.inputs)]]


# ---------------------------------------------------------------------------
# Hand calculations: counts and windows read straight from the CSV with plain
# Python, independent of the module code.
# ---------------------------------------------------------------------------
def _runs(hs, limit):
    out, run, start = [], 0, 0
    for i, h in enumerate(hs):
        if not math.isnan(h) and h <= limit:
            if run == 0:
                start = i
            run += 1
        else:
            if run:
                out.append((start, run))
            run = 0
    if run:
        out.append((start, run))
    return out


def hand_cells(tables):
    _t, hs, tp = wl.load_series()
    valid = [(h, p) for h, p in zip(hs, tp) if not math.isnan(h)]
    n_valid, n_rec = len(valid), len(hs)
    n20 = sum(h <= 2.0 for h, _ in valid)
    n15_10 = sum(h <= 1.5 and p <= 10.0 for h, p in valid)
    runs = _runs(hs, 0.75)
    usable = [r for r in runs if r[1] >= 6]
    starts = [s + k for s, n in usable for k in range(n - 6 + 1)]
    waits = [min(x for x in starts if x >= s) - s for s in range(starts[-1] + 1)]
    cells = [
        ("H1 NDBC scatter, Hs limit 2.0 m, no Tp limit", "scatter_ndbc",
         {"hs_limit_m": 2.0, "tp_limit_s": 25.0}, "op_dm_hs_only_pct", 100.0 * n20 / n_valid,
         f"{n20} of {n_valid} hours with Hs <= 2.0 m"),
        ("H2 NDBC scatter, Hs limit 1.5 m, Tp limit 10 s", "scatter_ndbc",
         {"hs_limit_m": 1.5, "tp_limit_s": 10.0}, "op_dm_pct", 100.0 * n15_10 / n_valid,
         f"{n15_10} of {n_valid} hours with Hs <= 1.5 m and Tp <= 10 s"),
        ("H3 access, Hs limit 2.5 m x alpha 0.8, no Tp limit, 1 h task", "access",
         {"hs_limit_m": 2.5, "tp_limit_s": wl.TP_NONE, "task_h": 1.0, "alpha": 0.8}, "workable_pct",
         100.0 * n20 / n_rec, f"alpha x limit = 2.0 m: {n20} of {n_rec} record hours"),
        ("H4 persistence, Hs limit 0.75 m, 6 h operation, no contingency", "persistence",
         {"hs_limit_m": 0.75, "duration_h": 6.0, "contingency_h": 0.0}, "workability_pct",
         100.0 * sum(n for _, n in usable) / n_rec,
         f"{len(runs)} windows; those of 6 h or more: {[n for _, n in usable]} h, "
         f"sum {sum(n for _, n in usable)} of {n_rec} record hours"),
        ("H5 persistence, same cell, first usable window", "persistence",
         {"hs_limit_m": 0.75, "duration_h": 6.0, "contingency_h": 0.0}, "first_window_start_h",
         float(usable[0][0]), f"first window of 6 h or more starts at hour {usable[0][0]} "
         f"({_t[usable[0][0]]} UTC)"),
        ("H6 persistence, same cell, mean wait (brute force over every start hour)", "persistence",
         {"hs_limit_m": 0.75, "duration_h": 6.0, "contingency_h": 0.0}, "mean_wait_h",
         sum(waits) / len(waits), f"{len(starts)} feasible starts; mean of {len(waits)} waits "
         f"from hour 0 to the last feasible start {starts[-1]}"),
        ("H7 persistence, 3 h + 3 h contingency = 6 h + 0 h", "persistence",
         {"hs_limit_m": 0.75, "duration_h": 3.0, "contingency_h": 3.0}, "workability_pct",
         100.0 * sum(n for _, n in usable) / n_rec, "T_R = T_POP + T_C = 6 h, as H4"),
        ("H8 module default scatter, Hs limit 6.0 m: every bin operable", "scatter_default",
         {"hs_limit_m": 6.0, "tp_limit_s": 25.0}, "op_dm_hs_only_pct", 100.0,
         "the largest Hs bin is 6.0 m, so all occurrences count: 100 %"),
    ]
    out = []
    for label, name, point, col, hand, how in cells:
        got = _row(tables[name], point)[col]
        out.append({"cell": label, "table": name, "inputs": point, "output": col, "hand": hand,
                    "how": how, "table_value": got, "abs_diff": abs(got - hand),
                    "rel_diff": abs(got / hand - 1.0) if hand else abs(got)})
    return out


# ---------------------------------------------------------------------------
# Deckhand tool against the table nodes
# ---------------------------------------------------------------------------
def deckhand(tables):
    doc = json.loads(DECKHAND.read_text(encoding="utf-8"))
    sc, ww = [], []
    for c in doc["cells"]:
        row = _row(tables[c["table"]], c["node"])
        res = c["result"]
        if c["tool"] == "scatter_workability":
            sc.append({"node": c["node"], "table": c["table"], "tool": res["operability_pct"],
                       "table_value": row[c["column"]], "diff": res["operability_pct"] - row[c["column"]]})
        else:
            pairs = {"workability_pct": "workability_pct", "calm_hours_pct": "calm_hours_pct",
                     "number_of_windows": "num_windows", "number_of_windows_long_enough": "num_viable_windows",
                     "longest_window_hours": "longest_window_h", "mean_window_hours": "mean_window_h"}
            diffs = {k: res[k] - row[v] for k, v in pairs.items()}
            ww.append({"node": c["node"], "diffs": diffs,
                       "verdict_equal": (res["pass_fail"] == "PASS") == row["fits"]})
    exact = [x for x in sc if x["diff"] == 0]
    return {
        "website_commit": doc["website_commit"],
        "scatter_workability": {"cells": len(sc), "exact": len(exact),
                                "max_abs_diff": max(abs(x["diff"]) for x in sc),
                                "mismatches": [x for x in sc if x["diff"] != 0]},
        "weather_window": {"cells": len(ww),
                           "exact": sum(all(d == 0 for d in x["diffs"].values()) for x in ww),
                           "verdicts_equal": sum(x["verdict_equal"] for x in ww),
                           "mismatches": [x for x in ww if any(d != 0 for d in x["diffs"].values())
                                          or not x["verdict_equal"]]},
    }


# ---------------------------------------------------------------------------
# Interpolation accuracy (random points)
# ---------------------------------------------------------------------------
def accuracy(table, name, output, n, rng, fixed_axes=()):
    if type(n) is not int or n <= 0:
        raise ValueError("points must be a positive integer")
    errs, n_untrusted, t_lookup, t_direct = [], 0, 0.0, 0.0
    for _ in range(n):
        p = {a: rng.uniform(v[0], v[-1]) for a, v in table.axes.items()}
        for a in fixed_axes:
            p[a] = rng.choice(table.axes[a])
        t0 = time.perf_counter()
        res = wl.lookup_weather(table, [output], **p)
        t_lookup += time.perf_counter() - t0
        if not res.trusted:
            n_untrusted += 1
            continue
        t0 = time.perf_counter()
        want = _direct(name, p)[output]
        t_direct += time.perf_counter() - t0
        errs.append(abs(res.values[output] - want))
    errs.sort()
    k = len(errs)
    return {"output": output, "points": n, "trusted": k, "untrusted_flag_boundary": n_untrusted,
            "abs_error_median_pct_points": statistics.median(errs) if errs else None,
            "abs_error_p90_pct_points": errs[min(k - 1, int(0.9 * k))] if errs else None,
            "abs_error_max_pct_points": errs[-1] if errs else None,
            "lookup_us": 1e6 * t_lookup / n, "direct_us": 1e6 * t_direct / max(k, 1)}


def main(argv=None):
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--out", default=str(ROOT / "reports" / "lookup" / "weather"))
    ap.add_argument("--docs", default=str(ROOT / "docs" / "lookup" / "weather"))
    ap.add_argument("--points", type=int, default=300)
    args = ap.parse_args(argv)
    if args.points <= 0:
        ap.error("--points must be positive")
    out, docs = Path(args.out), Path(args.docs)
    out.mkdir(parents=True, exist_ok=True)
    docs.mkdir(parents=True, exist_ok=True)

    t0 = time.perf_counter()
    tables = wl.build_all()
    summary = {"tables": {}, "total_cells": 0}
    for name, table in tables.items():
        save(table, out / name)
        rep = check(table, wl.invariants(name))
        (out / f"{name}.violations.json").write_text(json.dumps(
            [{"invariant": v.invariant, "cells": v.cells, "detail": v.detail} for v in rep.violations],
            indent=1) + "\n", encoding="utf-8", newline="\n")
        counts = rep.counts()
        summary["tables"][name] = {
            "cells": len(table),
            "function": table.meta["function"],
            "axes": {a: {"values": len(v), "min": v[0], "max": v[-1]} for a, v in table.axes.items()},
            "refine_passes": table.meta["refine_passes"],
            "refine_capped": table.meta["refine_capped"],
            "max_cells": table.meta["max_cells"],
            "invariants_checked": rep.checked,
            "invariant_breaks": {k: n for k, n in counts.items() if n},
            "break_issues": {k: wl.KNOWN_BREAKS.get(k) for k, n in counts.items() if n},
            "breaks_total": len(rep.violations),
            "break_examples": {inv: next(f"{v.cells} {v.detail}" for v in rep.violations if v.invariant == inv)
                               for inv, n in counts.items() if n},
        }
        summary["total_cells"] += len(table)
    summary["build_seconds"] = round(time.perf_counter() - t0, 1)
    summary["hand_cells"] = hand_cells(tables)
    summary["deckhand"] = deckhand(tables)
    rng = random.Random(28)
    summary["accuracy"] = {
        "scatter_ndbc_td_pct": accuracy(tables["scatter_ndbc"], "scatter_ndbc", "td_pct", args.points, rng),
        "persistence_workability_pct": accuracy(tables["persistence"], "persistence", "workability_pct",
                                                args.points, rng),
        "access_usable_window_pct": accuracy(tables["access"], "access", "usable_window_pct",
                                             args.points, rng),
    }
    probes = wl.range_probes()
    for p in probes:
        p["known_cause_issue"] = wl.KNOWN_CAUSES.get((p["function"], p["input"], p["value"]))
    summary["range_probes"] = probes
    (docs / "summary.json").write_text(json.dumps(summary, indent=1, default=str) + "\n",
                                       encoding="utf-8", newline="\n")
    print(json.dumps({k: summary[k] for k in ("total_cells", "build_seconds")}))
    for name, s in summary["tables"].items():
        print(name, s["cells"], "breaks", s["breaks_total"], s["invariant_breaks"], "capped", s["refine_capped"])
    for h in summary["hand_cells"]:
        print(h["cell"], h["hand"], h["table_value"], h["abs_diff"])
    d = summary["deckhand"]
    print("deckhand scatter", d["scatter_workability"]["cells"], "exact", d["scatter_workability"]["exact"],
          "weather_window", d["weather_window"]["cells"], "exact", d["weather_window"]["exact"],
          "verdicts", d["weather_window"]["verdicts_equal"])
    print(json.dumps(summary["accuracy"], indent=1))
    return summary


if __name__ == "__main__":
    main()
