#!/usr/bin/env python
"""Build the sling and lifting load lookup tables (P14 module 14).

Usage:
    python scripts/lookup/build_sling_table.py [--out reports/lookup/sling]
        [--docs docs/lookup/sling] [--points 400]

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
from digitalmodel.lookup import sling as sl  # noqa: E402

DECKHAND = ROOT / "tests" / "lookup" / "data" / "sling_deckhand_cells.json"

# Hand calculations shown in docs/lookup/sling/README.md.
# (label, table, point, output, hand value)
HAND_CELLS = [
    ("H1 two legs, Deckhand example", "two_leg",
     {"load_kn": 100.0, "angle_from_vertical_deg": 30.0}, "tension_kn", 57.735026918962575),
    ("H2 two legs at 60 deg from vertical", "two_leg",
     {"load_kn": 1_000.0, "angle_from_vertical_deg": 60.0}, "tension_kn", 1_000.0),
    ("H3 four slings, SKL input 1.0 (minimum 1.33 applies)", "sling",
     {"weight_kn": 1_000.0, "daf": 1.0, "sling_angle_deg": 60.0, "skew_load_factor": 1.0},
     "tension_n4_kn", 403.13482546),  # 1000 x 0.25 / sin 60 x 1.33 x 1.05
    ("H4 two slings, DAF 1.3, SKL 1.2", "sling",
     {"weight_kn": 100.0, "daf": 1.3, "sling_angle_deg": 45.0, "skew_load_factor": 1.2},
     "tension_n2_kn", 115.82409076),  # 130 x 0.5 / sin 45 x 1.2 x 1.05
    ("H5 DNV 2.7-1 RSL, 3 legs, 30 deg", "rsl_271",
     {"rsl_weight_kn": 100.0, "rsl_angle_deg": 30.0}, "rsl_n3_kn", 173.20508075688772),
    ("H6 DNV 2.7-3 R60, 20 t, 4 legs, SKL 1.25, 30 deg", "dnv273",
     {"gross_mass_t": 20.0, "dnv273_angle_deg": 30.0, "dnv273_skl": 1.25},
     "rsf_over_weight_R60_n4", 1.1539403),
    ("H7 N001 Table 16-1 offshore, 50 t", "n001",
     {"static_hook_load_t": 50.0, "n001_skl": 1.0}, "daf_offshore", 1.3535534),
    ("H7 N001 lift-point factor offshore, 50 t, SKL 1.0", "n001",
     {"static_hook_load_t": 50.0, "n001_skl": 1.0}, "factor_offshore", 2.2875052),
    ("H8 N001 Table 16-1 inshore, 50 t", "n001",
     {"static_hook_load_t": 50.0, "n001_skl": 1.0}, "daf_inshore", 1.1407107),
]

_CELL = {"two_leg": sl.two_leg_cell, "sling": sl.sling_cell, "rsl_271": sl.rsl_cell,
         "dnv273": sl.dnv273_cell, "n001": sl.n001_cell}
_LOG_AXES = {"load_kn", "weight_kn", "rsl_weight_kn", "gross_mass_t", "static_hook_load_t"}


def _random_point(table, rng, fixed=None):
    p = {}
    for a, vals in table.axes.items():
        lo, hi = vals[0], vals[-1]
        if a in _LOG_AXES:
            p[a] = math.exp(rng.uniform(math.log(lo), math.log(hi)))
        else:
            p[a] = rng.uniform(lo, hi)
    p.update(fixed or {})
    return p


def accuracy(table, name, output, n, rng, *, fixed=None, abs_tol=0.0):
    """Relative error of interpolation at random points (``abs_tol`` skips tiny values)."""
    errs, n_untrusted, t_lookup, t_direct = [], 0, 0.0, 0.0
    for _ in range(n):
        p = _random_point(table, rng, fixed)
        t0 = time.perf_counter()
        res = sl.lookup_sling(table, [output], **p)
        t_lookup += time.perf_counter() - t0
        if not res.trusted:
            n_untrusted += 1
            continue
        t0 = time.perf_counter()
        want = _CELL[name](**p)[output]
        t_direct += time.perf_counter() - t0
        if abs(want) <= abs_tol:
            continue
        errs.append(abs(res.values[output] / want - 1.0))
    errs.sort()
    k = len(errs)
    return {
        "output": output,
        "points": n,
        "fixed": fixed or {},
        "trusted": k,
        "untrusted": n_untrusted,
        "rel_error_median": statistics.median(errs) if errs else None,
        "rel_error_p99": errs[min(k - 1, int(0.99 * k))] if errs else None,
        "rel_error_max": errs[-1] if errs else None,
        "lookup_us": 1e6 * t_lookup / n,
        "direct_us": 1e6 * t_direct / max(k, 1),
    }


def rounding_effect(table):
    """Largest departure of T/W from its value at the largest weight.

    For each line along weight (fixed DAF, angle, SKL) and each sling count,
    T/W at the largest weight (10,000 kN) is the reference; the largest
    relative departure of any other cell is kept. Before #6545 the module
    rounded T to 0.1 kN and this reached 2.8 %; with unrounded tension it is
    floating-point noise.
    """
    worst = {"rel": 0.0}
    w = "weight_kn"
    for line in table.lines(w):
        ref = table[line[-1]]
        for n in sl.SLING_COUNTS:
            c = f"tension_n{n}_kn"
            r0 = ref[c] / ref[w]
            for i in line[:-1]:
                row = table[i]
                rel = abs(row[c] / row[w] / r0 - 1.0)
                if rel > worst["rel"]:
                    worst = {"rel": rel, "slings": n, "cell": table.inputs_of(row),
                             "tension_kn": row[c], "proportional_kn": r0 * row[w]}
    return worst


def main(argv=None):
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--out", default=str(ROOT / "reports" / "lookup" / "sling"))
    ap.add_argument("--docs", default=str(ROOT / "docs" / "lookup" / "sling"))
    ap.add_argument("--points", type=int, default=400)
    args = ap.parse_args(argv)
    out, docs = Path(args.out), Path(args.docs)
    out.mkdir(parents=True, exist_ok=True)
    docs.mkdir(parents=True, exist_ok=True)

    t0 = time.perf_counter()
    tables = sl.build_all()
    summary = {"tables": {}, "total_cells": 0}
    for name, table in tables.items():
        save(table, out / name)
        rep = check(table, sl.invariants(name))
        (out / f"{name}.violations.json").write_text(json.dumps(
            [{"invariant": v.invariant, "cells": v.cells, "detail": v.detail} for v in rep.violations],
            indent=1) + "\n", encoding="utf-8", newline="\n")
        summary["tables"][name] = {
            "cells": len(table),
            "function": table.meta["function"],
            "axes": {a: {"values": len(v), "min": v[0], "max": v[-1]} for a, v in table.axes.items()},
            "refine_passes": table.meta["refine_passes"],
            "refine_capped": table.meta["refine_capped"],
            "max_cells": table.meta["max_cells"],
            "invariants_checked": rep.checked,
            "invariant_breaks": rep.counts(),
            "breaks_total": len(rep.violations),
            "breaks_with_known_cause": {k: sl.KNOWN_BREAKS[k] for k, v in rep.counts().items()
                                        if v and k in sl.KNOWN_BREAKS},
            "breaks_without_known_cause": sum(1 for v in rep.violations
                                              if v.invariant not in sl.KNOWN_BREAKS),
        }
        summary["total_cells"] += len(table)
    summary["build_seconds"] = round(time.perf_counter() - t0, 1)
    summary["checks_total"] = sum(sum(t["invariants_checked"].values()) for t in summary["tables"].values())
    summary["invariants_total"] = sum(len(t["invariants_checked"]) for t in summary["tables"].values())
    summary["sling_rounding"] = rounding_effect(tables["sling"])

    # Hand calculations (every cell is a table node)
    hand = []
    for label, name, point, output, value in HAND_CELLS:
        got = _CELL[name](**point)[output]
        node = tables[name].index.get(tuple(float(point[a]) for a in tables[name].inputs))
        hand.append({"cell": label, "table": name, "inputs": point, "output": output,
                     "hand": value, "module": got, "rel_diff": abs(got / value - 1.0),
                     "table_node": node is not None})
    summary["hand_cells"] = hand

    # Deckhand tool against the table nodes
    doc = json.loads(DECKHAND.read_text(encoding="utf-8"))
    t = tables["two_leg"]
    diffs = []
    for c in doc["cells"]:
        row = t[t.index[tuple(float(c["inputs"][a]) for a in ("load_kn", "angle_from_vertical_deg"))]]
        diffs.append(max(abs(c["tension_per_leg_kn"] - row["tension_kn"]) / row["tension_kn"],
                         abs(c["vertical_force_per_leg_kn"] - row["vertical_kn"]) / row["vertical_kn"],
                         abs(c["right_horizontal_force_kn"] - row["right_horizontal_kn"])
                         / max(row["tension_kn"], 1e-300)))
    summary["deckhand"] = {"tool": "sling_tension", "cells": len(doc["cells"]),
                           "max_rel_diff": max(diffs), "exact_matches": sum(d == 0 for d in diffs),
                           "with_unit_warning": sum(bool(c["warnings"]) for c in doc["cells"])}

    # Accuracy of interpolation (random points)
    rng = random.Random(214)
    summary["accuracy"] = {
        "two_leg_tension_over_load": accuracy(tables["two_leg"], "two_leg", "tension_over_load",
                                              args.points, rng),
        "sling_tension_n4": accuracy(tables["sling"], "sling", "tension_n4_kn", args.points, rng,
                                     abs_tol=1.0),
        "rsl_271_n3": accuracy(tables["rsl_271"], "rsl_271", "rsl_n3_kn", args.points, rng),
        "dnv273_R60_n4": accuracy(tables["dnv273"], "dnv273", "rsf_over_weight_R60_n4", args.points,
                                  rng, fixed={"dnv273_skl": 1.25}),
        "n001_daf_offshore": accuracy(tables["n001"], "n001", "daf_offshore", args.points, rng),
    }

    probes = sl.range_probes()
    summary["range_probes"] = probes
    summary["range_probes_unexpected"] = sum(not p["as_expected"] for p in probes)
    summary["range_probes_unexpected_without_issue"] = sum(
        not p["as_expected"] and p["known_cause_issue"] is None for p in probes)

    (docs / "summary.json").write_text(json.dumps(summary, indent=1, default=str) + "\n",
                                       encoding="utf-8", newline="\n")
    print(json.dumps({k: summary[k] for k in ("total_cells", "build_seconds", "checks_total",
                                              "invariants_total", "range_probes_unexpected")}))
    for name, s in summary["tables"].items():
        print(name, s["cells"], "breaks", s["breaks_total"], "capped", s["refine_capped"])
    return summary


if __name__ == "__main__":
    main()
