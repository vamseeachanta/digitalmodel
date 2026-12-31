#!/usr/bin/env python
"""Build the submerged weight and specific gravity lookup table (P14 module 17).

Usage:
    python scripts/lookup/build_submerged_weight_table.py [--out reports/lookup/submerged_weight]
        [--docs docs/lookup/submerged_weight] [--points 2000]

Writes the table (CSV, Parquet when pyarrow imports, meta JSON) and the
violation list to ``--out`` (ignored by git), and ``summary.json`` to ``--docs``.
"""

from __future__ import annotations

import argparse
import json
import platform
import random
import statistics
import sys
import time
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "src"))

from digitalmodel.lookup import check, save  # noqa: E402
from digitalmodel.lookup import submerged_weight as swl  # noqa: E402

DECKHAND = ROOT / "tests" / "lookup" / "data" / "submerged_weight_deckhand_cells.json"

# Hand calculations shown in docs/lookup/submerged_weight/README.md:
# (label, inputs in axis order, W [N/m], SG), each to 6 significant figures.
HAND_CELLS = [
    ("H1 bare 20 in, empty", (0.0, 0.508, 0.02, 0.0, 900.0, 2250.0, 0.0, 1025.0), 323.202, 1.15859),
    ("H2 12.75 in, 50 mm concrete at 3400, empty", (0.05, 0.3239, 0.0127, 0.0, 900.0, 3400.0, 0.0, 1025.0),
     1496.02, 2.05421),
    ("H3 30 in, 5 mm coating at 900 + 100 mm concrete at 2250, contents 625",
     (0.1, 0.762, 0.02, 0.005, 900.0, 2250.0, 625.0, 1025.0), 4792.21, 1.64227),
    ("H4 60 in, 5 mm wall, bare, empty, water 1050 (floats)",
     (0.0, 1.524, 0.005, 0.0, 900.0, 2250.0, 0.0, 1050.0), -16952.2, 0.0977908),
    ("H5 4.5 in, 10 mm coating at 1450, contents 1250, water 1000",
     (0.0, 0.1143, 0.005, 0.01, 1450.0, 2250.0, 1250.0, 1000.0), 153.564, 2.10504),
]


def _point(values) -> dict:
    return dict(zip(swl.AXES, values))


def accuracy(table, n, rng):
    """Interpolation error at random points: SG relative, W over buoyancy."""
    sg_err, w_err, n_untrusted = [], [], 0
    t_lookup = t_direct = 0.0
    for _ in range(n):
        p = {a: rng.uniform(v[0], v[-1]) for a, v in table.axes.items()}
        t0 = time.perf_counter()
        res = swl.lookup_weight(table, ["specific_gravity", "submerged_weight_n_m"], **p)
        t_lookup += time.perf_counter() - t0
        if not res.trusted:
            n_untrusted += 1
            continue
        t0 = time.perf_counter()
        want = swl.cell(**p)
        t_direct += time.perf_counter() - t0
        sg_err.append(abs(res.values["specific_gravity"] / want["specific_gravity"] - 1.0))
        w_err.append(abs(res.values["submerged_weight_n_m"] - want["submerged_weight_n_m"])
                     / want["buoyancy_n_m"])

    def stats(errs):
        errs = sorted(errs)
        k = len(errs)
        return {"median": statistics.median(errs), "p99": errs[min(k - 1, int(0.99 * k))],
                "max": errs[-1]} if errs else None

    k = len(sg_err)
    return {
        "points": n,
        "trusted": k,
        "untrusted_flag_boundary": n_untrusted,
        "sg_rel_error": stats(sg_err),
        "w_error_over_buoyancy": stats(w_err),
        "lookup_us": 1e6 * t_lookup / n,
        "direct_us": 1e6 * t_direct / max(k, 1),
    }


def main(argv=None):
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--out", default=str(ROOT / "reports" / "lookup" / "submerged_weight"))
    ap.add_argument("--docs", default=str(ROOT / "docs" / "lookup" / "submerged_weight"))
    ap.add_argument("--points", type=int, default=2000)
    args = ap.parse_args(argv)
    out, docs = Path(args.out), Path(args.docs)
    out.mkdir(parents=True, exist_ok=True)
    docs.mkdir(parents=True, exist_ok=True)

    t0 = time.perf_counter()
    table = swl.build_table()
    save(table, out / "submerged_weight")
    rep = check(table, swl.invariants())
    (out / "submerged_weight.violations.json").write_text(json.dumps(
        [{"invariant": v.invariant, "cells": v.cells, "detail": v.detail} for v in rep.violations],
        indent=1) + "\n", encoding="utf-8", newline="\n")
    sinks = sum(1 for r in table if r["sinks"])
    summary = {
        "cells": len(table),
        "function": table.meta["function"],
        "g_m_s2": swl.G,
        "held_constant": swl.FIXED,
        "axes": {a: {"values": len(v), "min": v[0], "max": v[-1]} for a, v in table.axes.items()},
        "refine_passes": table.meta["refine_passes"],
        "refine_capped": table.meta["refine_capped"],
        "max_cells": table.meta["max_cells"],
        "sg_tol": swl.SG_TOL,
        "cells_that_sink": sinks,
        "cells_that_float": len(table) - sinks,
        "specific_gravity_range": [min(r["specific_gravity"] for r in table),
                                   max(r["specific_gravity"] for r in table)],
        "f109_max_diff_over_buoyancy": max(
            abs(r["f109_submerged_weight_n_m"] - r["submerged_weight_n_m"]) / r["buoyancy_n_m"]
            for r in table),
        "platform": f"{platform.system()} {platform.machine()}, Python {platform.python_version()}",
        "invariants_checked": rep.checked,
        "invariant_breaks": rep.counts(),
        "breaks_total": len(rep.violations),
    }

    hand = []
    for label, values, w, sg in HAND_CELLS:
        p = _point(values)
        row = swl.cell(**p)
        node = table.index.get(tuple(float(p[a]) for a in table.inputs))
        hand.append({"cell": label, "inputs": p, "hand_w_n_m": w, "hand_sg": sg,
                     "module_w_n_m": row["submerged_weight_n_m"], "module_sg": row["specific_gravity"],
                     "rel_diff_w": abs(row["submerged_weight_n_m"] / w - 1.0),
                     "rel_diff_sg": abs(row["specific_gravity"] / sg - 1.0),
                     "table_node": node is not None})
    summary["hand_cells"] = hand

    doc = json.loads(DECKHAND.read_text(encoding="utf-8"))
    diffs, exact, exact_args, missing = [], 0, 0, 0
    for c in doc["cells"]:
        pos = table.index.get(tuple(float(c["inputs"][a]) for a in table.inputs))
        if pos is None:
            missing += 1
            continue
        row = table[pos]
        diffs.append(abs(c["submerged_weight_n_per_m"] - row["submerged_weight_n_m"]) / row["buoyancy_n_m"])
        exact += c["submerged_weight_n_per_m"] == row["f109_submerged_weight_n_m"]
        ta = c["tool_arguments"]
        exact_args += c["submerged_weight_n_per_m"] == swl.f109.submerged_weight_per_meter(
            ta["outside_diameter_m"], ta["wall_thickness_m"], ta["steel_density_kg_m3"],
            ta["coating_density_kg_m3"], ta["coating_thickness_m"], ta["contents_density_kg_m3"],
            ta["water_density_kg_m3"])
    summary["deckhand"] = {
        "tool": "submerged_pipe_weight", "commit": doc["commit"], "cells": len(doc["cells"]),
        "cells_not_table_nodes": missing,
        "equal_to_f109_column": exact,
        "equal_to_f109_at_tool_arguments": exact_args,
        "max_diff_over_buoyancy_vs_build_up": max(diffs),
    }

    rng = random.Random(1717)
    summary["accuracy"] = accuracy(table, args.points, rng)

    probes = swl.range_probes()
    for pr in probes:
        pr["value"] = repr(pr["value"])
    summary["range_probes"] = probes
    summary["build_seconds"] = round(time.perf_counter() - t0, 1)

    (docs / "summary.json").write_text(json.dumps(summary, indent=1, default=str) + "\n",
                                       encoding="utf-8", newline="\n")
    print(json.dumps({k: summary[k] for k in ("cells", "breaks_total", "refine_capped", "build_seconds")}))
    print(json.dumps(summary["accuracy"], indent=1))
    return summary


if __name__ == "__main__":
    main()
