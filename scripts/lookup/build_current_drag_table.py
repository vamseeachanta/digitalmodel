#!/usr/bin/env python
"""Build the steady current drag lookup tables.

Usage:
    python scripts/lookup/build_current_drag_table.py [--out reports/lookup/current_drag]
        [--docs docs/lookup/current_drag]

Writes the two tables (CSV, Parquet when pyarrow imports, meta JSON) and the
violation list to ``--out`` (ignored by git), and ``summary.json`` to ``--docs``.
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
from digitalmodel.lookup import current_drag as cdl  # noqa: E402

DECKHAND = ROOT / "tests" / "lookup" / "data" / "current_drag_deckhand_cells.json"

# Hand calculations shown in docs/lookup/current_drag/README.md.
HAND_CELLS = [
    ("H1 smooth, below Re 1e6", {"k_over_D": 0.0, "V": 1.0, "D": 1.0, "rho": 1025.0},
     {"Cd": 0.65, "f_N_per_m": 333.125}),
    ("H2 k/D 1e-3 (Deckhand example)", {"k_over_D": 1e-3, "V": 1.5, "D": 1.2, "rho": 1025.0},
     {"Cd": 0.85, "f_N_per_m": 1176.1875, "Re": 1512605.042}),
    ("H3 rough, rho 1100", {"k_over_D": 0.05, "V": 2.0, "D": 0.5, "rho": 1100.0},
     {"Cd": 1.05, "f_N_per_m": 1155.0}),
    ("H4 k/D 5e-3, D 10 m", {"k_over_D": 5e-3, "V": 1.0, "D": 10.0, "rho": 1025.0},
     {"Cd": 0.9897940, "f_N_per_m": 5072.694}),
    ("H5 k/D 2e-4, rho 900", {"k_over_D": 2e-4, "V": 0.5, "D": 0.3, "rho": 900.0},
     {"Cd": 0.7102060, "f_N_per_m": 23.96945}),
    ("H6 still water", {"k_over_D": 0.01, "V": 0.0, "D": 2.0, "rho": 1025.0},
     {"Cd": 1.05, "f_N_per_m": 0.0}),
]


def _row_at(table, point):
    return table[table.index[tuple(float(point[a]) for a in table.inputs)]]


def _random_point(table, rng):
    lo = {"k_over_D": 1e-6, "V": 0.01}
    p = {}
    for a, vals in table.axes.items():
        a_lo, a_hi = max(vals[0], lo.get(a, vals[0])), vals[-1]
        p[a] = (rng.uniform(a_lo, a_hi) if a == "rho"
                else math.exp(rng.uniform(math.log(a_lo), math.log(a_hi))))
    return p


def _timing(table, n=2000, seed=218):
    rng = random.Random(seed)
    pts = [_random_point(table, rng) for _ in range(n)]
    t0 = time.perf_counter()
    res = [cdl.lookup_drag(table, ["f_N_per_m", "Cd"], **p) for p in pts]
    t_lookup = (time.perf_counter() - t0) / n
    t0 = time.perf_counter()
    direct = [cdl.drag_cell(**p) for p in pts]
    t_direct = (time.perf_counter() - t0) / n
    out = {"points": n, "lookup_us": t_lookup * 1e6, "direct_call_us": t_direct * 1e6,
           "points_across_regime_boundary": sum(1 for r in res if r.flag_boundary)}
    for col in ("f_N_per_m", "Cd"):
        errs = sorted(abs(r.values[col] - d[col]) / d[col] for r, d in zip(res, direct))
        out[f"rel_error_{col}_median"] = statistics.median(errs)
        out[f"rel_error_{col}_p99"] = errs[int(0.99 * (len(errs) - 1))]
        out[f"rel_error_{col}_max"] = errs[-1]
    return out


def _deckhand(table):
    doc = json.loads(DECKHAND.read_text(encoding="utf-8"))
    out, worst = [], {"f": 0.0, "Cd": 0.0, "Re": 0.0}
    flags_agree = 0
    for c in doc["cells"]:
        row = _row_at(table, c["inputs"])
        rel = {}
        for key, tool, col in (("f", "drag_n_per_m", "f_N_per_m"), ("Cd", "drag_coefficient", "Cd"),
                               ("Re", "reynolds_number", "Re")):
            t, v = c[tool], row[col]
            rel[key] = abs(v - t) / abs(t) if t else abs(v - t)
            worst[key] = max(worst[key], rel[key])
        agree = c["reynolds_warning"] == (not row["post_critical"])
        flags_agree += agree
        out.append({"inputs": c["inputs"], "tool_f": c["drag_n_per_m"],
                    "table_f": row["f_N_per_m"], "tool_Cd": c["drag_coefficient"],
                    "table_Cd": row["Cd"], "tool_warning": c["reynolds_warning"],
                    "table_post_critical": row["post_critical"], "rel_diff": rel,
                    "flag_agrees": agree})
    return {"source": doc["note"], "server_commit": doc["server_commit"],
            "retrieved_utc": doc["retrieved_utc"], "cells": out,
            "max_rel_diff": worst, "flags_agree": flags_agree, "cells_checked": len(out)}


def _hand(table):
    out = []
    for label, point, expect in HAND_CELLS:
        row = _row_at(table, point)
        for col, hand in expect.items():
            v = row[col]
            out.append({"cell": label, "inputs": point, "output": col, "hand": hand,
                        "table_value": v,
                        "rel_diff": abs(v - hand) / abs(hand) if hand else abs(v)})
    return out


def _regime_disagreement(table):
    """Cells where the module check (fixed viscosity) and the cell viscosity disagree."""
    by_nu = {}
    for r in table:
        if r["module_post_critical"] != r["post_critical"]:
            by_nu[r["nu"]] = by_nu.get(r["nu"], 0) + 1
    return {repr(k): v for k, v in sorted(by_nu.items())}


def main(argv=None):
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--out", default=str(ROOT / "reports" / "lookup" / "current_drag"))
    ap.add_argument("--docs", default=str(ROOT / "docs" / "lookup" / "current_drag"))
    args = ap.parse_args(argv)
    out, docs = Path(args.out), Path(args.docs)
    out.mkdir(parents=True, exist_ok=True)
    docs.mkdir(parents=True, exist_ok=True)

    t0 = time.perf_counter()
    base = cdl.build_all(refine=False)
    t_base = time.perf_counter() - t0
    t0 = time.perf_counter()
    tables = cdl.build_all()
    t_build = time.perf_counter() - t0

    per_table, all_violations = {}, []
    for name in cdl.TABLES:
        t, b = tables[name], base[name]
        rep, brep = check(t, cdl.invariants(name)), check(b, cdl.invariants(name))
        paths = save(t, out / name)
        viol = [{"table": name, **v.__dict__} for v in rep.violations]
        all_violations += viol
        per_table[name] = {
            "function": t.meta["function"],
            "base": {"axes": {k: len(v) for k, v in b.axes.items()}, "cells": len(b),
                     "violations": {k: n for k, n in brep.counts().items() if n}},
            "refined": {
                "axes": {k: len(v) for k, v in t.axes.items()},
                "axis_ranges": {k: [v[0], v[-1]] for k, v in t.axes.items()},
                "cells": len(t),
                "refine_passes": t.meta["refine_passes"],
                "refine_capped": t.meta["refine_capped"],
                "checked": rep.checked,
                "violations": {k: n for k, n in rep.counts().items() if n},
                "violating_cells": len(rep.cells()),
                "post_critical_cells": sum(1 for r in t if r["post_critical"]),
                "file_bytes": {k: Path(p).stat().st_size for k, p in paths.items()},
            },
        }
    per_table["drag"]["timing"] = _timing(tables["drag"])
    (out / "violations.json").write_text(json.dumps(all_violations, indent=0, default=str),
                                         encoding="utf-8")
    summary = {
        "cd_smooth": cdl.CD_SMOOTH,
        "cd_rough": cdl.CD_ROUGH,
        "re_min": cdl.RE_MIN,
        "cells_refined_total": sum(len(t) for t in tables.values()),
        "cells_base_total": sum(len(t) for t in base.values()),
        "violations_total": len(all_violations),
        "build_seconds": {"base": t_base, "refined": t_build},
        "tables": per_table,
        "regime_module_check_disagrees_by_nu": _regime_disagreement(tables["regime"]),
        "deckhand": _deckhand(tables["drag"]),
        "hand_checks": _hand(tables["drag"]),
    }
    text = json.dumps(summary, indent=1, default=float) + "\n"
    with open(docs / "summary.json", "w", encoding="utf-8", newline="\n") as fh:
        fh.write(text)
    print(text)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
