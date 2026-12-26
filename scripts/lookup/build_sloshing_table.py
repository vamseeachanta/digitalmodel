#!/usr/bin/env python
"""Build the tank sloshing natural period lookup tables.

Usage:
    python scripts/lookup/build_sloshing_table.py [--out reports/lookup/sloshing]
        [--docs docs/lookup/sloshing]

Writes the three tables (CSV, Parquet when pyarrow imports, meta JSON) and the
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

from digitalmodel.lookup import check, save  # noqa: E402
from digitalmodel.lookup import sloshing as sl  # noqa: E402

DECKHAND = ROOT / "tests" / "lookup" / "data" / "sloshing_deckhand_cells.json"

# Hand calculations shown in docs/lookup/sloshing/README.md (values to 7 figures).
HAND_CELLS = [
    ("H1 rectangle, mode 1", "rectangular", {"L": 10.0, "h": 5.0}, "T1_s", 3.737867),
    ("H2 rectangle, mode 3 (n = 5)", "rectangular", {"L": 10.0, "h": 5.0}, "T3_s", 1.600883),
    ("H3 rectangle, shallow", "rectangular", {"L": 200.0, "h": 0.1}, "T1_s", 403.9242),
    ("H4 upright cylinder, mode 1", "upright_cylinder", {"D": 30.0, "h": 15.0}, "T1_s",
     5.872827),
    ("H5 upright cylinder, mode 4", "upright_cylinder", {"D": 30.0, "h": 15.0}, "T4_s",
     2.271228),
    ("H6 API 650 Tc", "upright_cylinder", {"D": 20.0, "h": 10.0}, "Tc_api650_s", 4.771686),
    ("H7 horizontal cylinder, half fill", "horizontal_cylinder", {"D": 2.0, "fill": 0.5},
     "T1_s", 1.742925),
]


def _row_at(table, point):
    return table[table.index[tuple(float(point[a]) for a in table.inputs)]]


def _random_point(table, rng):
    p = {}
    for a, vals in table.axes.items():
        lo, hi = vals[0], vals[-1]
        p[a] = (math.exp(rng.uniform(math.log(lo), math.log(hi))) if a != "fill"
                else rng.uniform(lo, hi))
    return p


def _timing(name, table, n=2000, seed=193):
    rng = random.Random(seed)
    pts = [_random_point(table, rng) for _ in range(n)]
    t0 = time.perf_counter()
    res = [sl.lookup_period(table, ["T1_s"], **p) for p in pts]
    t_lookup = (time.perf_counter() - t0) / n
    cell = {"rectangular": sl.rectangular_cell, "upright_cylinder": sl.upright_cylinder_cell,
            "horizontal_cylinder": sl.horizontal_cylinder_cell}[name]
    t0 = time.perf_counter()
    direct = [cell(**p)["T1_s"] for p in pts]
    t_direct = (time.perf_counter() - t0) / n
    errs = sorted(abs(r.values["T1_s"] - d) / d for r, d in zip(res, direct))
    return {
        "points": n,
        "lookup_us": t_lookup * 1e6,
        "direct_call_us": t_direct * 1e6,
        # Upper median (sorted entry n // 2, entry 1000 of 2,000) and p99 by
        # sorted entry int(0.99 (n - 1)); no averaging of neighbouring entries.
        "rel_error_T1_median": errs[len(errs) // 2],
        "rel_error_T1_p99": errs[int(0.99 * (len(errs) - 1))],
        "rel_error_T1_max": errs[-1],
    }


def _deckhand(tables):
    doc = json.loads(DECKHAND.read_text(encoding="utf-8"))
    out, worst = [], 0.0
    for c in doc["cells"]:
        row = _row_at(tables["upright_cylinder"], c["inputs"])
        rel = abs(row["Tc_api650_s"] - c["convective_period_s"]) / c["convective_period_s"]
        worst = max(worst, rel)
        out.append({"inputs": c["inputs"], "tool_Tc_s": c["convective_period_s"],
                    "table_Tc_s": row["Tc_api650_s"], "table_T1_s": row["T1_s"],
                    "rel_diff": rel})
    return {"source": doc["note"], "server_commit": doc["server_commit"],
            "retrieved_utc": doc["retrieved_utc"], "cells": out, "max_rel_diff": worst}


def _hand(tables):
    out = []
    for label, name, point, col, hand in HAND_CELLS:
        v = _row_at(tables[name], point)[col]
        out.append({"cell": label, "table": name, "inputs": point, "output": col,
                    "hand": hand, "table_value": v, "rel_diff": abs(v - hand) / hand})
    return out


def _break_extent(violations):
    """Per invariant: number of breaks and the axis range they cover."""
    out = {}
    for v in violations:
        e = out.setdefault(v["invariant"], {"breaks": 0, "ranges": {}})
        e["breaks"] += 1
        for c in v["cells"]:
            for a, x in c.items():
                lo, hi = e["ranges"].get(a, (math.inf, -math.inf))
                e["ranges"][a] = (min(lo, x), max(hi, x))
    for e in out.values():
        e["ranges"] = {a: list(r) for a, r in e["ranges"].items()}
    return out


def main(argv=None):
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--out", default=str(ROOT / "reports" / "lookup" / "sloshing"))
    ap.add_argument("--docs", default=str(ROOT / "docs" / "lookup" / "sloshing"))
    args = ap.parse_args(argv)
    out, docs = Path(args.out), Path(args.docs)
    out.mkdir(parents=True, exist_ok=True)
    docs.mkdir(parents=True, exist_ok=True)

    t0 = time.perf_counter()
    base = sl.build_all(refine=False)
    t_base = time.perf_counter() - t0
    t0 = time.perf_counter()
    tables = sl.build_all()
    t_build = time.perf_counter() - t0

    per_table, all_violations = {}, []
    for name in sl.TABLES:
        t, b = tables[name], base[name]
        rep, brep = check(t, sl.invariants(name)), check(b, sl.invariants(name))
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
                "break_extent": _break_extent(viol),
                "file_bytes": {k: Path(p).stat().st_size for k, p in paths.items()},
            },
            "timing": _timing(name, t),
        }
    ratios = [r["api650_over_T1"] for r in tables["upright_cylinder"]]
    (out / "violations.json").write_text(json.dumps(all_violations, indent=0, default=str),
                                         encoding="utf-8")
    summary = {
        "g_m_s2": sl.G,
        "modes": sl.MODES,
        "cells_refined_total": sum(len(t) for t in tables.values()),
        "cells_base_total": sum(len(t) for t in base.values()),
        "violations_total": len(all_violations),
        "build_seconds": {"base": t_base, "refined": t_build},
        "tables": per_table,
        "api650_over_T1_range": [min(ratios), max(ratios)],
        "deckhand": _deckhand(tables),
        "hand_checks": _hand(tables),
    }
    text = json.dumps(summary, indent=1, default=float) + "\n"
    with open(docs / "summary.json", "w", encoding="utf-8", newline="\n") as fh:
        fh.write(text)
    print(text)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
