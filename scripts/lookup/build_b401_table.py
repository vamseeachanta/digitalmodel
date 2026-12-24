#!/usr/bin/env python
"""Build the galvanic anode design (DNV-RP-B401) lookup tables.

Usage:
    python scripts/lookup/build_b401_table.py [--out reports/lookup/b401]
        [--docs docs/lookup/b401]

Writes the three anode tables (CSV, Parquet when pyarrow imports, meta JSON) and
the violation list to ``--out`` (ignored by git), and ``summary.json`` to ``--docs``.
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
from digitalmodel.lookup import b401  # noqa: E402

DECKHAND = ROOT / "tests" / "lookup" / "data" / "b401_deckhand_cells.json"

# Hand calculations shown in docs/lookup/b401/README.md:
# (label, table, node, category, mass kg, n, n_mass, n_initial, n_final, governing).
HAND_CELLS = [
    ("H1 stand-off, bare, temperate, >30-100 m", "stand_off",
     {"area_m2": 1000.0, "design_life_years": 25.0, "depth_m": 100.0, "temperature_c": 7.0},
     "bare", 9733.333, 54, 49, 54, 51, "initial"),
    ("H2 stand-off, cat. I, f_cf capped", "stand_off",
     {"area_m2": 1000.0, "design_life_years": 25.0, "depth_m": 100.0, "temperature_c": 7.0},
     "I", 7056.667, 51, 36, 6, 51, "final"),
    ("H3 stand-off, cat. III, tropical, 0-30 m", "stand_off",
     {"area_m2": 10000.0, "design_life_years": 20.0, "depth_m": 0.0, "temperature_c": 30.0},
     "III", 9538.667, 119, 48, 10, 119, "final"),
    ("H4 flush, cat. II, arctic, >300 m", "flush_mount",
     {"area_m2": 100.0, "design_life_years": 40.0, "depth_m": 1000.0, "temperature_c": -2.0},
     "II", 793.553, 32, 32, 2, 14, "mass"),
    ("H5 bracelet, bare, sub-tropical, 0-30 m", "bracelet",
     {"area_m2": 1000.0, "design_life_years": 10.0, "depth_m": 30.0, "temperature_c": 12.0},
     "bare", 4380.0, 98, 98, 82, 57, "mass"),
    ("H6 stand-off, cat. IV (2021), >100-300 m", "stand_off",
     {"area_m2": 100000.0, "design_life_years": 50.0, "depth_m": 300.0, "temperature_c": 20.0},
     "IV", 282266.667, 1412, 1412, 102, 1356, "mass"),
]


def _row_at(table, point):
    return table[table.index[tuple(float(point[a]) for a in table.inputs)]]


def _random_point(table, rng):
    p = {}
    for a, vals in table.axes.items():
        lo, hi = vals[0], vals[-1]
        p[a] = math.exp(rng.uniform(math.log(lo), math.log(hi))) if a == "area_m2" \
            else rng.uniform(lo, hi)
    return p


def _timing(name, table, n=1000, seed=401):
    rng = random.Random(seed)
    pts = [_random_point(table, rng) for _ in range(n)]
    cols = [f"mass_{c}" for c in b401.CATEGORIES]
    t0 = time.perf_counter()
    res = [b401.lookup_anodes(table, cols, **p) for p in pts]
    t_lookup = (time.perf_counter() - t0) / n
    t0 = time.perf_counter()
    direct = [b401.b401_cell(**p, anode=name) for p in pts]
    t_direct = (time.perf_counter() - t0) / n
    errs, errs_boundary = [], []
    for lr, d in zip(res, direct):
        e = max(abs(lr.values[c] - d[c]) / d[c] for c in cols)
        (errs if lr.trusted else errs_boundary).append(e)
    errs.sort()
    errs_boundary.sort()

    def pct(xs, f):
        return xs[int(f * (len(xs) - 1))] if xs else None

    return {
        "points": n,
        "lookup_us": t_lookup * 1e6,
        "direct_call_us": t_direct * 1e6,
        "trusted_points": len(errs),
        "rel_error_mass_median": pct(errs, 0.5),
        "rel_error_mass_p99": pct(errs, 0.99),
        "rel_error_mass_max": errs[-1] if errs else None,
        "flag_boundary_points": len(errs_boundary),
        "rel_error_mass_max_at_flag_boundary": errs_boundary[-1] if errs_boundary else None,
    }


def _deckhand(tables):
    doc = json.loads(DECKHAND.read_text(encoding="utf-8"))
    out = []
    for c in doc["cells"]:
        row, cat = _row_at(tables[c["table"]], c["inputs"]), c["category"]
        by_case = dict(c["number_of_anodes_by_case"])
        # The tool adds an anode where demand / output is a whole number that
        # binary arithmetic lands just above (28 A at 1 A per anode gives 29).
        demand = c["current_demand_a"]["initial"]
        output = c["one_anode"]["initial_current_output_a"]
        overcount = (demand / output).is_integer() and by_case["initial_current"] == \
            demand / output + 1
        if overcount:
            by_case["initial_current"] -= 1
        counts_match = (
            row[f"n_{cat}"] == c["number_of_anodes"]
            and row[f"n_mass_{cat}"] == by_case["mass"]
            and row[f"n_initial_{cat}"] == by_case["initial_current"]
            and row[f"n_final_{cat}"] == by_case["final_current"]
            and row[f"governing_{cat}"] == c["governing_case"]
        )
        cur = c["current_demand_a"]
        out.append({
            "table": c["table"], "category": cat, "inputs": c["inputs"],
            "tool_n": c["number_of_anodes"], "table_n": row[f"n_{cat}"],
            "tool_mass_kg": c["required_total_net_anode_mass_kg"],
            "table_mass_kg": row[f"mass_{cat}"],
            "mass_abs_diff_kg": abs(row[f"mass_{cat}"] - c["required_total_net_anode_mass_kg"]),
            "counts_and_governing_match": counts_match,
            "tool_initial_count_one_over_whole_ratio": overcount,
            "currents_match": (cur["initial"], cur["mean"], cur["final"])
            == (row[f"I_ci_{cat}"], row[f"I_cm_{cat}"], row[f"I_cf_{cat}"]),
            "resistances_match": (c["one_anode"]["initial_resistance_ohm"],
                                  c["one_anode"]["final_resistance_ohm"])
            == (row["R_initial_ohm"], row["R_final_ohm"]),
        })
    return {
        "source": doc["note"],
        "cells": out,
        "all_counts_match": all(o["counts_and_governing_match"] for o in out),
        "tool_overcounts": [[o["table"], o["category"]] for o in out
                            if o["tool_initial_count_one_over_whole_ratio"]],
        "all_currents_match": all(o["currents_match"] for o in out),
        "all_resistances_match": all(o["resistances_match"] for o in out),
        "max_mass_abs_diff_kg": max(o["mass_abs_diff_kg"] for o in out),
    }


def _hand(tables):
    out = []
    for label, name, point, cat, mass, n, nm, ni, nf, gov in HAND_CELLS:
        r = _row_at(tables[name], point)
        got = (r[f"mass_{cat}"], r[f"n_{cat}"], r[f"n_mass_{cat}"], r[f"n_initial_{cat}"],
               r[f"n_final_{cat}"], r[f"governing_{cat}"])
        out.append({"cell": label, "table": name, "inputs": point, "category": cat,
                    "hand": [mass, n, nm, ni, nf, gov], "table_values": list(got),
                    "match": abs(got[0] - mass) <= 1e-3 and got[1:] == (n, nm, ni, nf, gov)})
    return out


def main(argv=None):
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--out", default=str(ROOT / "reports" / "lookup" / "b401"))
    ap.add_argument("--docs", default=str(ROOT / "docs" / "lookup" / "b401"))
    args = ap.parse_args(argv)
    out, docs = Path(args.out), Path(args.docs)
    out.mkdir(parents=True, exist_ok=True)
    docs.mkdir(parents=True, exist_ok=True)

    t0 = time.perf_counter()
    base = b401.build_all(refine=False)
    t_base = time.perf_counter() - t0
    t0 = time.perf_counter()
    tables = b401.build_all()
    t_build = time.perf_counter() - t0

    per_table, all_violations = {}, []
    for name in b401.TABLES:
        t, b = tables[name], base[name]
        rep, brep = check(t, b401.invariants()), check(b, b401.invariants())
        paths = save(t, out / name)
        all_violations += [{"table": name, **v.__dict__} for v in rep.violations]
        t0 = time.perf_counter()
        ed = b401.edition_check(b)
        per_table[name] = {
            "function": t.meta["function"],
            "anode": t.meta["anode"],
            "base": {"axes": {k: len(v) for k, v in b.axes.items()}, "cells": len(b),
                     "violations": sum(brep.counts().values())},
            "refined": {
                "axes": {k: len(v) for k, v in t.axes.items()},
                "axis_ranges": {k: [v[0], v[-1]] for k, v in t.axes.items()},
                "cells": len(t),
                "refine_passes": t.meta["refine_passes"],
                "refine_capped": t.meta["refine_capped"],
                "invariants_checked": len(rep.checked),
                "comparisons": sum(rep.checked.values()),
                "violations": sum(rep.counts().values()),
                "violating_cells": len(rep.cells()),
                "file_bytes": {k: Path(p).stat().st_size for k, p in paths.items()},
            },
            "flag_counts": {f: sum(1 for r in t if r.get(f)) for f in t.flags
                            if f in b401.FLAGS},
            "governing_counts": {c: {g: sum(1 for r in t if r[f"governing_{c}"] == g)
                                     for g in ("mass", "initial", "final")}
                                 for c in b401.CATEGORIES},
            "edition_check": {"editions": ed["editions"], "cells": ed["cells"],
                              "differences": len(ed["differences"]),
                              "seconds": time.perf_counter() - t0},
            "timing": _timing(name, t),
        }
    (out / "violations.json").write_text(json.dumps(all_violations, indent=0, default=str),
                                         encoding="utf-8")
    summary = {
        "edition": b401.EDITION,
        "edition_category_IV": b401.EDITION_IV,
        "resistivity_ohm_m": b401.RESISTIVITY_OHM_M,
        "categories": list(b401.CATEGORIES),
        "cells_refined_total": sum(len(t) for t in tables.values()),
        "cells_base_total": sum(len(t) for t in base.values()),
        "violations_total": len(all_violations),
        "build_seconds": {"base": t_base, "refined": t_build},
        "tables": per_table,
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
