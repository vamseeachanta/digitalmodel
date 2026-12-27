#!/usr/bin/env python
"""Build the pipeline thermal expansion lookup tables (restrained force, end expansion).

Usage:
    python scripts/lookup/build_thermal_expansion_table.py [--out reports/lookup/thermal_expansion]
        [--docs docs/lookup/thermal_expansion] [--points 400]

Writes the three tables (CSV, Parquet when pyarrow imports, meta JSON) and the
violation lists to ``--out`` (ignored by git), and ``summary.json`` to ``--docs``.
"""

from __future__ import annotations

import argparse
import json
import math
from numbers import Integral
import random
import statistics
import sys
import time
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "src"))

from digitalmodel.lookup import check, save  # noqa: E402
from digitalmodel.lookup import thermal_expansion as te  # noqa: E402

DECKHAND = ROOT / "tests" / "lookup" / "data" / "thermal_deckhand_cells.json"

H_MAIN = {"delta_t_k": 100.0, "delta_p_mpa": 0.0, "od_m": 0.6096, "d_over_t": 20.0,
          "smys_mpa": 450.0, "axial_friction": 0.3, "submerged_weight_n_m": 1_000.0}
H_MAIN_P = {**H_MAIN, "delta_p_mpa": 20.0}
# Hand calculations shown in docs/lookup/thermal_expansion/README.md.
# (label, table, point, output, hand value)
HAND_CELLS = [
    ("H1 thermal force E A alpha dT", "main", H_MAIN, "restrained_force_mn", 13.4304204),
    ("H2 restrained force with 20 MPa", "main", H_MAIN_P, "restrained_force_mn", 15.3216959),
    ("H3 anchor length S_fr / (mu W)", "main", H_MAIN, "anchor_length_m", 44768.0679),
    ("H4 end expansion alpha dT L_a / 2", "main", H_MAIN, "end_expansion_m", 26.1893197),
    ("H5 hoop stress 2 dp A_i / A_s", "main", H_MAIN_P, "hoop_stress_mpa", 170.526316),
    ("H5 true longitudinal stress", "main", H_MAIN_P, "longitudinal_stress_mpa", -191.032105),
    ("H5 von Mises, outer surface", "main", H_MAIN_P, "von_mises_outer_mpa", 313.286595),
    ("H5 hoop stress at the bore dp (D^2 + d^2) / (D^2 - d^2)", "main", H_MAIN_P,
     "hoop_stress_bore_mpa", 190.526316),
    ("H5 von Mises, governing (bore)", "main", H_MAIN_P, "von_mises_mpa", 331.028805),
    ("H6 lay tension above the thermal force: clipped", "lay",
     {"delta_t_k": 10.0, "delta_p_mpa": 0.0, "lay_tension_mn": 5.0}, "restrained_force_mn", 0.0),
    ("H7 lay table S_fr", "lay",
     {"delta_t_k": 100.0, "delta_p_mpa": 25.0, "lay_tension_mn": 5.0}, "restrained_force_mn", 5.96841304),
    ("H7 lay table anchor length", "lay",
     {"delta_t_k": 100.0, "delta_p_mpa": 25.0, "lay_tension_mn": 5.0}, "anchor_length_m", 5968.41304),
    ("H7 lay table end expansion", "lay",
     {"delta_t_k": 100.0, "delta_p_mpa": 25.0, "lay_tension_mn": 5.0}, "end_expansion_m", 2.23432577),
    ("H8 lay tension 20 MN, no load: wall tension H / A_s", "lay",
     {"delta_t_k": 0.0, "delta_p_mpa": 0.0, "lay_tension_mn": 20.0}, "longitudinal_stress_mpa",
     519.348748),
]
HAND_REL = 1e-7  # hand values are printed to 9 significant figures


def _direct(name, point):
    return {"main": te.thermal_cell, "scaled": te.scaled_cell, "lay": te.lay_cell}[name](**point)


def _random_point(table, rng, log_axes):
    p = {}
    for a, vals in table.axes.items():
        lo, hi = vals[0], vals[-1]
        p[a] = (math.exp(rng.uniform(math.log(lo), math.log(hi))) if a in log_axes
                else rng.uniform(lo, hi))
    return p


def _check_points(n):
    if isinstance(n, bool) or not isinstance(n, Integral) or not 0 < n <= sys.maxsize:
        raise ValueError("points must be a positive integer that fits in a list")


def accuracy(table, name, output, n, rng, log_axes=()):
    _check_points(n)
    errs, untrusted, zero = [], 0, 0
    worst_rel = worst_abs = None  # (rel, abs, point, table value, direct value)
    for _ in range(n):
        p = _random_point(table, rng, log_axes)
        res = te.lookup_thermal(table, [output], **p)
        if not res.trusted:
            untrusted += 1
            continue
        got, want = res.values[output], _direct(name, p)[output]
        err = abs(got - want)
        rel = None if want == 0.0 else abs(got / want - 1.0)
        here = {"rel_error": rel, "abs_error": err, "point": p, "table": got, "direct": want}
        if worst_abs is None or err > worst_abs["abs_error"]:
            worst_abs = here
        if rel is None:
            zero += 1
            continue
        errs.append(rel)
        if worst_rel is None or rel > worst_rel["rel_error"]:
            worst_rel = here
    errs.sort()
    k = len(errs)
    # the largest relative and the largest absolute error are reported at their own points
    return {"output": output, "points": n, "trusted": k + zero, "untrusted_flag_boundary": untrusted,
            "direct_zero": zero, "abs_error_max": worst_abs["abs_error"] if worst_abs else None,
            "rel_error_median": statistics.median(errs) if errs else None,
            "rel_error_p99": errs[min(k - 1, int(0.99 * k))] if errs else None,
            "rel_error_max": errs[-1] if errs else None,
            "rel_error_max_at": worst_rel, "abs_error_max_at": worst_abs}


def main(argv=None):
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--out", default=str(ROOT / "reports" / "lookup" / "thermal_expansion"))
    ap.add_argument("--docs", default=str(ROOT / "docs" / "lookup" / "thermal_expansion"))
    ap.add_argument("--points", type=int, default=400)
    args = ap.parse_args(argv)
    _check_points(args.points)
    out, docs = Path(args.out), Path(args.docs)
    out.mkdir(parents=True, exist_ok=True)
    docs.mkdir(parents=True, exist_ok=True)

    t0 = time.perf_counter()
    tables = {"main": te.build_main_table(), "scaled": te.build_scaled_table(),
              "lay": te.build_lay_table()}
    invariants = {"main": te.main_invariants, "scaled": te.scaled_invariants,
                  "lay": te.lay_invariants}
    summary = {"tables": {}, "total_cells": 0,
               "constants": {"E_pa": te.E_PA, "nu": te.NU, "alpha_per_k": te.ALPHA_PER_K},
               "grades_smys_mpa": dict(zip(te.GRADES, te.MAIN_AXES["smys_mpa"]))}
    for name, table in tables.items():
        save(table, out / name)
        rep = check(table, invariants[name]())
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
            "invariants": len(rep.checked),
            "checks": sum(rep.checked.values()),
            "invariants_checked": rep.checked,
            "invariant_breaks": rep.counts(),
            "breaks_total": len(rep.violations),
        }
        if "elastic" in table.flags:
            summary["tables"][name]["elastic_cells"] = sum(bool(r["elastic"]) for r in table)
        summary["total_cells"] += len(table)
    summary["tables"]["lay"]["pipe"] = tables["lay"].meta["pipe"]
    summary["tables"]["lay"]["clipped_cells"] = sum(not r["in_compression"] for r in tables["lay"])
    summary["build_seconds"] = round(time.perf_counter() - t0, 1)

    # Hand calculations
    hand = []
    for label, name, point, output, value in HAND_CELLS:
        table = tables[name]
        node = table.index.get(tuple(float(point[a]) for a in table.inputs))
        got = table[node][output] if node is not None else _direct(name, point)[output]
        rel = abs(got / value - 1.0) if value else abs(got)
        hand.append({"cell": label, "table": name, "inputs": point, "output": output,
                     "hand": value, "table_value": got, "rel_diff": rel,
                     "agrees": rel <= HAND_REL, "table_node": node is not None})
    summary["hand_cells"] = hand

    # Deckhand tool against the table nodes
    doc = json.loads(DECKHAND.read_text(encoding="utf-8"))
    m = tables["main"]
    diffs, end_diffs = [], []
    for c in doc["cells"]:
        row = m[m.index[tuple(float(c["inputs"][a]) for a in m.inputs)]]
        diffs.append(abs(c["free_growth_m"] - row["free_growth_anchor_m"]) / row["free_growth_anchor_m"])
        if c["inputs"]["delta_p_mpa"] == 0.0:
            end_diffs.append(abs(0.5 * c["free_growth_m"] - row["end_expansion_m"]) / row["end_expansion_m"])
    summary["deckhand"] = {"tool": "thermal_growth", "captured": doc["captured"], "cells": len(doc["cells"]),
                           "exact_matches": sum(d == 0 for d in diffs),
                           "max_rel_diff_free_growth": max(diffs),
                           "zero_pressure_cells": len(end_diffs),
                           "max_rel_diff_half_tool_vs_end_expansion": max(end_diffs)}

    # Accuracy of interpolation (random points)
    rng = random.Random(1515)
    logs = set(te.MAIN_SCALE)
    summary["accuracy"] = {
        f"main {o}": accuracy(m, "main", o, args.points, rng, logs)
        for o in ("restrained_force_per_od2_mn_m2", "end_expansion_x_fa_per_od2_n_m2",
                  "von_mises_ratio", "restrained_force_mn", "end_expansion_m")
    }
    summary["accuracy"].update({
        f"scaled {o}": accuracy(tables["scaled"], "scaled", o, args.points, rng, {"d_over_t"})
        for o in ("restrained_force_per_od2_mn_m2", "end_expansion_x_fa_per_od2_n_m2",
                  "von_mises_mpa")
    })

    probes = te.range_probes()
    for pr in probes:
        pr["known_cause_issue"] = te.KNOWN_CAUSES.get((pr["function"], pr["input"]))
    summary["range_probes"] = probes

    (docs / "summary.json").write_text(json.dumps(summary, indent=1, default=str) + "\n",
                                       encoding="utf-8", newline="\n")
    print(json.dumps({k: summary[k] for k in ("total_cells", "build_seconds")}))
    for name, s in summary["tables"].items():
        print(name, s["cells"], "breaks", s["breaks_total"], "capped", s["refine_capped"],
              "passes", s["refine_passes"], "checks", s["checks"])
    print("hand", [(h["cell"], h["agrees"], h["table_node"]) for h in hand])
    print("deckhand", summary["deckhand"])
    print("accuracy", json.dumps(summary["accuracy"], indent=1))
    return summary


if __name__ == "__main__":
    main()
