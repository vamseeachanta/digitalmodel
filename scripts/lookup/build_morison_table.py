#!/usr/bin/env python
"""Build the Morison wave and current load lookup tables (P14 module 19).

Usage:
    python scripts/lookup/build_morison_table.py [--out reports/lookup/morison]
        [--docs docs/lookup/morison] [--points 150] [--workers 12]

Builds every table of :mod:`digitalmodel.lookup.morison` in parallel processes,
writes the tables (CSV, Parquet when pyarrow imports, meta JSON) and their
violation lists to ``--out`` (ignored by git), and ``summary.json`` to ``--docs``.
"""

from __future__ import annotations

import argparse
import json
import math
import os
import random
import statistics
import sys
import time
from concurrent.futures import ProcessPoolExecutor
from pathlib import Path

# One BLAS thread per worker process: each cell solves a small system, and with
# 12 workers the default thread pool per process made a cell several times slower.
for _var in ("OMP_NUM_THREADS", "OPENBLAS_NUM_THREADS", "MKL_NUM_THREADS"):
    os.environ.setdefault(_var, "1")

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "src"))

from digitalmodel.lookup.invariants import check  # noqa: E402
from digitalmodel.lookup.table import read_csv, save  # noqa: E402
from digitalmodel.lookup import morison as ml  # noqa: E402

DECKHAND = ROOT / "tests" / "lookup" / "data" / "morison_deckhand_cells.json"
RHO = 1025.0
G = 9.80665

#: Output whose interpolation error is reported, per table kind.
ACCURACY = {"member": ["rough_shear_kn", "rough_otm_knm"], "coeff": ["total_shear_kn"],
            "elevation": ["rough_n_per_m"], "pile": ["shear_kn"], "instant": ["total_n_per_m"]}


def _direct(name, point):
    kind = ml._kind(name)
    if kind == "member":
        return ml.member_cell(**point, current_m_s=ml._current_of(name))
    if kind == "coeff":
        return ml.coeff_cell(**point, case=name.split("_", 1)[1])
    if kind == "elevation":
        return ml.elevation_cell(**point, current_m_s=ml._current_of(name))
    if kind == "pile":
        return ml.pile_cell(**point)
    return ml.instant_cell(**point)


def accuracy(table, name, n, seed):
    if type(n) is not int or n <= 0:
        raise ValueError("accuracy needs a positive integer sample count")
    rng = random.Random(seed)
    out = {}
    for output in ACCURACY[ml._kind(name)]:
        errs, untrusted, skipped, t_lookup, t_direct = [], 0, 0, 0.0, 0.0
        for _ in range(n):
            p = {a: rng.uniform(v[0], v[-1]) for a, v in table.axes.items()}
            t0 = time.perf_counter()
            res = ml.lookup_load(table, [output], **p)
            t_lookup += time.perf_counter() - t0
            if not res.trusted:
                untrusted += 1
                continue
            t0 = time.perf_counter()
            want = _direct(name, p)[output]
            t_direct += time.perf_counter() - t0
            got = res.values[output]
            if not (math.isfinite(want) and math.isfinite(got)) or want == 0:
                skipped += 1
                continue
            errs.append(abs(got / want - 1.0))
        errs.sort()
        k = len(errs)
        out[output] = {
            "points": n, "trusted": k + skipped, "untrusted": untrusted, "nan_or_zero": skipped,
            "rel_error_median": statistics.median(errs) if errs else None,
            "rel_error_p90": errs[min(k - 1, int(0.9 * k))] if errs else None,
            "rel_error_max": errs[-1] if errs else None,
            "lookup_us": 1e6 * t_lookup / n, "direct_ms": 1e3 * t_direct / max(k + skipped, 1),
        }
    return out


def build_one(args):
    name, out, points = args
    t0 = time.perf_counter()
    table = ml.build_table(name)
    secs = time.perf_counter() - t0
    save(table, Path(out) / name)
    s = check_one(table, name, out, secs)
    if points:
        s["accuracy"] = accuracy(table, name, points, seed=len(name) * 1009)
    return name, s


def check_one(table, name, out, secs):
    """Invariant check of one table; writes its violation list and returns its summary."""
    rep = check(table, ml.invariants(name))
    (Path(out) / f"{name}.violations.json").write_text(json.dumps(
        [{"invariant": v.invariant, "cells": v.cells, "detail": v.detail} for v in rep.violations],
        indent=1) + "\n", encoding="utf-8", newline="\n")
    s = {
        "cells": len(table),
        "function": table.meta["function"],
        "fixed": {k: v for k, v in table.fixed.items()},
        "axes": {a: {"values": len(v), "min": v[0], "max": v[-1]} for a, v in table.axes.items()},
        "refine_passes": table.meta["refine_passes"],
        "refine_capped": table.meta["refine_capped"],
        "max_cells": table.meta["max_cells"],
        "build_seconds": round(secs, 1),
        "invariants_checked": rep.checked,
        "invariant_breaks": {k: v for k, v in rep.counts().items() if v},
        "breaks_total": len(rep.violations),
    }
    for f in table.flags:
        s.setdefault("flag_cells", {})[f] = sum(bool(r.get(f)) for r in table)
    if "solver_error" in table.flags or "solver_error" in table.outputs:
        # The stream-function exception per cell, by type (a text column is a flag of the table).
        errs = [r.get("solver_error") for r in table]
        s["solver_error_cells"] = {e: errs.count(e) for e in sorted({e for e in errs if e and e == e})}
    s["known_cause_issues"] = sorted({ml.KNOWN_BREAKS[k] for k in s["invariant_breaks"] if k in ml.KNOWN_BREAKS})
    return s


# ---------------------------------------------------------------------------
# Hand calculations (independent closed forms, shown in the README)
# ---------------------------------------------------------------------------
def k_hand(period, depth):
    """Linear dispersion omega^2 = g k tanh(k d), by Newton from the deep-water guess."""
    period = ml._checked("period_s", period)
    depth = ml._checked("depth_m", depth)
    w2 = (2 * math.pi / period) ** 2
    k = w2 / G
    for _ in range(100):
        f = G * k * math.tanh(k * depth) - w2
        df = G * math.tanh(k * depth) + G * k * depth / math.cosh(k * depth) ** 2
        k_new = k - f / df
        if abs(k_new - k) < 1e-15 * k:
            break
        k = k_new
    return k_new


def hand_cells():
    out = []
    # H1 Deckhand example on the instant table
    D, U, a, cd, cm, cl = 0.4239, 1.0, 0.5, 0.7, 3.29, 0.9
    out.append(("H1 drag, Deckhand example", "instant",
                dict(diameter_m=D, velocity_m_s=U, acceleration_m_s2=a, cd=cd, cm=cm, cl=cl),
                "drag_n_per_m", 0.5 * RHO * cd * D * abs(U) * U))
    out.append(("H1 inertia, Deckhand example", "instant",
                dict(diameter_m=D, velocity_m_s=U, acceleration_m_s2=a, cd=cd, cm=cm, cl=cl),
                "inertia_n_per_m", RHO * cm * math.pi / 4 * D**2 * a))
    out.append(("H1 lift, Deckhand example", "instant",
                dict(diameter_m=D, velocity_m_s=U, acceleration_m_s2=a, cd=cd, cm=cm, cl=cl),
                "lift_n_per_m", 0.5 * RHO * cl * D * U**2))
    # H2-H4 coeff_airy_none: H 2 m, T 16 s, d 300 m, linear, no stretching (to still water level)
    H, T, d = 2.0, 16.0, 300.0
    k = k_hand(T, d)
    w = 2 * math.pi / T
    amp = H / 2
    kd = k * d
    # inertia shear: rho Cm A integral w^2 a cosh(k(z+d))/sinh(kd) dz = rho Cm A g a tanh(kd)
    out.append(("H2 inertia shear, Airy to SWL, D 1 m, Cm 1.6", "coeff_airy_none",
                dict(diameter_m=1.0, cd=0.0, cm=1.6), "inertia_shear_kn",
                RHO * 1.6 * math.pi / 4 * G * amp * math.tanh(kd) / 1e3))
    # drag shear at the crest: 0.5 rho Cd D (w a / sinh kd)^2 integral cosh^2(ks) ds, s 0..d
    i_cosh2 = math.sinh(2 * kd) / (4 * k) + d / 2
    out.append(("H3 drag shear, Airy to SWL, D 2 m, Cd 1.05", "coeff_airy_none",
                dict(diameter_m=2.0, cd=1.05, cm=0.0), "drag_shear_kn",
                0.5 * RHO * 1.05 * 2.0 * (w * amp / math.sinh(kd)) ** 2 * i_cosh2 / 1e3))
    # inertia moment: rho Cm A w^2 a / sinh(kd) integral s cosh(ks) ds = ... (d sinh kd / k - (cosh kd - 1) / k^2)
    out.append(("H4 inertia moment, Airy to SWL, D 1 m, Cm 2.0", "coeff_airy_none",
                dict(diameter_m=1.0, cd=0.0, cm=2.0), "inertia_otm_knm",
                RHO * 2.0 * math.pi / 4 * w**2 * amp / math.sinh(kd)
                * (d * math.sinh(kd) / k - (math.cosh(kd) - 1) / k**2) / 1e3))
    # H5 elevation_u0 at the seabed, linear cell H 2 m, T 18 s, d 200 m (Wheeler maps the seabed to itself)
    H, T, d = 2.0, 18.0, 200.0
    k = k_hand(T, d)
    w = 2 * math.pi / T
    amp = H / 2
    p = dict(z_over_d=-1.0, height_m=H, period_s=T, depth_m=d)
    out.append(("H5 seabed drag per metre, Cd 1, D 1 m", "elevation_u0", p, "drag_n_per_m",
                0.5 * RHO * 1.0 * 1.0 * (w * amp / math.sinh(k * d)) ** 2))
    out.append(("H5 seabed inertia per metre, Cm 1, D 1 m", "elevation_u0", p, "inertia_n_per_m",
                RHO * math.pi / 4 * w**2 * amp / math.sinh(k * d)))
    # H6 pile inertia amplitude (Airy, to SWL): rho Cm A g a tanh(kd)
    H, T, d, D = 2.0, 8.0, 100.0, 1.0
    k = k_hand(T, d)
    out.append(("H6 pile inertia amplitude, Cm 2, D 1 m", "pile",
                dict(height_m=H, period_s=T, depth_m=d, diameter_m=D), "inertia_amplitude_kn",
                RHO * 2.0 * math.pi / 4 * D**2 * G * H / 2 * math.tanh(k * d) / 1e3))
    return out


def main(argv=None):
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--out", default=str(ROOT / "reports" / "lookup" / "morison"))
    ap.add_argument("--docs", default=str(ROOT / "docs" / "lookup" / "morison"))
    ap.add_argument("--points", type=int, default=150)
    ap.add_argument("--workers", type=int, default=12)
    ap.add_argument("--reuse", action="store_true",
                    help="re-check the tables already in --out (no rebuild); keep build times and "
                         "accuracy from the existing summary.json")
    args = ap.parse_args(argv)
    if args.points < 0:
        ap.error("--points must be non-negative")
    out, docs = Path(args.out), Path(args.docs)
    out.mkdir(parents=True, exist_ok=True)
    docs.mkdir(parents=True, exist_ok=True)

    t0 = time.perf_counter()
    names = ml.table_names()
    summary = {"tables": {}, "total_cells": 0}
    if args.reuse:
        old = json.loads((docs / "summary.json").read_text(encoding="utf-8"))
        tables = {n: read_csv(out / f"{n}.csv") for n in names}
        for n in names:
            s = check_one(tables[n], n, out, old["tables"][n]["build_seconds"])
            if "accuracy" in old["tables"][n]:
                s["accuracy"] = old["tables"][n]["accuracy"]
                # Older builds counted every untrusted point, including NaN-only cells.
                for stats in s["accuracy"].values():
                    if "untrusted_flag_boundary" in stats:
                        stats["untrusted"] = stats.pop("untrusted_flag_boundary")
            summary["tables"][n] = s
        summary["build_seconds"] = old["build_seconds"]
    else:
        with ProcessPoolExecutor(max_workers=args.workers) as pool:
            for name, s in pool.map(build_one, [(n, str(out), args.points) for n in names]):
                summary["tables"][name] = s
                print(name, s["cells"], "breaks", s["breaks_total"], "capped", s["refine_capped"],
                      f"{s['build_seconds']} s", flush=True)
        summary["build_seconds"] = round(time.perf_counter() - t0, 1)
        tables = {n: read_csv(out / f"{n}.csv") for n in names}
    summary["tables"] = {n: summary["tables"][n] for n in names}
    summary["total_cells"] = sum(s["cells"] for s in summary["tables"].values())
    summary["breaks_total"] = sum(s["breaks_total"] for s in summary["tables"].values())

    # Hand calculations against table nodes
    hand = []
    for label, name, point, output, value in hand_cells():
        t = tables[name]
        pos = t.index.get(tuple(float(point[a]) for a in t.inputs))
        node = t[pos][output] if pos is not None else None
        direct = _direct(name, point)[output]
        hand.append({"cell": label, "table": name, "inputs": point, "output": output, "hand": value,
                     "table_value": node, "module": direct, "rel_diff": abs(direct / value - 1.0),
                     "table_node": pos is not None})
    summary["hand_cells"] = hand

    # Deckhand tool against the instant table nodes
    doc = json.loads(DECKHAND.read_text(encoding="utf-8"))
    t = tables["instant"]
    worst, exact, n = 0.0, 0, 0
    for c in doc["cells"]:
        row = t[t.index[tuple(float(c["inputs"][a]) for a in t.inputs)]]
        for tool_key, col in (("drag_n_per_m", "drag_n_per_m"), ("inertia_n_per_m", "inertia_n_per_m"),
                              ("total_horizontal_n_per_m", "total_n_per_m"), ("lift_n_per_m", "lift_n_per_m")):
            a, b = c["result"][tool_key], row[col]
            n += 1
            exact += a == b
            if b != 0:
                worst = max(worst, abs(a / b - 1.0))
            elif a != 0:
                worst = math.inf
    summary["deckhand"] = {"tool": "morison_pipe_loads", "cells": len(doc["cells"]), "values": n,
                           "exact": exact, "max_rel_diff": worst, "code_commit": doc["code_commit"],
                           "retrieved": doc["retrieved"],
                           "cells_with_warnings": sum(bool(c.get("warnings")) for c in doc["cells"])}

    # Out-of-range input probes
    probes = ml.range_probes()
    for p in probes:
        clean = p["refused"] and p["error"] == "ValueError"
        p["known_cause_issue"] = None if clean else ml.KNOWN_CAUSES.get((p["function"], p["input"]))
    summary["range_probes"] = probes

    (docs / "summary.json").write_text(json.dumps(summary, indent=1, default=str) + "\n",
                                       encoding="utf-8", newline="\n")
    print(json.dumps({k: summary[k] for k in ("total_cells", "breaks_total", "build_seconds")}))
    return summary


if __name__ == "__main__":
    main()
