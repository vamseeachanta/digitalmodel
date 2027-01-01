#!/usr/bin/env python
"""Build the semisubmersible heave lookup tables.

Usage:
    python scripts/lookup/build_semisub_heave_table.py [--out reports/lookup/semisub_heave]
        [--docs docs/lookup/semisub_heave] [--workers 3]

Writes the four tables (CSV, Parquet when pyarrow imports, meta JSON) and the
violation list to ``--out`` (ignored by git), and ``summary.json`` to ``--docs``.
One process per table; the whole build takes a few minutes.
"""

from __future__ import annotations

import argparse
import json
import math
import random
import sys
import time
from concurrent.futures import ProcessPoolExecutor
from pathlib import Path

import numpy as np

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "src"))

from digitalmodel.lookup import check, save  # noqa: E402
from digitalmodel.lookup import semisub_heave as sh  # noqa: E402
from digitalmodel.naval_architecture.semisub_heave import _num  # noqa: E402

DECKHAND = ROOT / "tests" / "lookup" / "data" / "semisub_heave_deckhand_cells.json"

# Hand calculations shown in docs/lookup/semisub_heave/README.md (values to 7 figures).
HAND_CELLS = [
    ("H1 4 columns, mid", "columns_4",
     {"D_c": 12.0, "T": 20.0, "b_p": 12.0, "h_p": 8.0, "Ca": 1.5, "zeta": 0.05}, 24.81220),
    ("H2 4 columns, smallest", "columns_4",
     {"D_c": 6.0, "T": 13.0, "b_p": 6.0, "h_p": 4.0, "Ca": 0.5, "zeta": 0.05}, 19.02702),
    ("H3 6 columns", "columns_6",
     {"D_c": 15.0, "T": 25.0, "b_p": 18.0, "h_p": 10.0, "Ca": 1.0, "zeta": 0.05}, 21.36083),
    ("H4 8 columns, largest", "columns_8",
     {"D_c": 24.0, "T": 40.0, "b_p": 30.0, "h_p": 12.0, "Ca": 2.5, "zeta": 0.05}, 26.08801),
    ("H5 8 columns, small pontoons", "columns_8",
     {"D_c": 24.0, "T": 13.0, "b_p": 6.0, "h_p": 4.0, "Ca": 0.5, "zeta": 0.05}, 6.812653),
]
LOOKUP_COLUMNS = ("Tn_s", "Tc_s", "rao_T12_m_m", "rao_T20_m_m", "rao_res_m_m")
LOG_COLUMNS = ("rao_T12_log10", "rao_T20_log10", "rao_res_log10")


def _key(table, point):
    return tuple(float(point[a]) for a in table.inputs)


def _random_point(table, rng):
    p = {}
    for a, vals in table.axes.items():
        lo, hi = vals[0], vals[-1]
        p[a] = (math.exp(rng.uniform(math.log(lo), math.log(hi))) if a == "zeta"
                else rng.uniform(lo, hi))
    return p


def _check_count(n):
    if isinstance(n, bool) or not isinstance(n, int) or not 0 < n <= sys.maxsize:
        raise ValueError("accuracy points must be a positive integer")


def _stats(errors, prefix="rel"):
    median, p90 = np.quantile(errors, [0.5, 0.9])
    return {f"{prefix}_error_median": float(median), f"{prefix}_error_p90": float(p90),
            f"{prefix}_error_max": max(errors)}


def _accuracy(table, n_points, seed):
    _check_count(n_points)
    rng = random.Random(seed)
    pts = [_random_point(table, rng) for _ in range(n_points)]
    t0 = time.perf_counter()
    res = [sh.lookup_heave(table, list(LOOKUP_COLUMNS), **p) for p in pts]
    t_lookup = (time.perf_counter() - t0) / n_points
    t0 = time.perf_counter()
    direct = [sh.heave_cell(**p, n_columns=table.meta["n_columns"]) for p in pts]
    t_direct = (time.perf_counter() - t0) / n_points
    out = {"points": n_points, "lookup_us": t_lookup * 1e6, "direct_call_ms": t_direct * 1e3}

    def stats(pairs):
        errs = [abs(x - d) / abs(d) for x, d in pairs
                if math.isfinite(x) and math.isfinite(d) and d]
        if not errs:
            return None
        return {"cells": len(errs), **_stats(errs)}

    for col in LOOKUP_COLUMNS:
        s = stats((r.values[col], d[col]) for r, d in zip(res, direct))
        if s:
            out[col] = s
    for col in LOG_COLUMNS:
        logs = [sh.lookup_heave(table, [col], **p).values[col] for p in pts]
        lin = col.replace("_log10", "_m_m")
        s = stats((10.0 ** x, d[lin]) for x, d in zip(logs, direct))
        if s:
            out[f"{lin} via {col}"] = s
    return out


def _break_extent(violations):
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


def build_one(name, out_dir, points, n_accuracy):
    """Build, check and save one table; return its summary and the rows at ``points``."""
    _check_count(n_accuracy)
    t0 = time.perf_counter()
    base = sh.build_table(name, refine=False)
    t_base = time.perf_counter() - t0
    t0 = time.perf_counter()
    table = sh.build_table(name)
    t_build = time.perf_counter() - t0
    inv = sh.invariants()
    rep, brep = check(table, inv), check(base, inv)
    paths = save(table, Path(out_dir) / name)
    viol = [{"table": name, **v.__dict__} for v in rep.violations]
    no_tc = sum(1 for r in table if not r["has_cancellation"])
    overhang = sum(1 for r in table if r["column_overhangs"])
    summary = {
        "function": table.meta["function"],
        "n_columns": table.meta["n_columns"],
        "pontoon_length_m": table.meta["pontoon_length_m"],
        "build_seconds": {"base": t_base, "refined": t_build},
        "base": {"axes": {k: len(v) for k, v in base.axes.items()}, "cells": len(base),
                 "violations": {k: n for k, n in brep.counts().items() if n}},
        "refined": {
            "axes": {k: len(v) for k, v in table.axes.items()},
            "axis_ranges": {k: [v[0], v[-1]] for k, v in table.axes.items()},
            "cells": len(table),
            "function_calls": table.meta["function_calls"],
            "refine_passes": table.meta["refine_passes"],
            "refine_capped": table.meta["refine_capped"],
            "checked": rep.checked,
            "violations": {k: n for k, n in rep.counts().items() if n},
            "violating_cells": len(rep.cells()),
            "break_extent": _break_extent(viol),
            "cells_without_cancellation": no_tc,
            "cells_column_overhangs_pontoon": overhang,
            "ranges": {c: [min(r[c] for r in table), max(r[c] for r in table)]
                       for c in ("Tn_s", "displacement_t", "added_mass_t", "B_kn_s_m",
                                 "rao_res_m_m")},
            "file_bytes": {k: Path(p).stat().st_size for k, p in paths.items()},
        },
        "accuracy": _accuracy(table, n_accuracy, seed=241),
    }
    rows = {json.dumps(p, sort_keys=True): table[table.index[_key(table, p)]] for p in points}
    return name, summary, viol, rows


def _tool_error(name, value, reference):
    if name == "Tc_s" and reference is None and math.isnan(value):
        return 0.0
    value = _num(name, value, allow_zero=True)
    reference = _num(name, reference, allow_zero=True)
    if reference == 0:
        if value == 0:
            return 0.0
        raise ValueError(f"{name} has a zero reference for a nonzero result")
    return abs(value - reference) / abs(reference)


def build_rao(out_dir, n_accuracy):
    """Build, check and save the RAO curve table; compare it with the live tool call."""
    _check_count(n_accuracy)
    t0 = time.perf_counter()
    base = sh.build_rao_table(refine=False)
    table = sh.build_rao_table()
    t_build = time.perf_counter() - t0
    rep, brep = check(table, sh.rao_invariants()), check(base, sh.rao_invariants())
    paths = save(table, Path(out_dir) / "rao_curve")
    viol = [{"table": "rao_curve", **v.__dict__} for v in rep.violations]
    tn, tc = table[0]["Tn_s"], table[0]["Tc_s"]
    periods = table.axes["period_s"]
    rng = random.Random(242)
    errs = []
    for _ in range(n_accuracy):
        p = {"period_s": rng.uniform(5.0, 30.0),
             "zeta": math.exp(rng.uniform(math.log(0.005), math.log(0.5)))}
        d = sh.rao_curve_cell(**p, **sh.RAO_HULL)["rao_m_m"]
        lin = sh.lookup_heave(table, ["rao_m_m"], **p).values["rao_m_m"]
        lg = 10.0 ** sh.lookup_heave(table, ["rao_log10"], **p).values["rao_log10"]
        errs.append((abs(lin - d) / d, abs(lg - d) / d, abs(lin - d)))

    live = json.loads(DECKHAND.read_text(encoding="utf-8"))["live_call"]
    zeta = live["inputs"]["zeta"]
    worst = 0.0
    for r in live["rao_table"]:
        row = table[table.index[(float(r["period_s"]), zeta)]]
        worst = max(worst, _tool_error("rao_m_m", row["rao_m_m"], r["rao_m_m"]))
    summary = {
        "hull": sh.RAO_HULL,
        "build_seconds": t_build,
        "base": {"axes": {k: len(v) for k, v in base.axes.items()}, "cells": len(base),
                 "violations": {k: n for k, n in brep.counts().items() if n}},
        "refined": {
            "axes": {k: len(v) for k, v in table.axes.items()},
            "axis_ranges": {k: [v[0], v[-1]] for k, v in table.axes.items()},
            "cells": len(table),
            "refine_passes": table.meta["refine_passes"],
            "refine_capped": table.meta["refine_capped"],
            "checked": rep.checked,
            "violations": {k: n for k, n in rep.counts().items() if n},
            "file_bytes": {k: Path(p).stat().st_size for k, p in paths.items()},
        },
        "Tn_s": tn,
        "Tc_s": tc,
        "period_nodes_within_1s_of_Tc": sum(1 for t in periods if abs(t - tc) <= 1.0),
        "period_nodes_within_1s_of_Tn": sum(1 for t in periods if abs(t - tn) <= 1.0),
        "period_nodes_5_to_10s": sum(1 for t in periods if 5.0 <= t <= 10.0),
        "accuracy": {"points": n_accuracy, "rao_m_m": {
                         **_stats([e[0] for e in errs]), **_stats([e[2] for e in errs], "abs"),
                         "over_one_percent": sum(e[0] > 0.01 for e in errs)},
                     "rao_m_m via rao_log10": _stats([e[1] for e in errs])},
        "live_tool_rao_table_max_rel_diff": worst,
    }
    return summary, viol


def _deckhand(rows):
    doc = json.loads(DECKHAND.read_text(encoding="utf-8"))
    out, worst = [], {}
    for c in doc["cells"]:
        if c.get("finite_depth_known_cause"):
            continue
        row = rows[c["table"]][json.dumps(c["inputs"], sort_keys=True)]
        pairs = {"Aw_m2": c["waterplane_area_m2"], "added_mass_t": c["added_mass_t"],
                 "Tn_s": c["natural_period_s"], "Tc_s": c["cancellation_period_s"]}
        pairs.update({f"rao_T{int(t):02d}_m_m": v for t, v in c["rao_m_m"].items()})
        diffs = {k: _tool_error(k, row[k], v) for k, v in pairs.items()}
        for k, d in diffs.items():
            worst[k] = max(worst.get(k, 0.0), d)
        out.append({"table": c["table"], "inputs": c["inputs"], "tool_Tn_s": c["natural_period_s"],
                    "table_Tn_s": row["Tn_s"], "max_rel_diff": max(diffs.values())})
    return {"source": doc["note"], "server_commit": doc["server_commit"],
            "retrieved_utc": doc["retrieved_utc"], "cells": out, "max_rel_diff": worst}


def main(argv=None):
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--out", default=str(ROOT / "reports" / "lookup" / "semisub_heave"))
    ap.add_argument("--docs", default=str(ROOT / "docs" / "lookup" / "semisub_heave"))
    ap.add_argument("--workers", type=int, default=4)
    ap.add_argument("--accuracy-points", type=int, default=300)
    args = ap.parse_args(argv)
    if args.workers < 1 or not 0 < args.accuracy_points <= sys.maxsize:
        ap.error("--workers and --accuracy-points must be positive")
    out, docs = Path(args.out), Path(args.docs)
    out.mkdir(parents=True, exist_ok=True)
    docs.mkdir(parents=True, exist_ok=True)

    deck = json.loads(DECKHAND.read_text(encoding="utf-8"))["cells"]
    points = {name: [] for name in sh.TABLES}
    for _label, name, p, _hand in HAND_CELLS:
        points[name].append(p)
    for c in deck:
        points[c["table"]].append(c["inputs"])

    t0 = time.perf_counter()
    with ProcessPoolExecutor(max_workers=args.workers) as pool:
        rao_future = pool.submit(build_rao, str(out), 1000)
        futures = [pool.submit(build_one, name, str(out), points[name], args.accuracy_points)
                   for name in sh.TABLES]
        results = [f.result() for f in futures]
        rao_summary, rao_viol = rao_future.result()
    t_all = time.perf_counter() - t0

    per_table, all_violations, rows = {}, [], {}
    for name, summary, viol, r in results:
        per_table[name] = summary
        all_violations += viol
        rows[name] = r
    hand = []
    for label, name, p, value in HAND_CELLS:
        v = rows[name][json.dumps(p, sort_keys=True)]["Tn_s"]
        hand.append({"cell": label, "table": name, "inputs": p, "output": "Tn_s", "hand": value,
                     "table_value": v, "rel_diff": abs(v - value) / value})
    all_violations += rao_viol
    (out / "violations.json").write_text(json.dumps(all_violations, indent=0, default=str),
                                         encoding="utf-8")
    summary = {
        "rho_t_m3": sh.RHO,
        "g_m_s2": sh.G,
        "rao_periods_s": list(sh.RAO_PERIODS_S),
        "cells_refined_total": (sum(s["refined"]["cells"] for s in per_table.values())
                                + rao_summary["refined"]["cells"]),
        "cells_base_total": (sum(s["base"]["cells"] for s in per_table.values())
                             + rao_summary["base"]["cells"]),
        "violations_total": len(all_violations),
        "build_seconds_wall": t_all,
        "tables": per_table,
        "rao_curve": rao_summary,
        "deckhand": _deckhand(rows),
        "hand_checks": hand,
    }
    text = json.dumps(summary, indent=1, default=float) + "\n"
    with open(docs / "summary.json", "w", encoding="utf-8", newline="\n") as fh:
        fh.write(text)
    print(text)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
