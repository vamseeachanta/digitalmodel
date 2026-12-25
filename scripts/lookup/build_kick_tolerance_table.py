#!/usr/bin/env python
"""Build the static kick tolerance lookup tables.

Usage:
    python scripts/lookup/build_kick_tolerance_table.py [--out reports/lookup/kick_tolerance]
        [--docs docs/lookup/kick_tolerance]

Writes the two tables (CSV, Parquet when pyarrow imports, meta JSON) and the
violation list to ``--out`` (ignored by git), and ``summary.json`` to ``--docs``.
"""

from __future__ import annotations

import argparse
import json
import math
import random
import sys
import time
from collections import Counter
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "src"))

from digitalmodel.lookup import check, save  # noqa: E402
from digitalmodel.lookup import kick_tolerance as kt  # noqa: E402

DECKHAND = ROOT / "tests" / "lookup" / "data" / "kick_tolerance_deckhand_cells.json"

# Hand calculations worked in docs/lookup/kick_tolerance/README.md.
# (label, table, cell inputs, output column, hand value; None = refused)
HAND_CELLS = [
    ("H1 normal section", "kick",
     {"mw_ppg": 15.0, "rho_ppg": 2.0, "fg_ppg": 16.0, "ki_ppg": 0.5, "shoe_ft": 10000.0,
      "open_ft": 2500.0}, "volume_bbl", 3750.0 / 13.0 * 47.25 / 1029.4),
    ("H2 deep gas section", "kick",
     {"mw_ppg": 16.0, "rho_ppg": 0.2, "fg_ppg": 18.0, "ki_ppg": 1.0, "shoe_ft": 20000.0,
      "open_ft": 5000.0}, "volume_bbl", 15000.0 / 15.8 * 47.25 / 1029.4),
    ("H3 zero margin", "kick",
     {"mw_ppg": 15.0, "rho_ppg": 2.0, "fg_ppg": 15.0, "ki_ppg": 0.0, "shoe_ft": 10000.0,
      "open_ft": 2500.0}, "volume_bbl", 0.0),
    ("H4 KI equal to KI0", "kick",
     {"mw_ppg": 11.0, "rho_ppg": 2.0, "fg_ppg": 12.0, "ki_ppg": 0.5, "shoe_ft": 10000.0,
      "open_ft": 10000.0}, "volume_bbl", 0.0),
    ("H5 influx reaches the shoe", "kick",
     {"mw_ppg": 12.0, "rho_ppg": 2.0, "fg_ppg": 14.0, "ki_ppg": 0.0, "shoe_ft": 6000.0,
      "open_ft": 250.0}, "formula_height_ft", 1200.0),
    ("H6 17.5 in hole, 5 in pipe", "geometry",
     {"mw_ppg": 12.0, "rho_ppg": 2.0, "fg_ppg": 15.0, "ki_ppg": 0.5, "shoe_ft": 5000.0,
      "td_ft": 12000.0, "hole_in": 17.5, "pipe_in": 5.0}, "volume_bbl",
     9000.0 / 10.0 * (17.5 ** 2 - 25.0) / 1029.4),
    ("H7 shoe margin, H1 cell", "kick",
     {"mw_ppg": 15.0, "rho_ppg": 2.0, "fg_ppg": 16.0, "ki_ppg": 0.5, "shoe_ft": 10000.0,
      "open_ft": 2500.0}, "shoe_margin_psi", 520.0),
]

TOOL_FIELDS = {  # tool result field -> table column
    "kick_tolerance_bbl": "volume_bbl",
    "influx_height_ft": "influx_height_ft",
    "shoe_margin_psi": "shoe_margin_psi",
    "zero_volume_kick_intensity_ppg": "ki0_ppg",
    "annular_capacity_bbl_ft": "capacity_bbl_ft",
    "open_hole_length_ft": "open_hole_ft",
}


def row_at(table, point):
    return table[table.index[tuple(float(point[a]) for a in table.inputs)]]


def _hand(tables):
    out = []
    for label, name, point, col, hand in HAND_CELLS:
        r = row_at(tables[name], point)
        v = r[col]
        rel = abs(v - hand) / abs(hand) if hand else abs(v - hand)
        out.append({"cell": label, "table": name, "inputs": point, "output": col, "hand": hand,
                    "table_value": v, "status": r["status"], "diff": rel})
    return out


def _deckhand(tables):
    doc = json.loads(DECKHAND.read_text(encoding="utf-8"))
    cells, worst, mismatches = [], 0.0, 0
    for c in doc["cells"]:
        r = row_at(tables[c["table"]], c["inputs"])
        rec = {"label": c["label"], "table": c["table"], "table_status": r["status"]}
        if c["refused"]:
            rec["tool"] = "refused"
            agree = bool(r["refused"])
        else:
            res = c["result"]
            diffs = {}
            for f, col in TOOL_FIELDS.items():
                a, b = float(res[f]), float(r[col])
                diffs[f] = abs(a - b) / abs(b) if b else abs(a - b)
            worst = max(worst, max(diffs.values()))
            rec["tool_volume_bbl"] = res["kick_tolerance_bbl"]
            rec["table_volume_bbl"] = r["volume_bbl"]
            rec["max_rel_diff"] = max(diffs.values())
            vmin = c["tool_args"]["minimum_volume_bbl"]
            rec["tool_volume_pass"] = res["volume_pass_fail"]
            expect = (not r["no_tolerance"]) and r["volume_bbl"] >= vmin
            agree = (res["no_tolerance"] == bool(r["no_tolerance"])
                     and (res["volume_pass_fail"] == "PASS") == expect and not r["refused"])
        rec["agree"] = agree
        mismatches += not agree
        cells.append(rec)
    probes = [{"label": p["label"], "tool": "refused" if p["refused"] else {
        k: p["result"][k] for k in ("kick_tolerance_bbl", "no_tolerance", "volume_pass_fail")}}
        for p in doc["probes"]]
    return {"source": doc["note"], "server_commit": doc["server_commit"],
            "retrieved_utc": doc["retrieved_utc"], "cells": cells, "max_rel_diff": worst,
            "verdict_mismatches": mismatches, "probes": probes}


def _random_point(table, rng):
    return {a: rng.uniform(v[0], v[-1]) for a, v in table.axes.items()}


def _accuracy(table, n=4000, seed=226):
    """Lookup against direct calls at random points inside the grid."""
    rng = random.Random(seed)
    pts = [_random_point(table, rng) for _ in range(n)]
    t0 = time.perf_counter()
    res = [kt.lookup_kick(table, ["volume_bbl", "influx_height_ft"], **p) for p in pts]
    t_lookup = (time.perf_counter() - t0) / n
    t0 = time.perf_counter()
    direct = [kt.kick_cell(**p) for p in pts]
    t_direct = (time.perf_counter() - t0) / n
    kinds = Counter()
    errs = []
    for r, d in zip(res, direct):
        if r.flag_boundary:
            kinds["flag boundary (not trusted)"] += 1
            continue
        if r.flags.get("refused"):
            kinds["refused cell"] += 1
            # every corner refused: the direct call must refuse too
            kinds["refused cell, direct refuses"] += bool(d["refused"])
            continue
        if r.flags.get("no_tolerance"):
            kinds["no tolerance cell"] += 1
            kinds["no tolerance cell, direct 0"] += d["volume_bbl"] == 0.0
            continue
        kinds["tolerance cell"] += 1
        if d["refused"] or d["no_tolerance"]:
            kinds["tolerance cell, direct differs in regime"] += 1
            continue
        errs.append(abs(r.values["volume_bbl"] - d["volume_bbl"]) / d["volume_bbl"])
    errs.sort()
    q = (lambda f: errs[int(f * (len(errs) - 1))]) if errs else (lambda f: math.nan)
    return {"points": n, "lookup_us": t_lookup * 1e6, "direct_call_us": t_direct * 1e6,
            "kinds": dict(kinds), "tolerance_points_compared": len(errs),
            "rel_error_volume_median": q(0.5), "rel_error_volume_p90": q(0.9),
            "rel_error_volume_p99": q(0.99), "rel_error_volume_max": errs[-1] if errs else math.nan}


def _accuracy_where_tolerance(table, n=2000, seed=227, max_draws=400_000):
    """Random points whose direct call gives a tolerance: share trusted, and their error."""
    rng = random.Random(seed)
    trusted, untrusted, errs, draws = 0, 0, [], 0
    while trusted + untrusted < n and draws < max_draws:
        draws += 1
        p = _random_point(table, rng)
        d = kt.kick_cell(**p)
        if d["refused"] or d["no_tolerance"]:
            continue
        r = kt.lookup_kick(table, ["volume_bbl"], **p)
        if not r.trusted:
            untrusted += 1
            continue
        trusted += 1
        errs.append(abs(r.values["volume_bbl"] - d["volume_bbl"]) / d["volume_bbl"])
    errs.sort()
    q = (lambda f: errs[int(f * (len(errs) - 1))]) if errs else (lambda f: math.nan)
    return {"draws": draws, "points_with_tolerance": trusted + untrusted,
            "trusted": trusted, "untrusted_flag_boundary": untrusted,
            "rel_error_volume_median": q(0.5), "rel_error_volume_p90": q(0.9),
            "rel_error_volume_p99": q(0.99), "rel_error_volume_max": errs[-1] if errs else math.nan}


def _regime(status):
    return "tolerance" if status in ("tolerance", "meets minimum volume") else status


def _accuracy_kick_volume(table, n=4000, seed=228):
    """kick_volume (signed height, any hole and pipe) against direct calls."""
    rng = random.Random(seed)
    t_lookup = t_direct = 0.0
    agree = Counter()
    errs, errs_inner, herr = [], [], []
    for _ in range(n):
        p = _random_point(table, rng)
        p["td_ft"] = p["shoe_ft"] + p.pop("open_ft")
        hole = rng.uniform(6.0, 26.0)
        pipe = rng.uniform(2.875, min(9.5, hole - 1.0))
        t0 = time.perf_counter()
        r = kt.kick_volume(table, hole_in=hole, pipe_in=pipe, **p)
        t_lookup += time.perf_counter() - t0
        t0 = time.perf_counter()
        d = kt.geometry_cell(hole_in=hole, pipe_in=pipe, **p)
        t_direct += time.perf_counter() - t0
        same = _regime(r["status"]) == _regime(d["status"])
        agree["same regime" if same else "regime differs"] += 1
        if not same:
            agree["regime differs, near_boundary"] += r["near_boundary"]
        if same and _regime(d["status"]) == "tolerance":
            e = abs(r["volume_bbl"] - d["volume_bbl"]) / d["volume_bbl"]
            errs.append(e)
            herr.append(abs(r["influx_height_ft"] - d["influx_height_ft"]))
            if not r["near_boundary"]:
                errs_inner.append(e)
    def q(xs, f):
        xs = sorted(xs)
        return xs[int(f * (len(xs) - 1))] if xs else math.nan
    return {"points": n, "kick_volume_us": t_lookup / n * 1e6, "direct_call_us": t_direct / n * 1e6,
            "regimes": dict(agree), "tolerance_points": len(errs),
            "rel_error_volume_median": q(errs, 0.5), "rel_error_volume_p99": q(errs, 0.99),
            "rel_error_volume_max": max(errs) if errs else math.nan,
            "abs_error_height_ft_max": max(herr) if herr else math.nan,
            "tolerance_points_inside_one_regime": len(errs_inner),
            "rel_error_inside_median": q(errs_inner, 0.5), "rel_error_inside_p99": q(errs_inner, 0.99)}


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


def main(argv=None):
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--out", default=str(ROOT / "reports" / "lookup" / "kick_tolerance"))
    ap.add_argument("--docs", default=str(ROOT / "docs" / "lookup" / "kick_tolerance"))
    args = ap.parse_args(argv)
    out, docs = Path(args.out), Path(args.docs)
    out.mkdir(parents=True, exist_ok=True)
    docs.mkdir(parents=True, exist_ok=True)

    t0 = time.perf_counter()
    base = kt.build_all(refine=False)
    t_base = time.perf_counter() - t0
    t0 = time.perf_counter()
    tables = kt.build_all()
    t_build = time.perf_counter() - t0

    per_table, all_violations = {}, []
    for name in kt.TABLES:
        t, b = tables[name], base[name]
        rep, brep = check(t, kt.invariants(name)), check(b, kt.invariants(name))
        paths = save(t, out / name)
        viol = [{"table": name, **v.__dict__} for v in rep.violations]
        all_violations += viol
        per_table[name] = {
            "function": t.meta["function"],
            "fixed": t.fixed,
            "base": {"axes": {k: len(v) for k, v in b.axes.items()}, "cells": len(b),
                     "violations": {k: n for k, n in brep.counts().items() if n}},
            "refined": {
                "axes": {k: len(v) for k, v in t.axes.items()},
                "axis_ranges": {k: [v[0], v[-1]] for k, v in t.axes.items()},
                "cells": len(t),
                "refine_passes": t.meta["refine_passes"],
                "refine_capped": t.meta["refine_capped"],
                "status_counts": dict(Counter(r["status"].split(":")[0] for r in t)),
                "checked": rep.checked,
                "violations": {k: n for k, n in rep.counts().items() if n},
                "violating_cells": len(rep.cells()),
                "break_extent": _break_extent(viol),
                "file_bytes": {k: Path(p).stat().st_size for k, p in paths.items()},
            },
        }
    per_table["kick"]["accuracy"] = _accuracy(tables["kick"])
    per_table["kick"]["accuracy_where_tolerance"] = _accuracy_where_tolerance(tables["kick"])
    per_table["kick"]["accuracy_kick_volume"] = _accuracy_kick_volume(tables["kick"])
    (out / "violations.json").write_text(json.dumps(all_violations, indent=0, default=str),
                                         encoding="utf-8")
    probes = kt.run_probes()
    summary = {
        "cells_refined_total": sum(len(t) for t in tables.values()),
        "cells_base_total": sum(len(t) for t in base.values()),
        "violations_total": len(all_violations),
        "build_seconds": {"base": t_base, "refined": t_build},
        "tables": per_table,
        "deckhand": _deckhand(tables),
        "hand_checks": _hand(tables),
        "probes": {
            "total": len(probes),
            "as_expected": sum(p["as_expected"] for p in probes),
            "not_as_expected": [{k: p.get(k) for k in ("probe", "expected", "outcome", "cause",
                                                       "volume_bbl", "status", "error")}
                                for p in probes if not p["as_expected"]],
            "known_causes": kt.KNOWN_CAUSES,
        },
    }
    text = json.dumps(summary, indent=1, default=float) + "\n"
    with open(docs / "summary.json", "w", encoding="utf-8", newline="\n") as fh:
        fh.write(text)
    print(text)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
