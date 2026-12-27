#!/usr/bin/env python
"""Build the DNV-RP-F109 absolute lateral static stability lookup table.

Usage:
    python scripts/lookup/build_f109_table.py [--out reports/lookup/f109]
        [--docs docs/lookup/f109] [--capture-deckhand URL]

Writes the table (CSV, Parquet when pyarrow imports, meta JSON) and the
violation list to ``--out`` (ignored by git), and ``summary.json`` to ``--docs``.
``--capture-deckhand URL`` first calls the Deckhand MCP tool ``stability_weight``
at the cells in DECKHAND_CELLS and rewrites
``tests/lookup/data/f109_deckhand_cells.json`` (needs network access).
"""

from __future__ import annotations

import argparse
import collections
import datetime as _dt
import json
import math
import random
import sys
import time
from pathlib import Path
from urllib.request import Request, urlopen

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "src"))

from digitalmodel.lookup import check, save  # noqa: E402
from digitalmodel.lookup import f109 as F  # noqa: E402

DECKHAND = ROOT / "tests" / "lookup" / "data" / "f109_deckhand_cells.json"

# Hand calculations shown in docs/lookup/f109/README.md: (label, inputs, soil, ratio by hand).
HAND_CELLS = [
    ("H1 KC 19, clay", dict(W_s=500.0, D=0.5, Hs=4.0, Tp=11.0, V_ref=0.5, mu=0.6), "clay", 0.218473),
    ("H2 no current", dict(W_s=5000.0, D=1.0, Hs=7.0, Tp=15.0, V_ref=0.0, mu=0.2), "clay", 0.153478),
    ("H3 current-dominated, coarse sand", dict(W_s=500.0, D=0.25, Hs=2.0, Tp=8.0, V_ref=1.0, mu=0.4),
     "coarse_sand", 0.645794),
    ("H4a low KC, Hs 0.5", dict(W_s=500.0, D=0.5, Hs=0.5, Tp=6.0, V_ref=1.0, mu=0.6), "clay", 0.0492823),
    ("H4b low KC, Hs 1.0", dict(W_s=500.0, D=0.5, Hs=1.0, Tp=6.0, V_ref=1.0, mu=0.6), "clay", 0.0917937),
    ("H5 large pipe, storm", dict(W_s=20000.0, D=1.5, Hs=10.0, Tp=20.0, V_ref=1.5, mu=1.0), "clay", 0.268109),
]

# Table nodes sent to the Deckhand tool stability_weight (gamma_SC 1, no passive resistance).
DECKHAND_CELLS = [
    (dict(W_s=500.0, D=0.5, Hs=4.0, Tp=11.0, V_ref=0.5, mu=0.6), "clay"),
    (dict(W_s=500.0, D=0.5, Hs=4.0, Tp=11.0, V_ref=0.5, mu=0.6), "coarse_sand"),
    (dict(W_s=5000.0, D=1.0, Hs=7.0, Tp=15.0, V_ref=0.0, mu=0.2), "clay"),
    (dict(W_s=500.0, D=0.25, Hs=2.0, Tp=8.0, V_ref=1.0, mu=0.4), "coarse_sand"),
    (dict(W_s=500.0, D=0.5, Hs=0.5, Tp=6.0, V_ref=1.0, mu=0.6), "clay"),
    (dict(W_s=500.0, D=0.5, Hs=1.0, Tp=6.0, V_ref=1.0, mu=0.6), "clay"),
    (dict(W_s=20000.0, D=1.5, Hs=10.0, Tp=20.0, V_ref=1.5, mu=1.0), "clay"),
    (dict(W_s=20000.0, D=0.25, Hs=2.0, Tp=8.0, V_ref=1.0, mu=0.4), "fine_sand"),
    (dict(W_s=5000.0, D=0.5, Hs=4.0, Tp=11.0, V_ref=0.5, mu=0.6), "medium_sand"),
    (dict(W_s=500.0, D=0.1, Hs=1.0, Tp=8.0, V_ref=0.25, mu=1.0), "clay"),
    (dict(W_s=5000.0, D=1.0, Hs=4.0, Tp=11.0, V_ref=1.5, mu=0.1), "coarse_sand"),
    (dict(W_s=50.0, D=0.1, Hs=0.5, Tp=4.0, V_ref=0.0, mu=0.6), "clay"),
]


def _row_at(table, point):
    return table[table.index[tuple(float(point[a]) for a in table.inputs)]]


def _tool_args(row, soil):
    return {
        "submerged_weight_n_per_m": row["W_s"],
        "horizontal_peak_n_per_m": row[f"F_H_{soil}"],
        "lift_peak_n_per_m": row[f"F_Z_{soil}"],
        "mu_soil": row["mu"],
        "gamma_sc": F.FIXED["gamma_SC"],
    }


def _rpc(url, request_id, method, params):
    body = dict(jsonrpc="2.0", id=request_id, method=method, params=params)
    req = Request(url, data=json.dumps(body, allow_nan=False).encode(), headers={
        "Content-Type": "application/json", "Accept": "application/json, text/event-stream"})
    time.sleep(0.4)
    with urlopen(req, timeout=30) as resp:
        if resp.headers.get_content_type() == "text/event-stream":
            msg = None
            for line in resp:
                if line.startswith(b"data:"):
                    msg = json.loads(line[5:].strip())
                    if msg.get("id") == request_id:
                        break
        else:
            msg = json.load(resp)
    if not msg or msg.get("id") != request_id or "error" in msg:
        raise ValueError(f"RPC {request_id} failed: {msg and msg.get('error')}")
    return msg["result"]


def capture_deckhand(url):
    cells = []
    commits = set()
    for i, (point, soil) in enumerate(DECKHAND_CELLS):
        row = F.f109_cell(**point)
        row.update(point)
        args = _tool_args(row, soil)
        reply = _rpc(url, i + 1, "tools/call", {"name": "stability_weight", "arguments": args})
        item = {"inputs": point, "soil": soil, "tool_args": args}
        if reply.get("isError"):
            item["error"] = reply["content"][0]["text"]
        else:
            obj = reply.get("structuredContent") or json.loads(reply["content"][0]["text"])
            commits.add(obj.get("code", {}).get("commit"))
            item["result"] = obj["result"]
            item["warnings"] = obj.get("warnings", [])
        cells.append(item)
    doc = {
        "note": "Deckhand MCP tool stability_weight, called at table nodes with the table's peak loads",
        "captured": _dt.date.today().isoformat(),
        "server_commits": sorted(c for c in commits if c),
        "cells": cells,
    }
    DECKHAND.parent.mkdir(parents=True, exist_ok=True)
    with open(DECKHAND, "w", encoding="utf-8", newline="\n") as fh:
        fh.write(json.dumps(doc, indent=1) + "\n")
    return doc


def compare_deckhand(table):
    doc = json.loads(DECKHAND.read_text(encoding="utf-8"))
    out, worst = [], 0.0
    for c in doc["cells"]:
        row = _row_at(table, c["inputs"])
        s = c["soil"]
        if "error" in c:
            out.append({"inputs": c["inputs"], "soil": s, "error": c["error"]})
            continue
        r = c["result"]
        pairs = {
            "required_weight_n_per_m": (row[f"required_{s}"], r["required_weight_n_per_m"]),
            "weight_margin_ratio": (row[f"ratio_{s}"], r["weight_margin_ratio"]),
            "utilisation": (row[f"util_{s}"], max(r["lateral_utilisation"], r["vertical_utilisation"])),
        }
        rel = max(abs(a - b) / abs(a) for a, b in pairs.values())
        worst = max(worst, rel)
        # The tool withholds its verdict (null) while one of its unit checks warns.
        withheld = r["is_stable"] is None
        out.append({"inputs": c["inputs"], "soil": s, "table_ratio": row[f"ratio_{s}"],
                    "tool_ratio": r["weight_margin_ratio"], "max_rel_diff": rel,
                    "verdict_withheld": withheld,
                    "stable_match": None if withheld
                    else bool(row[f"stable_{s}"]) == bool(r["is_stable"]),
                    "governing_match": row[f"governing_{s}"] == r["governing_check"],
                    "warnings": len(c.get("warnings", []))})
    return {"source": doc["note"], "captured": doc["captured"], "server_commits": doc["server_commits"],
            "cells": out, "max_rel_diff": worst,
            "errors": sum(1 for o in out if "error" in o),
            "verdicts_withheld": sum(1 for o in out if o.get("verdict_withheld")),
            "all_stable_match": all(o.get("stable_match") in (True, None) for o in out),
            "all_governing_match": all(o.get("governing_match", True) for o in out)}


def _hand(table):
    out = []
    for label, point, soil, hand in HAND_CELLS:
        v = _row_at(table, point)[f"ratio_{soil}"]
        out.append({"cell": label, "inputs": point, "soil": soil, "hand_ratio": hand,
                    "table_ratio": v, "rel_diff": abs(v - hand) / hand})
    return out


def _timing(table, n=1000, seed=109):
    rng = random.Random(seed)
    log_axes = {"W_s", "D", "Hs", "Tp", "mu"}
    pts = []
    for _ in range(n):
        p = {}
        for a, vals in table.axes.items():
            lo, hi = vals[0], vals[-1]
            p[a] = math.exp(rng.uniform(math.log(lo), math.log(hi))) if a in log_axes \
                else rng.uniform(lo, hi)
        pts.append(p)
    # Raw interpolation (verify=False) for the error figures; the default lookup
    # then replaces every interpolated pass by a direct call.
    t0 = time.perf_counter()
    res = [F.lookup_stability(table, ["ratio_clay"], verify=False, **p) for p in pts]
    t_lookup = (time.perf_counter() - t0) / n
    t0 = time.perf_counter()
    res_v = [F.lookup_stability(table, ["ratio_clay"], **p) for p in pts]
    t_verified = (time.perf_counter() - t0) / n
    F._wave.cache_clear()
    t0 = time.perf_counter()
    cells = [F.f109_cell(**p) for p in pts]
    t_direct = (time.perf_counter() - t0) / n
    errs, errs_b, errs_n = [], [], []
    for lr, c in zip(res, cells):
        q = c["ratio_clay"]
        e = abs(lr.values["ratio_clay"] - q) / q  # lookup_stability: log10 required, exact in W_s
        (errs if lr.trusted else errs_b).append(e)
        if lr.trusted and lr.flags.get("low_kc") is False:
            errs_n.append(e)
    false_raw = [i + 1 for i, (lr, c) in enumerate(zip(res, cells))
                 if lr.trusted and lr.values["ratio_clay"] >= 1 > c["ratio_clay"]]
    false_low_kc = sum(1 for i in false_raw if res[i - 1].flags.get("low_kc"))
    false_verified = sum(1 for lr, c in zip(res_v, cells)
                         if lr.values["ratio_clay"] >= 1 > c["ratio_clay"])
    for xs in (errs, errs_b, errs_n):
        xs.sort()

    def pct(xs, f):
        return xs[int(f * (len(xs) - 1))] if xs else None

    def stats(xs):
        return {"points": len(xs), "median": pct(xs, 0.5), "p99": pct(xs, 0.99),
                "max": xs[-1] if xs else None}

    return {"points": n, "lookup_us": t_lookup * 1e6, "direct_call_us": t_direct * 1e6,
            "lookup_verified_us": t_verified * 1e6,
            "verified_calls": sum(1 for lr in res_v if lr.verified),
            "false_passes_trusted_raw": {"draws": false_raw, "low_kc": false_low_kc},
            "false_passes_verified": false_verified,
            "rel_error_trusted": stats(errs),
            "rel_error_trusted_outside_low_kc": stats(errs_n),
            "rel_error_at_flag_boundary": stats(errs_b)}


def _breaks(table, rep):
    causes = collections.Counter(F.break_cause(table, v) for v in rep.violations)
    per_inv = rep.counts()
    worst = None
    for v in rep.violations:
        a, b = v.values
        if worst is None or b / a > worst["factor"]:
            worst = {"invariant": v.invariant, "cells": v.cells, "ratios": [a, b], "factor": b / a}
    return {"by_invariant": {k: n for k, n in per_inv.items() if n}, "causes": dict(causes),
            "largest_rise": worst}


def main(argv=None):
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--out", default=str(ROOT / "reports" / "lookup" / "f109"))
    ap.add_argument("--docs", default=str(ROOT / "docs" / "lookup" / "f109"))
    ap.add_argument("--capture-deckhand", metavar="URL")
    args = ap.parse_args(argv)
    out, docs = Path(args.out), Path(args.docs)
    out.mkdir(parents=True, exist_ok=True)
    docs.mkdir(parents=True, exist_ok=True)
    if args.capture_deckhand:
        capture_deckhand(args.capture_deckhand)

    t0 = time.perf_counter()
    base = F.build_table(refine=False)
    t_base = time.perf_counter() - t0
    t0 = time.perf_counter()
    table = F.build_table()
    t_build = time.perf_counter() - t0
    inv = F.f109_invariants()
    rep, brep = check(table, inv), check(base, inv)
    paths = save(table, out / "f109_absolute")
    (out / "violations.json").write_text(
        json.dumps([v.__dict__ for v in rep.violations], indent=0, default=str), encoding="utf-8")
    summary = {
        "fixed": F.FIXED,
        "soils_z0_m": F.SOILS,
        "functions": table.meta["functions"],
        "base": {"axes": base.axes, "cells": len(base), "violations": len(brep.violations),
                 "breaks": _breaks(base, brep)},
        "refined": {
            "axes": {k: len(v) for k, v in table.axes.items()},
            "axis_ranges": {k: [v[0], v[-1]] for k, v in table.axes.items()},
            "cells": len(table),
            "refine_passes": table.meta["refine_passes"],
            "refine_capped": table.meta["refine_capped"],
            "max_cells": table.meta["max_cells"],
            "checked": rep.checked,
            "violations": len(rep.violations),
            "breaks": _breaks(table, rep),
            "file_bytes": {k: Path(p).stat().st_size for k, p in paths.items()},
        },
        "flag_counts": {"low_kc": sum(1 for r in table if r["low_kc"])},
        "stable_counts": {s: sum(1 for r in table if r[f"stable_{s}"]) for s in F.SOILS},
        "governing_counts": dict(collections.Counter(r["governing_clay"] for r in table)),
        "build_seconds": {"base": t_base, "refined": t_build},
        "hand_checks": _hand(table),
        "deckhand": compare_deckhand(table),
        "timing": _timing(table),
    }
    text = json.dumps(summary, indent=1, default=float) + "\n"
    with open(docs / "summary.json", "w", encoding="utf-8", newline="\n") as fh:
        fh.write(text)
    print(text)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
