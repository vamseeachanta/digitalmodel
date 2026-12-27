#!/usr/bin/env python
"""Build the S-lay strain lookup table.

Usage:
    python scripts/lookup/build_slay_strain_table.py [--out reports/lookup/slay_strain]
        [--docs docs/lookup/slay_strain]

Writes the table (CSV, Parquet when pyarrow imports, meta JSON) and the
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
from digitalmodel.lookup import slay_strain as sl  # noqa: E402

DECKHAND = ROOT / "tests" / "lookup" / "data" / "slay_strain_deckhand_cells.json"

# Hand calculations shown in docs/lookup/slay_strain/README.md (linear-elastic
# sagbend stress; H6 is past the proportional limit, so its sagbend stress is
# an elastic upper bound and is not compared).
HAND_CELLS = [
    ("H1", {"R": 150.0, "depth": 300.0, "OD": 0.3239, "H_kN": 500.0}, "X65",
     {"w_N_per_m": 376.950, "sagbend_radius_m": 1326.43, "sagbend_strain": 1.22094e-4,
      "overbend_strain": 1.07967e-3, "top_tension_kN": 613.085, "ob_util": 0.50754,
      "api_util": 0.145076, "sb_util": 0.158797}),
    ("H2", {"R": 100.0, "depth": 1000.0, "OD": 0.508, "H_kN": 1000.0}, "X70",
     {"w_N_per_m": 927.235, "sagbend_radius_m": 1078.48, "sagbend_strain": 2.35518e-4,
      "overbend_strain": 2.54e-3, "top_tension_kN": 1927.23, "ob_util": 1.03028,
      "api_util": 0.448915, "sb_util": 0.267842}),
    ("H3", {"R": 20.0, "depth": 300.0, "OD": 0.3239, "H_kN": 200.0}, "X65",
     {"sagbend_radius_m": 530.574, "overbend_strain": 8.0975e-3, "ob_util": 3.27764,
      "api_util": 0.71258, "sb_util": 0.203251}),
    ("H4", {"R": 200.0, "depth": 3000.0, "OD": 0.4064, "H_kN": 2000.0}, "X70",
     {"w_N_per_m": 593.430, "sagbend_strain": 6.02925e-5, "top_tension_kN": 3780.29,
      "ob_util": 0.650732, "api_util": 1.28988, "sb_util": 0.65139}),
    ("H5", {"R": 40.0, "depth": 10.0, "OD": 0.0603, "H_kN": 5.0}, "X52",
     {"w_N_per_m": 13.0646, "sagbend_strain": 7.87797e-5, "overbend_strain": 7.5375e-4,
      "ob_util": 0.389966, "api_util": 0.06633, "sb_util": 0.0814519}),
    ("H6", {"R": 175.0, "depth": 2000.0, "OD": 1.2192, "H_kN": 1500.0}, "X70",
     {"w_N_per_m": 5340.87, "sagbend_strain": 2.17053e-3, "overbend_strain": 3.48343e-3,
      "ob_util": 1.38842, "api_util": 1.04739}),
]
HAND_TOL = 2e-5  # the hand values carry 6 significant figures

# No rounding exemption after #6423. Retain the historical half-unit diagnostic.
KNOWN_CAUSES = {}
ROUNDING_UNIT = 1e-6


def _row_at(table, point):
    return table[table.index[tuple(float(point[a]) for a in table.inputs)]]


def _col(name, grade):
    return {"ob_util": f"ob_util_{grade}", "api_util": f"api_util_{grade}",
            "sb_util": f"sb_util_{grade}"}.get(name, name)


def _hand(table):
    out = []
    for label, point, grade, expect in HAND_CELLS:
        row = _row_at(table, point)
        for name, hand in expect.items():
            v = row[_col(name, grade)]
            out.append({"cell": label, "inputs": point, "grade": grade, "output": _col(name, grade),
                        "hand": hand, "table_value": v, "rel_diff": abs(v - hand) / abs(hand)})
    return out


def _rounding(table):
    """Largest SLayConfig strain error, absolute and relative, and its zero strains."""
    worst = {"overbend": [0.0, 0.0], "sagbend": [0.0, 0.0]}
    zeros = 0
    for r in table:
        for k, exact, got in (("overbend", r["OD"] / (2 * r["R"]), r["cfg_overbend_strain"]),
                              ("sagbend", r["sagbend_strain"], r["cfg_sagbend_strain"])):
            e = abs(got - exact)
            worst[k][0] = max(worst[k][0], e)
            worst[k][1] = max(worst[k][1], e / exact)
            zeros += got == 0.0
    return {"max_abs_error": {k: v[0] for k, v in worst.items()},
            "max_rel_error": {k: v[1] for k, v in worst.items()},
            "strains_returned_as_zero": zeros,
            "all_within_half_unit": all(v[0] <= 0.5 * ROUNDING_UNIT * (1 + 1e-9)
                                        for v in worst.values())}


def _deckhand(table):
    doc = json.loads(DECKHAND.read_text(encoding="utf-8"))
    out, worst, verdicts = [], 0.0, 0
    pairs = (("sagbend_strain", "api_sagbend_strain"), ("overbend_strain", "api_overbend_strain"),
             ("sagbend_utilisation", "api_sag_util"), ("overbend_utilisation", "api_over_util"))
    for c in doc["cells"]:
        row, g, res = _row_at(table, c["inputs"]), c["grade"], c["result"]
        rel = {}
        for tool, col in pairs:
            col = col if col.endswith("strain") else f"{col}_{g}"
            t, v = res[tool], row[col]
            rel[tool] = abs(v - t) / abs(t)
            worst = max(worst, rel[tool])
        agree = res["pass_fail"] == ("PASS" if row[f"api_pass_{g}"] else "FAIL")
        verdicts += agree
        out.append({"inputs": c["inputs"], "grade": g, "tool_pass_fail": res["pass_fail"],
                    "table_api_pass": row[f"api_pass_{g}"], "rel_diff": rel,
                    "verdict_agrees": agree})
    return {"source": doc["note"], "server_commit": doc["server_commit"],
            "retrieved_utc": doc["retrieved_utc"], "cells": out, "max_rel_diff": worst,
            "verdicts_agree": verdicts, "cells_checked": len(out)}


def _random_point(table, rng):
    return {a: math.exp(rng.uniform(math.log(v[0]), math.log(v[-1])))
            for a, v in table.axes.items()}


def _timing(table, n=1000, seed=214):
    rng = random.Random(seed)
    pts = [_random_point(table, rng) for _ in range(n)]
    cols = ["overbend_strain", "sagbend_strain", "ob_util_X65", "api_util_X65", "sb_util_X65"]
    t0 = time.perf_counter()
    res = [sl.lookup_slay(table, cols, **p) for p in pts]
    t_lookup = (time.perf_counter() - t0) / n
    t0 = time.perf_counter()
    direct = [sl.slay_cell(**p) for p in pts]
    t_direct = (time.perf_counter() - t0) / n
    out = {"points": n, "lookup_us": t_lookup * 1e6, "direct_call_us": t_direct * 1e6,
           "points_across_a_flag_boundary": sum(1 for r in res if r.flag_boundary)}
    for col in cols:
        errs = sorted(abs(r.values[col] - d[col]) / abs(d[col]) for r, d in zip(res, direct))
        out[f"rel_error_{col}_median"] = statistics.median(errs)
        out[f"rel_error_{col}_p99"] = errs[int(0.99 * (len(errs) - 1))]
    return out


def main(argv=None):
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--out", default=str(ROOT / "reports" / "lookup" / "slay_strain"))
    ap.add_argument("--docs", default=str(ROOT / "docs" / "lookup" / "slay_strain"))
    args = ap.parse_args(argv)
    out, docs = Path(args.out), Path(args.docs)
    out.mkdir(parents=True, exist_ok=True)
    docs.mkdir(parents=True, exist_ok=True)

    t0 = time.perf_counter()
    base = sl.build_table(refine=False)
    t_base = time.perf_counter() - t0
    t0 = time.perf_counter()
    table = sl.build_table()
    t_build = time.perf_counter() - t0

    rep, brep = check(table, sl.invariants()), check(base, sl.invariants())
    paths = save(table, out / "slay_strain")
    viol = [v.__dict__ for v in rep.violations]
    (out / "violations.json").write_text(json.dumps(viol, indent=0, default=str), encoding="utf-8")
    counts = {k: n for k, n in rep.counts().items() if n}
    unexplained = sorted(set(counts) - set(KNOWN_CAUSES))
    summary = {
        "cells": len(table),
        "base_cells": len(base),
        "axes": {k: len(v) for k, v in table.axes.items()},
        "axis_ranges": {k: [v[0], v[-1]] for k, v in table.axes.items()},
        "base_axes": {k: len(v) for k, v in base.axes.items()},
        "refine_passes": table.meta["refine_passes"],
        "refine_capped": table.meta["refine_capped"],
        "max_cells": table.meta["max_cells"],
        "build_seconds": {"base": t_base, "refined": t_build},
        "fixed_inputs": sl.FIXED,
        "grades": table.meta["grades"],
        "invariants_checked": rep.checked,
        "violations": counts,
        "violations_base": {k: n for k, n in brep.counts().items() if n},
        "violations_total": len(rep.violations),
        "violating_cells": len(rep.cells()),
        "known_causes": KNOWN_CAUSES,
        "unexplained_invariants": unexplained,
        "slayconfig_rounding": _rounding(table),
        "pass_cells": {f: sum(1 for r in table if r[f]) for f in sl.FLAGS},
        "file_bytes": {k: Path(p).stat().st_size for k, p in paths.items()},
        "timing": _timing(table),
        "deckhand": _deckhand(table),
        "hand_checks": _hand(table),
        "hand_tolerance": HAND_TOL,
    }
    text = json.dumps(summary, indent=1, default=float) + "\n"
    with open(docs / "summary.json", "w", encoding="utf-8", newline="\n") as fh:
        fh.write(text)
    print(text)
    parity = summary["deckhand"]
    return 0 if (not unexplained and not summary["violations_base"]
                 and parity["verdicts_agree"] == parity["cells_checked"] == 15
                 and parity["max_rel_diff"] <= 1e-12
                 and all(c["rel_diff"] <= HAND_TOL for c in summary["hand_checks"])) else 1


if __name__ == "__main__":
    raise SystemExit(main())
