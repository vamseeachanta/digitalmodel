#!/usr/bin/env python
"""Build the bending with external pressure lookup tables (P14 module 20).

Usage:
    python scripts/lookup/build_bending_pressure_tables.py [--out reports/lookup/bending_pressure]
        [--docs docs/lookup/bending_pressure] [--points 2000]

Writes both tables (CSV, Parquet when pyarrow imports, meta JSON) and their
violation lists to ``--out`` (ignored by git), and ``summary.json`` to ``--docs``.
"""

from __future__ import annotations

import argparse
import collections
import json
import math
import random
import statistics
import sys
import time
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "src"))

from digitalmodel.common.validate import positive  # noqa: E402
from digitalmodel.lookup.invariants import check  # noqa: E402
from digitalmodel.lookup.table import save  # noqa: E402
from digitalmodel.lookup import bending_pressure as bp  # noqa: E402

DECKHAND = ROOT / "tests" / "lookup" / "data" / "bending_pressure_deckhand_cells.json"

# Hand calculations shown in docs/lookup/bending_pressure/README.md, each to 6
# significant figures: (label, F101 inputs in axis order, safety class, module
# utilisation, reference utilisation). Since #6415 both are UF of the
# DNV-OS-F101 (2013) Sec. 5 D607 form; the README keeps the legacy values.
HAND_F101 = [
    ("H1 moment only", (20.0, 0.0, 400.0, 0.0, 448.0), "normal", 0.632305, 0.632305),
    ("H2 pressure only", (20.0, 20.0, 0.0, 0.0, 448.0), "normal", 0.496011, 0.496011),
    ("H3 tension only", (30.0, 0.0, 0.0, 3000.0, 358.0), "high", 2.01202, 2.01202),
    ("H4 moment, compression and pressure", (15.0, 30.0, 700.0, -1000.0, 482.0), "low", 1.25560, 1.25560),
    ("H6 legacy screen passed, D607 form fails", (20.0, 20.0, 400.0, 0.0, 448.0), "normal", 1.12832, 1.12832),
]
# (label, API inputs in axis order, column, utilisation)
HAND_API = [
    ("A1 seamless installation", (20.0, 10.0, 0.002, 0.005, 448.0), "seamless_installation", 0.739575),
    ("A2 DSAW in place", (40.0, 5.0, 0.001, 0.01, 358.0), "dsaw_in_place", 1.70563),
]


def _stats(errs):
    errs = sorted(errs)
    k = len(errs)
    if not k:
        return None
    return {"median": statistics.median(errs), "p99": errs[min(k - 1, int(0.99 * k))], "max": errs[-1]}


def accuracy(table, cell, col, n, rng):
    """Interpolation error of ``col`` at random points where the table is trusted.

    Error is absolute in utilisation, counted only where the direct value is
    at most 2 (the refinement cap): above that the grid is left coarse.
    """
    if type(n) is not int or n < 1:
        raise ValueError("points must be a positive integer")
    errs, untrusted, t_lookup, t_direct, k = [], 0, 0.0, 0.0, 0
    for _ in range(n):
        p = {a: rng.uniform(v[0], v[-1]) for a, v in table.axes.items()}
        t0 = time.perf_counter()
        res = bp.lookup_checked(table, [col], **p)
        t_lookup += time.perf_counter() - t0
        if not res.trusted:
            untrusted += 1
            continue
        t0 = time.perf_counter()
        want = cell(**p)[col]
        t_direct += time.perf_counter() - t0
        k += 1
        if want <= bp.UTIL_CAP:
            errs.append(abs(res.values[col] - want))
    return {"points": n, "trusted": k, "untrusted_flag_boundary": untrusted,
            "flags": list(table.flags),
            "compared_util_at_most_2": len(errs), "abs_error": _stats(errs),
            "lookup_us": 1e6 * t_lookup / n, "direct_us": 1e6 * t_direct / max(k, 1)}


def _violations(rep):
    return [{"invariant": v.invariant, "cells": v.cells, "detail": v.detail,
             "cause": bp.known_cause(v)} for v in rep.violations]


def _axes(table):
    return {a: {"values": len(v), "min": v[0], "max": v[-1]} for a, v in table.axes.items()}


def main(argv=None):
    """Build the comparison from CLI arguments and positive finite recorded SMYS in MPa."""
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--out", default=str(ROOT / "reports" / "lookup" / "bending_pressure"))
    ap.add_argument("--docs", default=str(ROOT / "docs" / "lookup" / "bending_pressure"))
    ap.add_argument("--points", type=int, default=2000)
    args = ap.parse_args(argv)
    if args.points < 1:
        ap.error("--points must be a positive integer")
    out, docs = Path(args.out), Path(args.docs)
    out.mkdir(parents=True, exist_ok=True)
    docs.mkdir(parents=True, exist_ok=True)
    t0 = time.perf_counter()
    summary: dict = {}

    # Reproduce the published comparison at the recorded strengths even
    # when the default material grades change.
    doc = json.loads(DECKHAND.read_text(encoding="utf-8"))
    strengths = {
        positive("smys_mpa", c["inputs"]["smys_mpa"])
        for c in [*doc["cells"], doc["live_check"]]
    }
    grid = {"smys_mpa": sorted(strengths)}

    # -- F101 table ----------------------------------------------------------
    f101 = bp.build_f101_table(grid)
    save(f101, out / "f101_combined")
    rep = check(f101, bp.f101_invariants())
    viol = _violations(rep)
    (out / "f101_combined.violations.json").write_text(
        json.dumps(viol, indent=1) + "\n", encoding="utf-8", newline="\n")
    causes = collections.Counter(v["cause"] for v in viol)
    thin = [v for v in viol if v["cause"] == "thin_wall_plastic_moment"]
    flips = {sc: [r for r in f101 if r[f"pass_{sc}"] and not r[f"ref_pass_{sc}"]] for sc in bp.SAFETY_CLASSES}
    summary["f101"] = {
        "cells": len(f101),
        "functions": f101.meta["functions"],
        "fixed": {k: f101.meta[k] for k in ("D_m", "p_i_mpa", "f_0", "E_mpa", "nu")},
        "axes": _axes(f101),
        "refine_passes": f101.meta["refine_passes"],
        "refine_capped": f101.meta["refine_capped"],
        "max_cells": f101.meta["max_cells"],
        "invariants_checked": rep.checked,
        "invariant_breaks": {k: v for k, v in rep.counts().items() if v},
        "breaks_total": len(viol),
        "breaks_by_cause": dict(causes),
        "thin_wall_breaks_max_d_t": max((max(c["D_t"] for c in v["cells"]) for v in thin), default=None),
        "thin_wall_breaks_columns": sorted({v["invariant"].split(" ")[0] for v in thin}),
        "pass_cells": {sc: sum(1 for r in f101 if r[f"pass_{sc}"]) for sc in bp.SAFETY_CLASSES},
        "reference_pass_cells": {sc: sum(1 for r in f101 if r[f"ref_pass_{sc}"]) for sc in bp.SAFETY_CLASSES},
        "module_pass_reference_fail": {sc: len(v) for sc, v in flips.items()},
        "reference_pass_module_fail": {sc: sum(1 for r in f101 if r[f"ref_pass_{sc}"] and not r[f"pass_{sc}"])
                                       for sc in bp.SAFETY_CLASSES},
        "max_reference_util_where_module_passes": {
            sc: max((r[f"ref_util_{sc}"] for r in v), default=None) for sc, v in flips.items()},
        "disagreement_split": bp.split_disagreements(f101),
    }
    flips_in_range = {sc: sum(1 for r in v if r["in_lcc_d_t_range"]) for sc, v in flips.items()}
    summary["f101"]["module_pass_reference_fail_d_t_at_most_45"] = flips_in_range

    def worst(rows, sc):
        r = max(rows, key=lambda r: r[f"ref_util_{sc}"], default=None)
        return None if r is None else {"value": r[f"ref_util_{sc}"], "module_util": r[f"util_{sc}"],
                                       "inputs": {a: r[a] for a in bp.F101_AXES}}

    in_crit = {sc: [r for r in v if bp.in_criterion_range(r)] for sc, v in flips.items()}
    summary["f101"]["max_reference_util_where_module_passes_at"] = {
        sc: worst(v, sc) for sc, v in flips.items()}
    summary["f101"]["criterion_range"] = (
        f"{bp.LCC_MIN_D_T:g} <= D/t <= {bp.LCC_MAX_D_T:g} and |S|/S_p < {bp.LCC_MAX_AXIAL_RATIO:g}, "
        "S_p on f_y = alpha_U SMYS")
    summary["f101"]["module_pass_reference_fail_in_criterion_range"] = {sc: len(v) for sc, v in in_crit.items()}
    summary["f101"]["max_reference_util_where_module_passes_in_criterion_range"] = {
        sc: worst(v, sc) for sc, v in in_crit.items()}

    hand = []
    for label, values, sc, u, ref in HAND_F101:
        p = dict(zip(bp.F101_AXES, values))
        row = bp.f101_cell(**p)
        hand.append({"cell": label, "inputs": p, "safety_class": sc, "hand_util": u, "hand_ref_util": ref,
                     "module_util": row[f"util_{sc}"], "module_ref_util": row[f"ref_util_{sc}"],
                     "rel_diff": abs(row[f"util_{sc}"] / u - 1.0),
                     "rel_diff_ref": abs(row[f"ref_util_{sc}"] / ref - 1.0),
                     "table_node": tuple(float(v) for v in values) in f101.index})
    summary["f101"]["hand_cells"] = hand
    summary["f101"]["accuracy"] = accuracy(f101, bp.f101_cell, "util_normal", args.points, random.Random(2020))
    probes = bp.range_probes()
    summary["f101"]["range_probes"] = probes
    del f101

    # -- API table -----------------------------------------------------------
    api = bp.build_api_table(grid)
    save(api, out / "api_bending")
    rep = check(api, bp.api_invariants())
    viol = _violations(rep)
    (out / "api_bending.violations.json").write_text(
        json.dumps(viol, indent=1) + "\n", encoding="utf-8", newline="\n")
    summary["api"] = {
        "cells": len(api),
        "functions": api.meta["functions"],
        "fixed": {k: api.meta[k] for k in ("D_m", "p_i_mpa")},
        "axes": _axes(api),
        "refine_passes": api.meta["refine_passes"],
        "refine_capped": api.meta["refine_capped"],
        "max_cells": api.meta["max_cells"],
        "invariants_checked": rep.checked,
        "invariant_breaks": {k: v for k, v in rep.counts().items() if v},
        "breaks_total": len(viol),
        "pass_cells": {c: sum(1 for r in api if r[f"pass_{c}"]) for c, _, _ in bp.API_COLUMNS},
    }
    hand = []
    for label, values, col, u in HAND_API:
        p = dict(zip(bp.API_AXES, values))
        row = bp.api_cell(**p)
        hand.append({"cell": label, "inputs": p, "column": col, "hand_util": u,
                     "module_util": row[f"util_{col}"], "rel_diff": abs(row[f"util_{col}"] / u - 1.0),
                     "table_node": tuple(float(v) for v in values) in api.index})
    summary["api"]["hand_cells"] = hand

    rel, flag_same, missing, warned = [], 0, 0, 0
    for c in doc["cells"]:
        key = tuple(float(c["inputs"][a]) for a in api.inputs)
        pos = api.index.get(key)
        if pos is None:
            missing += 1
            continue
        row = api[pos]
        u_tab = row[f"util_{c['column']}"]
        u_tool = c["tool_result"]["utilisation"]
        rel.append(abs(u_tool / u_tab - 1.0) if u_tab else abs(u_tool))
        flag_same += (c["tool_result"]["pass_fail"] == "PASS") == bool(row[f"pass_{c['column']}"])
        warned += bool(c["tool_warnings"])
    live = doc["live_check"]
    live_row = api[api.index[tuple(float(live["inputs"][a]) for a in api.inputs)]]
    summary["api"]["deckhand"] = {
        "tool": doc["tool"], "commit": doc["commit"], "cells": len(doc["cells"]),
        "cells_not_table_nodes": missing,
        "max_rel_diff_utilisation": max(rel),
        "pass_fail_agree": flag_same,
        "cells_with_tool_warnings": warned,
        "live_cell_rel_diff": abs(live["utilisation"] / live_row[f"util_{live['column']}"] - 1.0),
    }
    summary["api"]["accuracy"] = accuracy(api, bp.api_cell, "util_seamless_installation", args.points,
                                          random.Random(2021))
    summary["build_seconds"] = round(time.perf_counter() - t0, 1)

    def clean(x):
        if isinstance(x, float) and not math.isfinite(x):
            return repr(x)
        if isinstance(x, dict):
            return {k: clean(v) for k, v in x.items()}
        if isinstance(x, (list, tuple)):
            return [clean(v) for v in x]
        return x

    (docs / "summary.json").write_text(json.dumps(clean(summary), indent=1, default=str) + "\n",
                                       encoding="utf-8", newline="\n")
    print(json.dumps({"f101_cells": summary["f101"]["cells"], "f101_breaks": summary["f101"]["breaks_total"],
                      "f101_causes": summary["f101"]["breaks_by_cause"], "api_cells": summary["api"]["cells"],
                      "api_breaks": summary["api"]["breaks_total"], "seconds": summary["build_seconds"]}))
    return summary


if __name__ == "__main__":
    main()
