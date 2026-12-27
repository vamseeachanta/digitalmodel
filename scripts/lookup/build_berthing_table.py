#!/usr/bin/env python
"""Build the berthing energy (PIANC WG33 2002 deterministic method) lookup tables.

Usage:
    python scripts/lookup/build_berthing_table.py [--out reports/lookup/berthing]
        [--docs docs/lookup/berthing] [--points 400]

Writes the five tables (CSV, Parquet when pyarrow imports, meta JSON) and the
violation lists to ``--out`` (ignored by git), and ``summary.json`` to ``--docs``.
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

from digitalmodel.hydrodynamics import fender_design as fd  # noqa: E402
from digitalmodel.lookup import check, save  # noqa: E402
from digitalmodel.lookup import berthing as bl  # noqa: E402

DECKHAND = ROOT / "tests" / "lookup" / "data" / "berthing_deckhand_cells.json"

# Hand calculations shown in docs/lookup/berthing/README.md.
# (label, table, point, output, hand value)
HAND_CELLS = [
    ("H1 energy, Deckhand example", "energy",
     {"displacement_t": 50_000.0, "velocity_m_s": 0.15, "ce": 0.5, "cm": 1.65, "cs": 0.9, "cc": 1.0},
     "energy_knm", 417.65625),
    ("H2 energy with Cc 0.9", "energy",
     {"displacement_t": 200_000.0, "velocity_m_s": 0.10, "ce": 0.7, "cm": 1.8, "cs": 1.0, "cc": 0.9},
     "energy_knm", 1134.0),
    ("H4 PIANC 2002 cell, Ce", "pianc2002",
     {"displacement_t": 100_000.0, "velocity_m_s": 0.10, "cb": 0.80, "x_over_lbp": 0.25,
      "berthing_angle_deg": 0.0, "kc_over_d": 0.30}, "ce", 0.543999),
    ("H4 PIANC 2002 cell, Cm", "pianc2002",
     {"displacement_t": 100_000.0, "velocity_m_s": 0.10, "cb": 0.80, "x_over_lbp": 0.25,
      "berthing_angle_deg": 0.0, "kc_over_d": 0.30}, "cm", 1.65),
    ("H4 PIANC 2002 cell, normal energy", "pianc2002",
     {"displacement_t": 100_000.0, "velocity_m_s": 0.10, "cb": 0.80, "x_over_lbp": 0.25,
      "berthing_angle_deg": 0.0, "kc_over_d": 0.30}, "energy_knm", 448.799),
    ("H4 PIANC 2002 cell, design energy", "pianc2002",
     {"displacement_t": 100_000.0, "velocity_m_s": 0.10, "cb": 0.80, "x_over_lbp": 0.25,
      "berthing_angle_deg": 0.0, "kc_over_d": 0.30}, "design_energy_knm", 785.399),
    ("H5 Brolsma a at 75,000 t (log-log)", "velocity", {"size_t": 75_000.0}, "v_a", 0.0439460),
    ("H5 Brolsma b at 10,000 t (printed)", "velocity", {"size_t": 10_000.0}, "v_b", 0.192),
    ("H6 Cc solid quay, Ueda Cm, SFT basis, KC/D 0.3, 2.5 deg", "cc",
     {"cc_kc_over_d": 0.30, "cc_angle_deg": 2.5}, "cc_closed_sft-2026_ueda", 0.8),
    ("H6 Cc solid quay, Ueda Cm, PIANC basis, KC/D 0.1, 2.5 deg", "cc",
     {"cc_kc_over_d": 0.10, "cc_angle_deg": 2.5}, "cc_closed_pianc2002_ueda", 0.9),
    ("H6 Cc solid quay, Ueda Cm, PIANC basis, KC/D 0.3, 2.5 deg", "cc",
     {"cc_kc_over_d": 0.30, "cc_angle_deg": 2.5}, "cc_closed_pianc2002_ueda", 1.0),
    ("H7 Cs manuals' basis at 0.15 m", "cs", {"fender_deflection_m": 0.15}, "cs_tfadm-2024", 0.9),
]

# H3: the ShibataFenderTeam (2026) p. 19 worked example, Ce = 0.761
# (125,000 t, LBP 236 m, B 43 m, draught 15.1 m, third-point contact, 5 deg).
H3 = {"displacement_t": 125_000.0, "lbp_m": 236.0, "beam_m": 43.0, "draft_m": 15.1,
      "x_from_bow_m": 236.0 / 3.0, "berthing_angle_deg": 5.0, "ce": 0.761}

# Printed rows of the Brolsma table (m/s), read in both manuals
# (Trelleborg 2024 p. 23, keyed by DWT; ShibataFenderTeam 2026 p. 21, by displacement).
PRINTED_BROLSMA = {
    1_000: (0.179, 0.343, 0.517, 0.669, 0.865),
    10_000: (0.094, 0.192, 0.287, 0.377, 0.448),
    100_000: (None, 0.083, 0.126, 0.171, 0.201),
    500_000: (None, None, None, 0.090, 0.115),
}


def _direct(name, point):
    if name == "energy":
        return bl.energy_cell(**point)
    if name == "pianc2002":
        return bl.pianc_cell(**point)
    if name == "velocity":
        return bl.velocity_cell(**point)
    if name == "cc":
        return bl.cc_cell(**point)
    if name == "cs":
        return bl.cs_cell(**point)
    raise ValueError(f"unknown table {name!r}")


def _random_point(table, rng):
    p = {}
    for a, vals in table.axes.items():
        lo, hi = vals[0], vals[-1]
        if a in ("displacement_t", "velocity_m_s", "size_t"):
            p[a] = math.exp(rng.uniform(math.log(lo), math.log(hi)))
        else:
            p[a] = rng.uniform(lo, hi)
    return p


def accuracy(table, name, output, n, rng):
    if type(n) is not int or not 0 < n <= sys.maxsize:
        raise ValueError("points must be a positive integer")
    errs, n_untrusted, t_lookup, t_direct = [], 0, 0.0, 0.0
    for _ in range(n):
        p = _random_point(table, rng)
        t0 = time.perf_counter()
        res = bl.lookup_energy(table, [output], **p)
        t_lookup += time.perf_counter() - t0
        if not res.trusted:
            n_untrusted += 1
            continue
        t0 = time.perf_counter()
        want = _direct(name, p)[output]
        t_direct += time.perf_counter() - t0
        errs.append(abs(res.values[output] / want - 1.0))
    errs.sort()
    k = len(errs)
    return {
        "output": output,
        "points": n,
        "trusted": k,
        "untrusted_flag_boundary": n_untrusted,
        "rel_error_median": statistics.median(errs) if errs else None,
        "rel_error_p99": errs[min(k - 1, int(0.99 * k))] if errs else None,
        "rel_error_max": errs[-1] if errs else None,
        "lookup_us": 1e6 * t_lookup / n,
        "direct_us": 1e6 * t_direct / max(k, 1),
    }


def main(argv=None):
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--out", default=str(ROOT / "reports" / "lookup" / "berthing"))
    ap.add_argument("--docs", default=str(ROOT / "docs" / "lookup" / "berthing"))
    ap.add_argument("--points", type=int, default=400)
    args = ap.parse_args(argv)
    if not 0 < args.points <= sys.maxsize:
        ap.error(f"--points must be between 1 and {sys.maxsize}")
    out, docs = Path(args.out), Path(args.docs)
    out.mkdir(parents=True, exist_ok=True)
    docs.mkdir(parents=True, exist_ok=True)

    t0 = time.perf_counter()
    tables = bl.build_all()
    summary = {"tables": {}, "total_cells": 0}
    for name, table in tables.items():
        save(table, out / name)
        rep = check(table, bl.invariants(name))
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
            "invariants_checked": rep.checked,
            "invariant_breaks": rep.counts(),
            "breaks_total": len(rep.violations),
        }
        summary["total_cells"] += len(table)
    summary["build_seconds"] = round(time.perf_counter() - t0, 1)

    # Ce outside the in-practice range 0.3 to 1.0 (information, not a break)
    p = tables["pianc2002"]
    low = [r for r in p if r["ce"] < bl.RANGES["ce_practice"][0]]
    summary["ce_below_practice_range"] = {
        "cells": len(low),
        "of": len(p),
        "largest_x_over_lbp": max((r["x_over_lbp"] for r in low), default=None),
        "smallest_ce": min(r["ce"] for r in p),
    }

    # Hand calculations
    hand = []
    for label, name, point, output, value in HAND_CELLS:
        got = _direct(name, point)[output]
        node = tables[name].index.get(tuple(float(point[a]) for a in tables[name].inputs))
        hand.append({"cell": label, "table": name, "inputs": point, "output": output,
                     "hand": value, "module": got, "rel_diff": abs(got / value - 1.0),
                     "table_node": node is not None})
    ship = fd.Ship(displacement_t=H3["displacement_t"], lbp_m=H3["lbp_m"], beam_m=H3["beam_m"],
                   draft_m=H3["draft_m"])
    berth = fd.Berth(water_depth_m=20.0, contact_x_from_bow_m=H3["x_from_bow_m"],
                     berthing_angle_deg=H3["berthing_angle_deg"])
    ce = fd.eccentricity(ship, berth)["ce"]
    # The manual prints K rounded to 61.7 m; with that K the same formula gives 0.761.
    geo = fd.eccentricity(ship, berth)
    ce_k617 = fd.eccentricity_factor(61.7, geo["r_m"], geo["phi_deg"])
    hand.append({"cell": "H3 Ce, ShibataFenderTeam (2026) p. 19 worked example",
                 "ce_with_k_61_7_m": ce_k617,
                 "table": "pianc2002 (module call; the example ship has L/B 5.49)",
                 "inputs": {k: v for k, v in H3.items() if k != "ce"}, "output": "ce",
                 "hand": H3["ce"], "module": ce, "rel_diff": abs(ce / H3["ce"] - 1.0),
                 "table_node": False})
    summary["hand_cells"] = hand

    # Printed Brolsma rows against the module's table
    printed = []
    for size, vals in PRINTED_BROLSMA.items():
        row = bl.velocity_cell(size)
        for c, v in zip(bl.CONDITIONS, vals):
            if v is not None:
                printed.append({"size_t": size, "condition": c, "printed": v, "module": row[f"v_{c}"]})
    summary["brolsma_printed_rows"] = {
        # a sample of the numeric entries both manuals print, not all of them;
        # Trelleborg keys the rows by DWT, ShibataFenderTeam by displacement
        "values": len(printed),
        "basis": "sample of rows 1,000, 10,000, 100,000 and 500,000 t; size is DWT (Trelleborg p. 23) "
                 "or displacement (ShibataFenderTeam p. 21)",
        "max_abs_diff": max(abs(x["printed"] - x["module"]) for x in printed),
    }

    # Cb advisory: cells where the module's flag (rebuilt Cb) and the table's (requested Cb) differ
    pt = tables["pianc2002"]
    summary["cb_flag_roundoff_cells"] = sum(r["cb_flag_module"] != r["cb_flagged"] for r in pt)
    summary["assumed_columns"] = dict(bl.ASSUMED_COLUMNS)

    # Deckhand tool against the table nodes
    doc = json.loads(DECKHAND.read_text(encoding="utf-8"))
    e = tables["energy"]
    diffs, verdicts = [], 0
    for c in doc["cells"]:
        row = e[e.index[tuple(float(c["inputs"][a]) for a in e.inputs)]]
        diffs.append(abs(c["berthing_energy_kj"] - row["energy_knm"]) / row["energy_knm"])
        verdicts += c["adequate"] == row["passes"]
    summary["deckhand"] = {"tool": "berthing_energy", "cells": len(doc["cells"]),
                           "max_rel_diff_energy": max(diffs), "exact_matches": sum(d == 0 for d in diffs),
                           "verdicts_equal": verdicts}

    # Accuracy of interpolation (random points)
    rng = random.Random(192)
    summary["accuracy"] = {
        "energy": accuracy(tables["energy"], "energy", "energy_knm", args.points, rng),
        "pianc2002_factor_product": accuracy(tables["pianc2002"], "pianc2002", "factor_product",
                                             args.points, rng),
        "pianc2002_ce": accuracy(tables["pianc2002"], "pianc2002", "ce", args.points, rng),
    }

    # Out-of-range input probes
    probes = bl.range_probes()
    for pr in probes:
        # an accepted probe needs a cause; a refused one has none
        pr["known_cause_issue"] = (None if pr["refused"]
                                   else bl.KNOWN_CAUSES.get((pr["function"], pr["input"])))
    summary["range_probes"] = probes
    summary["range_probe_gaps_fixed"] = {f"#{i}": f"fixed by #{pr}" for i, pr in bl.FIXED_BY.items()}

    (docs / "summary.json").write_text(json.dumps(summary, indent=1, default=str) + "\n",
                                       encoding="utf-8", newline="\n")
    print(json.dumps({k: summary[k] for k in ("total_cells", "build_seconds")}))
    for name, s in summary["tables"].items():
        print(name, s["cells"], "breaks", s["breaks_total"], "capped", s["refine_capped"])
    return summary


if __name__ == "__main__":
    main()
