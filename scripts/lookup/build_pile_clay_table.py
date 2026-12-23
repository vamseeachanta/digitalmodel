#!/usr/bin/env python
"""Build the pile axial capacity (clay, API RP 2GEO alpha method) lookup tables.

Usage:
    python scripts/lookup/build_pile_clay_table.py [--out reports/lookup/pile_clay]
        [--docs docs/lookup/pile_clay] [--no-chart]

Writes the four tables (CSV, Parquet when pyarrow imports, meta JSON) and the
violation lists to ``--out`` (ignored by git), and ``summary.json`` plus the chart
``pile_clay_alpha_and_tip.png`` to ``--docs``.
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
from digitalmodel.lookup import pile_clay as pc  # noqa: E402

DECKHAND = ROOT / "tests" / "lookup" / "data" / "pile_clay_deckhand_cells.json"

# Hand calculations shown in docs/lookup/pile_clay/README.md (values to 6 figures).
HAND_CELLS = [
    ("H1 plugged, 0.25 < psi <= 1", "uniform_plugged",
     {"D": 1.0, "L": 40.0, "Su": 40.0, "sigma_v": 100.0}, 4256.58),
    ("H2 plugged, alpha capped", "uniform_plugged",
     {"D": 0.3, "L": 10.0, "Su": 10.0, "sigma_v": 500.0}, 100.6095),
    ("H3 plugged, psi > 1", "uniform_plugged",
     {"D": 2.0, "L": 60.0, "Su": 150.0, "sigma_v": 75.0}, 28016.9),
    ("H4 open, lower bound = shaft", "uniform_open_lower_bound",
     {"D": 3.0, "L": 10.0, "Su": 10.0, "sigma_v": 10.0}, 942.478),
    ("H5 wall t/D 0.01, unplugged", "uniform_wall",
     {"D": 3.0, "L": 10.0, "Su": 10.0, "sigma_v": 10.0, "t_D": 0.01}, 958.245),
    ("H6 profile su0 10, k 2, gamma' 8", "profile_plugged",
     {"D": 1.0, "L": 10.0, "su0": 10.0, "k": 2.0, "gamma": 8.0}, 644.940),
]


FIELDS = (("Q_total_kn", "total_capacity_kn"), ("Q_shaft_kn", "shaft_friction_kn"),
          ("Q_tip_kn", "end_bearing_kn"), ("alpha", "alpha"),
          ("f_kpa", "unit_shaft_friction_kpa"))


def _call(name, point):
    if name == "profile_plugged":
        return pc.profile_cell(**point)
    if name == "uniform_wall":
        return pc.uniform_cell(tip="wall", **point)
    tip = "plugged" if name == "uniform_plugged" else "open_lower_bound"
    return pc.uniform_cell(tip=tip, **point)


def _random_point(name, table, rng):
    p = {}
    for a, vals in table.axes.items():
        lo, hi = vals[0], vals[-1]
        if a in ("Su", "sigma_v", "D", "t_D"):
            p[a] = math.exp(rng.uniform(math.log(lo), math.log(hi)))
        else:
            p[a] = rng.uniform(lo, hi)
    return p


def _timing(name, table, n=1000, seed=146):
    rng = random.Random(seed)
    pts = [_random_point(name, table, rng) for _ in range(n)]
    t0 = time.perf_counter()
    res = [pc.lookup_capacity(table, ["Q_total_kn"], **p) for p in pts]
    t_lookup = (time.perf_counter() - t0) / n
    t0 = time.perf_counter()
    direct = [_call(name, p)["Q_total_kn"] for p in pts]
    t_direct = (time.perf_counter() - t0) / n
    errs_all, errs, errs_boundary = [], [], []
    for lr, q in zip(res, direct):
        e = abs(lr.values["Q_total_kn"] - q) / q
        errs_all.append(e)
        (errs if lr.trusted else errs_boundary).append(e)
    for xs in (errs_all, errs, errs_boundary):
        xs.sort()

    def pct(xs, f):
        return xs[int(f * (len(xs) - 1))] if xs else None

    return {
        "points": n,
        "lookup_us": t_lookup * 1e6,
        "direct_call_us": t_direct * 1e6,
        # Over all n points, trusted or not.
        "rel_error_Q_median_all": pct(errs_all, 0.5),
        "rel_error_Q_p99_all": pct(errs_all, 0.99),
        "rel_error_Q_max_all": errs_all[-1],
        # Over the points where trusted is True only.
        "trusted_points": len(errs),
        "rel_error_Q_median_trusted": pct(errs, 0.5),
        "rel_error_Q_p99_trusted": pct(errs, 0.99),
        "rel_error_Q_max_trusted": errs[-1] if errs else None,
        "flag_boundary_points": len(errs_boundary),
        "rel_error_Q_max_at_flag_boundary": errs_boundary[-1] if errs_boundary else None,
    }


def _row_at(table, point):
    return table[table.index[tuple(float(point[a]) for a in table.inputs)]]


def _deckhand(tables):
    """Tool against table, with the tip basis compared strictly (no exemption).

    The tool's "closed" call is not a table node: the plugged table states
    "plugged". It is reported apart, as an equivalence of the two tool calls.
    """
    doc = json.loads(DECKHAND.read_text(encoding="utf-8"))
    out, worst = [], 0.0
    for c in doc["cells"]:
        row = _row_at(tables[c["table"]], c["inputs"])
        rel = max(abs(row[col] - c[key]) / abs(c[key]) for col, key in FIELDS)
        worst = max(worst, rel)
        out.append({"table": c["table"], "inputs": c["inputs"], "tool_Q_kn": c["total_capacity_kn"],
                    "table_Q_kn": row["Q_total_kn"], "max_rel_diff": rel,
                    "tool_tip_basis": c["tip_condition"], "table_tip_basis": row["tip_basis"],
                    "tip_basis_match": c["tip_condition"] == row["tip_basis"]})
    eq = []
    for e in doc.get("equivalences", []):
        a, b = e["calls"]
        eq.append({"what": e["what"], "inputs": e["inputs"],
                   "bases": [a["tip_condition"], b["tip_condition"]],
                   "max_rel_diff": max(abs(a[k] - b[k]) / abs(b[k]) for _, k in FIELDS)})
    return {"source": doc["note"], "cells": out, "max_rel_diff": worst,
            "tip_basis_matches": sum(o["tip_basis_match"] for o in out),
            "all_tip_basis_match": all(o["tip_basis_match"] for o in out),
            "equivalences": eq}


def _hand(tables):
    out = []
    for label, name, point, hand in HAND_CELLS:
        q = _row_at(tables[name], point)["Q_total_kn"]
        out.append({"cell": label, "table": name, "inputs": point, "hand_Q_kn": hand,
                    "table_Q_kn": q, "rel_diff": abs(q - hand) / hand})
    return out


def _chart(tables, path):
    import matplotlib

    matplotlib.use("Agg")
    import matplotlib.pyplot as plt

    ink, ink2, grid = "#191919", "#666666", "#e6e6e6"
    c1, c2, c3 = "#257de0", "#f47230", "#00b894"
    fig, (ax1, ax2) = plt.subplots(1, 2, figsize=(9.6, 4.0), dpi=110)

    t = tables["uniform_plugged"]
    pts = sorted({(r["psi"], r["alpha"]) for r in t})
    ax1.plot([p[0] for p in pts], [p[1] for p in pts], color=c1, linewidth=2.0)
    ax1.scatter([p[0] for p in pts], [p[1] for p in pts], s=9, color=c1, zorder=3,
                edgecolors="white", linewidths=0.6)
    ax1.set_xscale("log")
    for x, txt in ((0.25, "psi 0.25: cap at 1.0"), (1.0, "psi 1: exponent -0.5 to -0.25")):
        ax1.axvline(x, color=ink2, linestyle=":", linewidth=1.0)
        ax1.text(x * 1.08, 0.97 if x < 0.5 else 0.80, txt, fontsize=8, color=ink2, va="top")
    ax1.set_ylim(0, 1.05)
    ax1.set_xlabel("psi = Su / sigma_v'", color=ink2)
    ax1.set_ylabel("alpha", color=ink2)
    ax1.set_title(f"alpha at every table node ({len(pts)} distinct psi)", fontsize=9, color=ink)

    base = {"D": 3.0, "Su": 10.0, "sigma_v": 10.0}
    Ls = [10.0 + 0.1 * i for i in range(201)]
    series = [
        ("plugged tip", "uniform_plugged", {}, c1),
        ("wall t/D 0.01: lesser of plugged, unplugged", "uniform_wall", {"t_D": 0.01}, c2),
        ("wall not given: lower bound", "uniform_open_lower_bound", {}, c3),
    ]
    for label, name, extra, color in series:
        tab = tables[name]
        ys = [pc.lookup_capacity(tab, ["Q_tip_kn"], L=L, **base, **extra).values["Q_tip_kn"]
              for L in Ls]
        ax2.plot(Ls, ys, color=color, linewidth=2.0, label=label)
        nodes = [L for L in tab.axes["L"] if 10.0 <= L <= 30.0]
        ax2.scatter(nodes, [_row_at(tab, {"L": L, **base, **extra})["Q_tip_kn"] for L in nodes],
                    s=14, color=color, zorder=3, edgecolors="white", linewidths=0.8)
    ax2.set_xlabel("penetration L, m", color=ink2)
    ax2.set_ylabel("tip resistance, kN", color=ink2)
    ax2.set_title("tip resistance, D 3 m, Su 10 kPa, sigma_v' 10 kPa\n"
                  "line = table lookup (linear between nodes), dots = table nodes",
                  fontsize=9, color=ink)
    ax2.set_ylim(400, 700)
    ax2.legend(fontsize=7.5, loc="lower right", framealpha=0.95)
    for ax in (ax1, ax2):
        ax.grid(color=grid, linewidth=0.8)
        ax.tick_params(colors=ink2, labelsize=8)
        for s in ax.spines.values():
            s.set_color(grid)
    fig.tight_layout()
    fig.savefig(path, dpi=110)
    plt.close(fig)
    return {"path": Path(path).name, "bytes": Path(path).stat().st_size}


def main(argv=None):
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--out", default=str(ROOT / "reports" / "lookup" / "pile_clay"))
    ap.add_argument("--docs", default=str(ROOT / "docs" / "lookup" / "pile_clay"))
    ap.add_argument("--no-chart", action="store_true")
    args = ap.parse_args(argv)
    out, docs = Path(args.out), Path(args.docs)
    out.mkdir(parents=True, exist_ok=True)
    docs.mkdir(parents=True, exist_ok=True)

    t0 = time.perf_counter()
    base = pc.build_all(refine=False)
    t_base = time.perf_counter() - t0
    t0 = time.perf_counter()
    tables = pc.build_all()
    t_build = time.perf_counter() - t0

    per_table, all_violations = {}, []
    for name in pc.TABLES:
        t, b = tables[name], base[name]
        rep, brep = check(t, pc.invariants(name)), check(b, pc.invariants(name))
        paths = save(t, out / name)
        all_violations += [{"table": name, **v.__dict__} for v in rep.violations]
        per_table[name] = {
            "function": t.meta["function"],
            "fixed": t.fixed,
            "base": {"axes": {k: len(v) for k, v in b.axes.items()}, "cells": len(b),
                     "violations": brep.counts()},
            "refined": {
                "axes": {k: len(v) for k, v in t.axes.items()},
                "axis_ranges": {k: [v[0], v[-1]] for k, v in t.axes.items()},
                "cells": len(t),
                "refine_passes": t.meta["refine_passes"],
                "refine_capped": t.meta["refine_capped"],
                "checked": rep.checked,
                "violations": rep.counts(),
                "violating_cells": len(rep.cells()),
                "file_bytes": {k: Path(p).stat().st_size for k, p in paths.items()},
            },
            "flag_counts": {f: sum(1 for r in t if r.get(f)) for f in t.flags},
            "timing": _timing(name, t),
        }
    (out / "violations.json").write_text(json.dumps(all_violations, indent=0, default=str),
                                         encoding="utf-8")
    cross = pc.cross_table_checks(tables)
    summary = {
        "Nc": pc.NC,
        "profile_layer_m": pc.PROFILE_LAYER_M,
        "cells_refined_total": sum(len(t) for t in tables.values()),
        "cells_base_total": sum(len(t) for t in base.values()),
        "violations_total": len(all_violations),
        "build_seconds": {"base": t_base, "refined": t_build},
        "tables": per_table,
        "cross_table": {"pairs": cross["pairs"],
                        "below_lower_bound": len(cross["below_lower_bound"]),
                        "above_plugged": len(cross["above_plugged"])},
        "deckhand": _deckhand(tables),
        "hand_checks": _hand(tables),
    }
    if not args.no_chart:
        summary["chart"] = _chart(tables, docs / "pile_clay_alpha_and_tip.png")
    text = json.dumps(summary, indent=1, default=float) + "\n"
    with open(docs / "summary.json", "w", encoding="utf-8", newline="\n") as fh:
        fh.write(text)
    print(text)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
