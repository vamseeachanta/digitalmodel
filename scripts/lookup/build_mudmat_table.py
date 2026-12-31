#!/usr/bin/env python
"""Build the mudmat bearing-capacity lookup tables (P14 module 10).

Usage:
    python scripts/lookup/build_mudmat_table.py [--out reports/lookup/mudmat]
        [--docs docs/lookup/mudmat] [--no-chart]

Writes the seven tables (CSV, Parquet when pyarrow imports, meta JSON) and the
violation list to ``--out`` (ignored by git), and ``summary.json`` plus the
chart ``mudmat_breaks_and_loads.png`` to ``--docs``. Tables are built one at a
time and released after their statistics are taken.
"""

from __future__ import annotations

import argparse
import collections
import gc
import json
import math
import random
import sys
import time
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "src"))

from digitalmodel.lookup import check, save  # noqa: E402
from digitalmodel.lookup import mudmat_bearing as mb  # noqa: E402

DECKHAND = ROOT / "tests" / "lookup" / "data" / "mudmat_deckhand_cells.json"

# Hand calculations shown in docs/lookup/mudmat/README.md (kN, 6 or more figures).
HAND_CELLS = [
    ("H1 clay, plain", "clay_footprint", {"B": 2.0, "L_B": 2.0, "D": 1.0, "su": 20.0}, 1133.904),
    ("H2 clay, H and M across B", "clay_loads_B",
     {"B": 5.0, "L_B": 2.0, "su": 20.0, "V": 1000.0, "h": 0.25, "e": 0.5}, 4386.006),
    ("H3 sand, plain", "sand_footprint", {"B": 2.0, "L_B": 2.0, "D": 1.0, "phi": 30.0}, 3135.329),
    ("H4 sand, H and M across B", "sand_loads_B",
     {"B": 5.0, "L_B": 2.0, "phi": 35.0, "V": 10000.0, "h": 0.1, "e": 0.25}, 27431.71),
    ("H5 c'-phi soil with H", "cphi_loads",
     {"phi": 20.0, "c": 20.0, "B": 5.0, "V": 1000.0, "h": 0.1}, 20917.07),
    ("H6 clay, base slides", "clay_loads_B",
     {"B": 1.0, "L_B": 1.0, "su": 5.0, "V": 100.0, "h": 0.1, "e": 0.0}, 0.0),
    ("H7 break: phi 0", "cphi_loads", {"phi": 0.0, "c": 1.0, "B": 5.0, "V": 100.0, "h": 0.05},
     486.5530),
    ("H7 break: phi 0.1", "cphi_loads", {"phi": 0.1, "c": 1.0, "B": 5.0, "V": 100.0, "h": 0.05},
     482.4347),
]

DECKHAND_PAIRS = {
    "vcap_kn": "vertical_capacity_kn",
    "sliding_kn": "sliding_capacity_kn",
    "q_ult_kpa": "ultimate_bearing_pressure_kpa",
    "b_eff_m": "effective_width_m",
    "l_eff_m": "effective_length_m",
}
FACTOR_PAIRS = {"Nc": "nc", "Nq": "nq", "Ngamma": "ngamma", "sc": "sc", "sq": "sq",
                "sgamma": "sgamma", "dc": "dc", "dq": "dq", "ic": "ic", "iq": "iq",
                "igamma": "igamma"}
LOG_SAMPLE = ("B", "su", "V", "c")


def _row_at(table, point):
    return table[table.index[tuple(float(point[a]) for a in table.inputs)]]


def _random_point(table, rng):
    p = {}
    for a, vals in table.axes.items():
        lo, hi = vals[0], vals[-1]
        if a in LOG_SAMPLE and lo > 0:
            p[a] = math.exp(rng.uniform(math.log(lo), math.log(hi)))
        else:
            p[a] = rng.uniform(lo, hi)
    return p


def _direct(name, point):
    spec = mb.SPECS[name]
    fixed = {"condition": spec["condition"], **spec["fixed"],
             "gamma": mb.GAMMA["cphi" if name == "cphi_loads" else spec["condition"]]}
    return mb.cell(**fixed, **point)


def _comparable(lr, q) -> bool:
    """True if a lookup result and a direct capacity ``q`` both have a capacity.

    Left out: a point whose direct call slides or overturns (``q`` zero or NaN),
    and a point whose cell has a corner, at a weight above zero, that slides
    (capacity 0) or overturns (NaN). Such a corner has no capacity to
    interpolate, so the error would measure the regime change, not the grid.
    """
    v = lr.values["vcap_kn"]
    if any(lr.flags.get(f) or f in lr.flag_boundary for f in ("slides", "overturns")):
        return False
    return math.isfinite(v) and math.isfinite(q) and q > 0


def _timing(name, table, n=1000, seed=1410):
    rng = random.Random(seed)
    pts = [_random_point(table, rng) for _ in range(n)]
    t0 = time.perf_counter()
    res = [mb.lookup_capacity(table, ["vcap_kn"], **p) for p in pts]
    t_lookup = (time.perf_counter() - t0) / n
    t0 = time.perf_counter()
    direct = [_direct(name, p)["vcap_kn"] for p in pts]
    t_direct = (time.perf_counter() - t0) / n
    errs, errs_boundary, skipped = [], [], 0
    for lr, q in zip(res, direct):
        if not _comparable(lr, q):
            skipped += 1
            continue
        v = lr.values["vcap_kn"]
        (errs if lr.trusted else errs_boundary).append(abs(v - q) / q)
    errs.sort()
    errs_boundary.sort()

    def pct(xs, f):
        return xs[int(f * (len(xs) - 1))] if xs else None

    return {
        "points": n,
        "lookup_us": t_lookup * 1e6,
        "direct_call_us": t_direct * 1e6,
        "trusted_points": len(errs),
        "rel_error_median": pct(errs, 0.5),
        "rel_error_p99": pct(errs, 0.99),
        "rel_error_max": errs[-1] if errs else None,
        "flag_boundary_points": len(errs_boundary),
        "rel_error_max_at_flag_boundary": errs_boundary[-1] if errs_boundary else None,
        "points_without_capacity": skipped,
    }


def _breaks(table, report):
    out = collections.Counter()
    drops = []
    for v in report.violations:
        cause = mb.known_cause(table, v)
        out[f"{v.invariant} | {cause}"] += 1
        if len(v.values) != 2:
            continue  # a one-cell (row) rule: no pair, so no drop
        a, b = v.values
        if a > 0:
            drops.append((1 - b / a, v.cells))
    drops.sort(key=lambda d: -d[0])
    return dict(out), (drops[0] if drops else None)


def _k_held() -> bool:
    """True if the module still holds Hansen's k at 1 for D/B' > 1 (before #6073)."""
    from digitalmodel.geotechnical import mudmat

    return mudmat._depth_factors(0.0, 2.0, 1.0)["dc"] == 1.4


def _dc_hansen() -> bool:
    """True if the module's drained dc is 1 + 0.4 k for phi' > 0 (#6300)."""
    from digitalmodel.geotechnical import mudmat

    return mudmat._depth_factors(30.0, 1.0, 2.0)["dc"] == 1.2


def recorded_dc_is_old(cell) -> bool:
    """A recorded tool cell whose dc used dq - (1 - dq)/(Nc tan phi'): drained, phi' > 0, D > 0.

    The tool outputs were recorded before #6300. Such a cell is compared without dc
    while c' = 0 (dc then multiplies a zero term), and skipped when c' > 0.
    """
    spec = mb.SPECS[cell["table"]]
    p = {**spec["fixed"], **cell["inputs"]}
    return spec["condition"] == "drained" and p.get("phi", 0.0) > 0 and p.get("D", 0.0) > 0


def recorded_cohesion(cell) -> float:
    return {**mb.SPECS[cell["table"]]["fixed"], **cell["inputs"]}.get("c", 0.0)


def _deckhand(tables_rows, k_held=None):
    """Compare the recorded tool outputs with the table, as the test does.

    The tool outputs were recorded while the tool held k = 1 for D/B' > 1. Once
    the module uses k = arctan(D/B') there (#6073), a cell with D >= B' is not
    compared, and is listed under ``skipped`` with the reason. They were also
    recorded before #6300 changed the drained dc to 1 + 0.4 k: see
    :func:`recorded_dc_is_old`.
    """
    if k_held is None:
        k_held = _k_held()
    dc_new = _dc_hansen()
    doc = json.loads(DECKHAND.read_text(encoding="utf-8"))
    out, skipped, worst = [], [], 0.0
    for c in doc["cells"]:
        row = tables_rows[(c["table"], tuple(sorted(c["inputs"].items())))]
        if row["deep_embedment"] and not k_held:
            skipped.append({"table": c["table"], "inputs": c["inputs"],
                            "tool_vcap_kn": c["vertical_capacity_kn"],
                            "table_vcap_kn": row["vcap_kn"],
                            "reason": "D >= B': module uses k = arctan(D/B') (#6073), "
                                      "the recorded tool output holds k = 1"})
            continue
        old_dc = dc_new and recorded_dc_is_old(c)
        if old_dc and recorded_cohesion(c) > 0:
            skipped.append({"table": c["table"], "inputs": c["inputs"],
                            "tool_vcap_kn": c["vertical_capacity_kn"],
                            "table_vcap_kn": row["vcap_kn"],
                            "reason": "c' > 0: module uses dc = 1 + 0.4 k (#6300), "
                                      "the recorded tool output uses dq - (1 - dq)/(Nc tan phi')"})
            continue
        rel = 0.0
        for col, key in DECKHAND_PAIRS.items():
            t, v = row[col], c[key]
            rel = max(rel, abs(t - v) / abs(v) if v else abs(t - v))
        for col, key in FACTOR_PAIRS.items():
            if old_dc and col == "dc":
                continue
            t, v = row[col], c["factors"][key]
            rel = max(rel, abs(t - v) / abs(v) if v else abs(t - v))
        worst = max(worst, rel)
        out.append({"table": c["table"], "inputs": c["inputs"],
                    "tool_vcap_kn": c["vertical_capacity_kn"], "table_vcap_kn": row["vcap_kn"],
                    "max_rel_diff": rel, "tool_governing": c["governing_check"],
                    "table_slides": row["slides"], "table_deep_embedment": row["deep_embedment"]})
    return {"source": doc["note"], "k_held_at_1": k_held, "cells": out, "skipped": skipped,
            "max_rel_diff": worst}


def _hand(tables_rows):
    out = []
    for label, name, point, hand in HAND_CELLS:
        q = tables_rows[(name, tuple(sorted(point.items())))]["vcap_kn"]
        out.append({"cell": label, "table": name, "inputs": point, "hand_vcap_kn": hand,
                    "table_vcap_kn": q,
                    "rel_diff": abs(q - hand) / hand if hand else abs(q - hand)})
    return out


def _chart(path):
    import matplotlib

    matplotlib.use("Agg")
    import matplotlib.pyplot as plt

    ink, ink2, grid = "#191919", "#666666", "#e6e6e6"
    c1, c2, c3 = "#257de0", "#f47230", "#00b894"
    fig, (ax1, ax2) = plt.subplots(1, 2, figsize=(9.6, 4.0), dpi=110)

    # Left: the break, capacity against phi near 0 for c' = 5 kPa, B 5 m, V 1,000 kN.
    phis = [0.0] + [10 ** (-3 + 3.7 * i / 120) for i in range(121)]
    for h, color in ((0.0, c3), (0.1, c1), (0.2, c2)):
        ys = [_direct("cphi_loads", {"phi": p, "c": 5.0, "B": 5.0, "V": 1000.0, "h": h})["vcap_kn"]
              for p in phis]
        ax1.plot(phis[1:], ys[1:], color=color, linewidth=2.0, label=f"H/V = {h:g}")
        ax1.scatter([1e-3], [ys[0]], marker="D", s=26, color=color, zorder=3,
                    edgecolors="white", linewidths=0.8)
    ax1.set_xscale("log")
    ax1.set_xlabel("friction angle phi, deg (diamonds: phi = 0, drawn at 0.001)", color=ink2)
    ax1.set_ylabel("vertical capacity, kN", color=ink2)
    ax1.set_title("drained, c' 5 kPa, B 5 m, L 10 m, V 1,000 kN:\n"
                  "capacity at phi = 0 is above the phi > 0 curve", fontsize=9, color=ink)
    ax1.legend(fontsize=7.5, loc="lower right", framealpha=0.95)

    # Right: utilisation against e for clay, B 5 m, L 10 m, su 20 kPa, V 1,000 kN.
    es = [0.025 * i for i in range(101)]
    for h, color in ((0.0, c3), (0.1, c1), (0.25, c2)):
        ys = []
        for e in es:
            r = _direct("clay_loads_B", {"B": 5.0, "L_B": 2.0, "su": 20.0, "V": 1000.0, "h": h, "e": e})
            ys.append(r["utilisation"] if math.isfinite(r["utilisation"]) else math.nan)
        ax2.plot(es, ys, color=color, linewidth=2.0, label=f"H/V = {h:g}")
    ax2.axhline(1.0, color=ink2, linestyle=":", linewidth=1.0)
    ax2.text(0.05, 1.03, "V = capacity", fontsize=8, color=ink2)
    ax2.set_ylim(0, 2.0)
    ax2.set_xlabel("eccentricity e = M / V across B, m (B/2 = 2.5 m)", color=ink2)
    ax2.set_ylabel("utilisation V / capacity", color=ink2)
    ax2.set_title("clay, su 20 kPa, B 5 m, L 10 m, V 1,000 kN:\n"
                  "utilisation rises with moment and with H", fontsize=9, color=ink)
    ax2.legend(fontsize=7.5, loc="upper left", framealpha=0.95)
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
    ap.add_argument("--out", default=str(ROOT / "reports" / "lookup" / "mudmat"))
    ap.add_argument("--docs", default=str(ROOT / "docs" / "lookup" / "mudmat"))
    ap.add_argument("--no-chart", action="store_true")
    args = ap.parse_args(argv)
    out, docs = Path(args.out), Path(args.docs)
    out.mkdir(parents=True, exist_ok=True)
    docs.mkdir(parents=True, exist_ok=True)

    wanted = {(n, tuple(sorted(p.items()))) for _l, n, p, _h in HAND_CELLS}
    for c in json.loads(DECKHAND.read_text(encoding="utf-8"))["cells"]:
        wanted.add((c["table"], tuple(sorted(c["inputs"].items()))))
    kept_rows = {}

    per_table, all_violations = {}, []
    t_base = t_build = 0.0
    for name in mb.TABLES:
        t0 = time.perf_counter()
        base = mb.build_table(name, refine=False)
        t_base += time.perf_counter() - t0
        brep = check(base, mb.invariants(name))
        base_info = {"axes": {k: len(v) for k, v in base.axes.items()}, "cells": len(base),
                     "violations": brep.counts()}
        del base, brep
        t0 = time.perf_counter()
        t = mb.build_table(name)
        t_build += time.perf_counter() - t0
        rep = check(t, mb.invariants(name))
        paths = save(t, out / name)
        all_violations += [{"table": name, "cause": mb.known_cause(t, v), **v.__dict__}
                           for v in rep.violations]
        causes, worst = _breaks(t, rep)
        for key in wanted:
            if key[0] == name:
                kept_rows[key] = _row_at(t, dict(key[1]))
        per_table[name] = {
            "condition": mb.SPECS[name]["condition"],
            "fixed": {k: v for k, v in t.fixed.items() if k != "condition"},
            "base": base_info,
            "refined": {
                "axes": {k: len(v) for k, v in t.axes.items()},
                "axis_ranges": {k: [v[0], v[-1]] for k, v in t.axes.items()},
                "cells": len(t),
                "refine_passes": t.meta["refine_passes"],
                "refine_capped": t.meta["refine_capped"],
                "checked": rep.checked,
                "violations": rep.counts(),
                "violations_by_cause": causes,
                "largest_drop": ({"fraction": worst[0], "cells": worst[1]} if worst else None),
                "unexplained": sum(1 for v in rep.violations if mb.known_cause(t, v) is None),
                "violating_cells": len(rep.cells()),
                "file_bytes": {k: Path(p).stat().st_size for k, p in paths.items()},
            },
            "flag_counts": {f: sum(1 for r in t if r.get(f)) for f in t.flags},
            "timing": _timing(name, t),
        }
        del t, rep
        gc.collect()
    (out / "violations.json").write_text(json.dumps(all_violations, indent=0, default=str),
                                         encoding="utf-8")
    summary = {
        "gamma_kn_m3": mb.GAMMA,
        "cells_refined_total": sum(p["refined"]["cells"] for p in per_table.values()),
        "cells_base_total": sum(p["base"]["cells"] for p in per_table.values()),
        "violations_total": len(all_violations),
        "violations_unexplained": sum(1 for v in all_violations if v["cause"] is None),
        "build_seconds": {"base": t_base, "refined": t_build},
        "tables": per_table,
        "deckhand": _deckhand(kept_rows),
        "hand_checks": _hand(kept_rows),
    }
    if not args.no_chart:
        summary["chart"] = _chart(docs / "mudmat_breaks_and_loads.png")
    text = json.dumps(summary, indent=1, default=float) + "\n"
    with open(docs / "summary.json", "w", encoding="utf-8", newline="\n") as fh:
        fh.write(text)
    print(json.dumps({k: summary[k] for k in ("cells_refined_total", "cells_base_total",
                                              "violations_total", "violations_unexplained",
                                              "build_seconds")}, indent=1))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
