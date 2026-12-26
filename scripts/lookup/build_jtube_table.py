#!/usr/bin/env python
"""Build the J-tube and I-tube pull-in tension lookup tables (P14 module 13).

Usage:
    python scripts/lookup/build_jtube_table.py [--out reports/lookup/jtube]
        [--docs docs/lookup/jtube] [--probes 2000]

Writes the tables (CSV, Parquet when pyarrow imports, meta JSON) and the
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
from digitalmodel.lookup import jtube as jt  # noqa: E402

DECKHAND = ROOT / "tests" / "lookup" / "data" / "jtube_deckhand_cells.json"


def hand_values() -> list:
    """Hand calculations of docs/lookup/jtube/README.md, evaluated in full precision."""
    pi2 = math.pi / 2
    out = []
    # H1 capstan (w = 0): T = T0 exp(mu theta).
    out.append(("H1 capstan, w = 0", "jtube",
                dict(bend_angle_deg=90.0, bend_radius_m=10.0, mu=0.25, w_kn_m=0.0,
                     tube_length_m=50.0, back_tension_kn=100.0),
                100.0 * math.exp(0.25 * pi2)))
    # H2 no friction: T = T0 + w R (cos phi0 - cos 90) + w L, phi0 = 45 deg.
    out.append(("H2 mu = 0, weight times rise", "jtube",
                dict(bend_angle_deg=45.0, bend_radius_m=10.0, mu=0.0, w_kn_m=1.0,
                     tube_length_m=50.0, back_tension_kn=10.0),
                10.0 + 1.0 * 10.0 * math.cos(math.pi / 4) + 1.0 * 50.0))

    # H3 intrados throughout, closed form with a = mu, b = w R, c = -mu w R.
    def intrados(T0, mu, w, R, phi0, phi1):
        a, b, c = mu, w * R, -mu * w * R
        A, B = -(b + a * c) / (1 + a * a), (c - a * b) / (1 + a * a)
        return (A * math.cos(phi1) + B * math.sin(phi1)
                + (T0 - A * math.cos(phi0) - B * math.sin(phi0)) * math.exp(a * (phi1 - phi0)))

    out.append(("H3 intrados, closed form", "jtube",
                dict(bend_angle_deg=90.0, bend_radius_m=3.0, mu=0.25, w_kn_m=1.0,
                     tube_length_m=50.0, back_tension_kn=100.0),
                intrados(100.0, 0.25, 1.0, 3.0, 0.0, pi2) + 1.0 * 50.0))

    # H4 extrados, then intrados. Extrados: a = -mu, b = w R, c = +mu w R.
    T0, mu, w, R = 1.0, 0.5, 5.0, 10.0
    a, b, c = -mu, w * R, mu * w * R
    A, B = -(b + a * c) / (1 + a * a), (c - a * b) / (1 + a * a)  # -30, 40

    def extr(phi):
        return A * math.cos(phi) + B * math.sin(phi) + (T0 - A) * math.exp(a * phi)

    lo, hi = 0.0, pi2  # switch where T / R = w cos(phi)
    for _ in range(200):
        mid = 0.5 * (lo + hi)
        if extr(mid) / R - w * math.cos(mid) < 0:
            lo = mid
        else:
            hi = mid
    phis = 0.5 * (lo + hi)
    out.append(("H4 extrados to intrados switch", "jtube",
                dict(bend_angle_deg=90.0, bend_radius_m=10.0, mu=0.5, w_kn_m=5.0,
                     tube_length_m=50.0, back_tension_kn=1.0),
                intrados(extr(phis), mu, w, R, phis, pi2) + w * 50.0))
    out[-1] = out[-1] + ({"switch_deg": math.degrees(phis), "switch_tension_kn": extr(phis),
                          "A": A, "B": B},)
    # H5 inclined I-tube: T = T0 + w L (sin a + mu cos a).
    out.append(("H5 I-tube at 60 deg", "itube",
                dict(inclination_deg=60.0, mu=0.25, w_kn_m=1.0, tube_length_m=200.0,
                     back_tension_kn=100.0),
                100.0 + 1.0 * 200.0 * (math.sin(math.pi / 3) + 0.25 * math.cos(math.pi / 3))))
    # H6 horizontal I-tube: T = T0 + mu w L.
    out.append(("H6 horizontal I-tube", "itube",
                dict(inclination_deg=0.0, mu=1.0, w_kn_m=20.0, tube_length_m=10.0,
                     back_tension_kn=0.0), 200.0))
    return out


def _row_at(table, point):
    return table[table.index[tuple(float(point[a]) for a in table.inputs)]]


def _hand(tables):
    out = []
    for item in hand_values():
        label, name, point, hand = item[:4]
        row = _row_at(tables[name], point)
        rec = {"cell": label, "table": name, "inputs": point, "hand_T_kn": hand,
               "table_T_kn": row["top_tension_kn"],
               "rel_diff": abs(row["top_tension_kn"] - hand) / hand}
        if len(item) > 4:
            rec.update(item[4])
            rec["table_switch_deg"] = row["switch_inclination_deg"]
        out.append(rec)
    # H7: refusal. Bend end tension is at most T0 + mu-friction gain; the vertical
    # straight then loses |w| L = 200 kN, so the line would need compression.
    p = dict(bend_angle_deg=90.0, bend_radius_m=3.0, mu=0.1, w_kn_m=-1.0,
             tube_length_m=200.0, back_tension_kn=10.0)
    row = _row_at(tables["jtube_buoyant"], p)
    out.append({"cell": "H7 buoyant line refused", "table": "jtube_buoyant", "inputs": p,
                "refused": row["refused"]})
    return out


def _deckhand(tables, row_of=None):
    """Compare the recorded Deckhand outputs with the table nodes.

    ``row_of(cell)`` gives the table row of a fixture cell (default: the node of
    ``tables``). Refusal states are compared in both directions, and an accepted
    pair with a non-finite value counts as a mismatch (``all_finite`` False,
    maximum difference NaN).
    """
    doc = json.loads(DECKHAND.read_text(encoding="utf-8"))
    if row_of is None:
        def row_of(c):
            return _row_at(tables[c["table"]], c["inputs"])
    out, worst, finite = [], 0.0, True
    for c in doc["cells"]:
        row = row_of(c)
        tool_refused, table_refused = bool(c["refused"]), bool(row.get("refused"))
        rec = {"table": c["table"], "inputs": c["inputs"], "tool_refused": tool_refused,
               "table_refused": table_refused}
        out.append(rec)
        if tool_refused or table_refused:
            continue
        pairs = {
            "top_tension_kn": (row["top_tension_kn"], c["top_tension_kn"]),
            "submerged_weight": (row["weight_kn"], c["components_kn"]["submerged_weight"]),
            "straight_friction": (row["straight_friction_kn"],
                                  c["components_kn"]["straight_friction"]),
            "bend_friction": (row["bend_friction_kn"], c["components_kn"]["bend_friction"]),
        }
        ok = all(math.isfinite(t) and math.isfinite(d) for t, d in pairs.values())
        scale = max(abs(c["top_tension_kn"]), 1.0)
        rel = max(abs(t - d) / scale for t, d in pairs.values()) if ok else math.nan
        finite = finite and ok
        worst = max(worst, rel) if ok else worst
        same_contact = ok
        if ok and c["bend_contact"]:
            same_contact = (c["bend_contact"][0]["extrados_contact"] == row["extrados_contact"])
        rec.update({"tool_T_kn": c["top_tension_kn"], "table_T_kn": row["top_tension_kn"],
                    "max_diff_over_top_tension": rel, "same_contact_side": same_contact})
    return {"source": doc["note"], "server": doc["server"], "cells": out,
            "all_finite": finite,
            "max_diff_over_top_tension": worst if finite else math.nan,
            "refusals_match": all(o["tool_refused"] == o["table_refused"] for o in out),
            "contact_sides_match": all(o.get("same_contact_side", True) for o in out)}


def _random_point(table, rng):
    p = {}
    for a, vals in table.axes.items():
        lo, hi = vals[0], vals[-1]
        if a in jt.LOG_AXES:
            p[a] = math.exp(rng.uniform(math.log(lo), math.log(hi)))
        else:
            p[a] = rng.uniform(lo, hi)
    return p


def _direct(name, p):
    if name == "itube":
        return jt.itube_cell(**p)
    return jt.jtube_cell(**p, allow_refusal=name == "jtube_buoyant")


def _stats(xs):
    """Median (mean of the two middle values for an even count), p99 as the
    lower nearest rank, and maximum; None for no values."""
    xs = sorted(xs)
    if not xs:
        return None
    return {"points": len(xs), "median": statistics.median(xs),
            "p99": xs[int(0.99 * (len(xs) - 1))], "max": xs[-1]}


def _timing(name, table, n=1000, seed=194):
    rng = random.Random(seed)
    pts = [_random_point(table, rng) for _ in range(n)]
    t0 = time.perf_counter()
    res = [jt.lookup_tension(table, ["top_tension_kn"], **p) for p in pts]
    t_lookup = (time.perf_counter() - t0) / n
    t0 = time.perf_counter()
    direct = [_direct(name, p)["top_tension_kn"] for p in pts]
    t_direct = (time.perf_counter() - t0) / n
    all_e, trusted_e, nan_points = [], [], 0
    # Refusal disagreements, counted before the NaN points are skipped.
    # A trusted lookup must agree with the direct call on refusal (NaN) both ways.
    disagree = {"lookup_finite_direct_refused": 0, "lookup_nan_direct_finite": 0,
                "trusted_finite_direct_refused": 0, "trusted_nan_direct_finite": 0}
    for lr, q in zip(res, direct):
        v = lr.values["top_tension_kn"]
        if math.isnan(q) and not math.isnan(v):
            disagree["lookup_finite_direct_refused"] += 1
            disagree["trusted_finite_direct_refused"] += lr.trusted
        if math.isnan(v) and not math.isnan(q):
            disagree["lookup_nan_direct_finite"] += 1
            disagree["trusted_nan_direct_finite"] += lr.trusted
        if math.isnan(v) or math.isnan(q):
            nan_points += 1
            continue
        e = abs(v - q) / max(abs(q), 1e-9)
        all_e.append(e)
        if lr.trusted:
            trusted_e.append(e)

    return {"points": n, "lookup_us": t_lookup * 1e6, "direct_call_us": t_direct * 1e6,
            "points_with_nan": nan_points, "refusal_disagreements": disagree,
            "rel_error_all": _stats(all_e),
            "rel_error_trusted": _stats(trusted_e)}


# Deckhand ``jtube_pull_in`` input limits (tool schema): friction 0-2, one line
# section at most 10,000 m long, weight -100 to 100 kN/m, radius and straight
# length at most 5,000 m, back tension at most 100,000 kN.
TOOL_MU_MAX, TOOL_LINE_MAX_M = 2.0, 10_000.0


def _line_m(p):
    return p["bend_radius_m"] * math.radians(p["bend_angle_deg"]) + p["tube_length_m"]


class _Ranges:
    """Actual sampled range of each input, and the cases outside the tool limits."""

    def __init__(self):
        self.lo, self.hi, self.cases, self.outside = {}, {}, 0, {}

    def add(self, p):
        self.cases += 1
        for k, v in p.items():
            self.lo[k] = min(self.lo.get(k, v), v)
            self.hi[k] = max(self.hi.get(k, v), v)
        line = _line_m(p)
        self.lo["line_m"] = min(self.lo.get("line_m", line), line)
        self.hi["line_m"] = max(self.hi.get("line_m", line), line)
        for key, bad in (("mu above 2", p["mu"] > TOOL_MU_MAX),
                         ("line section above 10,000 m", line > TOOL_LINE_MAX_M)):
            self.outside[key] = self.outside.get(key, 0) + bool(bad)

    def report(self):
        return {"cases": self.cases, "min": self.lo, "max": self.hi,
                "outside_tool_limits": self.outside}


def probes(n, seed=13):
    """Random paired module probes off the grid (w >= 0 and buoyant).

    They exercise the module, not only tool-valid cases: the nudged friction may
    exceed the tool's 2 and the line section its 10,000 m. ``ranges`` records
    the sampled ranges and the cases outside the tool limits.
    """
    rng = random.Random(seed)
    base_r, nudged_r, buoy_r = _Ranges(), _Ranges(), _Ranges()
    at_90 = 0

    def lu(lo, hi):
        return math.exp(rng.uniform(math.log(lo), math.log(hi)))

    breaks = {"T below back tension": 0, "T falls as mu rises": 0,
              "T falls as bend angle rises": 0, "T falls as back tension rises": 0,
              "differs from ODE by more than 1e-5": 0, "error": 0}
    examples, worst = [], 0.0
    for i in range(n):
        p = dict(bend_angle_deg=rng.choice([rng.uniform(0.01, 90.0), 90.0, lu(0.001, 1.0)]),
                 bend_radius_m=lu(0.5, 5000.0),
                 mu=rng.choice([0.0, lu(0.001, 2.0), rng.uniform(0.0, 2.0)]),
                 w_kn_m=rng.choice([0.0, lu(1e-4, 100.0)]),
                 tube_length_m=lu(0.5, 5000.0),
                 back_tension_kn=rng.choice([0.0, lu(1e-3, 1e5)]))
        base_r.add(p)
        at_90 += p["bend_angle_deg"] == 90.0
        try:
            T = jt.jtube_cell(**p)["top_tension_kn"]
            if T < p["back_tension_kn"] * (1 - 1e-12) - 1e-12:
                breaks["T below back tension"] += 1
                examples.append(p)
            for ax, key in (("mu", "T falls as mu rises"),
                            ("bend_angle_deg", "T falls as bend angle rises"),
                            ("back_tension_kn", "T falls as back tension rises")):
                q = dict(p)
                q[ax] = min(90.0, p[ax] * 1.01 + 0.01) if ax == "bend_angle_deg" else p[ax] * 1.01 + 1e-3
                if q[ax] != p[ax]:
                    nudged_r.add(q)
                if q[ax] != p[ax] and jt.jtube_cell(**q)["top_tension_kn"] < T * (1 - 1e-9) - 1e-12:
                    breaks[key] += 1
                    examples.append(q)
            if i % 4 == 0:
                o = jt.ode_top_tension(**p, steps=4000)["top_tension_kn"]
                d = abs(o - T) / max(abs(o), p["back_tension_kn"], 1e-6)
                worst = max(worst, d)
                if d > 1e-5:
                    breaks["differs from ODE by more than 1e-5"] += 1
                    examples.append(p)
        except ValueError:
            breaks["error"] += 1
            examples.append(p)
    # Buoyant lines: the module refuses exactly where an independent ODE needs compression.
    b = {"probes": n // 2, "refused": 0, "accepted": 0, "refused_but_ODE_in_tension": 0,
         "accepted_but_ODE_in_compression": 0, "accepted_differs_from_ODE": 0}
    for _ in range(n // 2):
        p = dict(bend_angle_deg=rng.uniform(0.5, 90.0), bend_radius_m=lu(1.0, 300.0),
                 mu=rng.uniform(0.0, 2.0), w_kn_m=-lu(1e-3, 20.0), tube_length_m=lu(0.5, 500.0),
                 back_tension_kn=rng.choice([0.0, lu(1e-2, 1e4)]))
        buoy_r.add(p)
        r = jt.jtube_cell(**p, allow_refusal=True)
        o = jt.ode_top_tension(**p, steps=2000)
        low = min(o["min_bend_tension_kn"], o["top_tension_kn"])
        scale = max(p["back_tension_kn"], abs(p["w_kn_m"]) * p["bend_radius_m"], 1e-9)
        if r["refused"]:
            b["refused"] += 1
            b["refused_but_ODE_in_tension"] += low > 1e-6 * scale
        else:
            b["accepted"] += 1
            b["accepted_but_ODE_in_compression"] += low < -1e-6 * scale
            b["accepted_differs_from_ODE"] += abs(o["top_tension_kn"] - r["top_tension_kn"]) / scale > 1e-6
    return {"probes": n, "seed": seed, "breaks": breaks, "ode_checked": (n + 3) // 4,
            "ode_max_rel_diff": worst, "examples": examples[:20], "buoyant": b,
            "bend_angle_at_90_deg": at_90,
            "ranges": {"base": base_r.report(), "nudged": nudged_r.report(),
                       "buoyant": buoy_r.report()}}


def main(argv=None):
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--out", default=str(ROOT / "reports" / "lookup" / "jtube"))
    ap.add_argument("--docs", default=str(ROOT / "docs" / "lookup" / "jtube"))
    ap.add_argument("--probes", type=int, default=2000)
    args = ap.parse_args(argv)
    out, docs = Path(args.out), Path(args.docs)
    out.mkdir(parents=True, exist_ok=True)
    docs.mkdir(parents=True, exist_ok=True)

    t0 = time.perf_counter()
    base = jt.build_all(refine=False)
    t_base = time.perf_counter() - t0
    t0 = time.perf_counter()
    tables = jt.build_all()
    t_build = time.perf_counter() - t0

    per_table, all_violations = {}, []
    for name in jt.TABLES:
        t, b = tables[name], base[name]
        rep, brep = check(t, jt.invariants(name)), check(b, jt.invariants(name))
        paths = save(t, out / name)
        all_violations += [{"table": name, **v.__dict__} for v in rep.violations]
        per_table[name] = {
            "fixed": t.fixed,
            "base": {"axes": {k: len(v) for k, v in b.axes.items()}, "cells": len(b),
                     "violations": brep.counts()},
            "refined": {
                "axes": {k: len(v) for k, v in t.axes.items()},
                "axis_values": t.axes,
                "cells": len(t),
                "refine_passes": t.meta["refine_passes"],
                "refine_capped": t.meta["refine_capped"],
                "checked": rep.checked,
                "violations": rep.counts(),
                "file_bytes": {k: Path(p).stat().st_size for k, p in paths.items()},
            },
            "flag_counts": {f: sum(1 for r in t if r.get(f)) for f in t.flags},
            "timing": _timing(name, t),
        }
    (out / "violations.json").write_text(json.dumps(all_violations, indent=0, default=str),
                                         encoding="utf-8")
    t0 = time.perf_counter()
    probe = probes(args.probes)
    t_probe = time.perf_counter() - t0
    summary = {
        "module": "digitalmodel.marine_ops.installation.jtube_pull_in.jtube_pull_in",
        "cells_refined_total": sum(len(t) for t in tables.values()),
        "cells_base_total": sum(len(t) for t in base.values()),
        "violations_total": len(all_violations),
        "build_seconds": {"base": t_base, "refined": t_build, "probes": t_probe},
        "tables": per_table,
        "probes": probe,
        "deckhand": _deckhand(tables),
        "hand_checks": _hand(tables),
    }
    text = json.dumps(summary, indent=1, default=float) + "\n"
    with open(docs / "summary.json", "w", encoding="utf-8", newline="\n") as fh:
        fh.write(text)
    print(json.dumps({k: summary[k] for k in ("cells_refined_total", "cells_base_total",
                                              "violations_total", "build_seconds")}, indent=1))
    print(json.dumps(summary["deckhand"], indent=1)[:3000])
    print(json.dumps(summary["hand_checks"], indent=1))
    print(json.dumps({k: v for k, v in probe.items() if k != "examples"}, indent=1))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
