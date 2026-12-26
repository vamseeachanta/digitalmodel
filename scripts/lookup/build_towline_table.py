#!/usr/bin/env python
"""Build the towline load and required bollard pull lookup tables.

Usage:
    python scripts/lookup/build_towline_table.py [--out reports/lookup/towline]
        [--docs docs/lookup/towline]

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
from digitalmodel.lookup import towline as tl  # noqa: E402
from digitalmodel.marine_operations.towing.design_checks import (  # noqa: E402
    TowEquipment,
    check_towing_gear,
)

DECKHAND = ROOT / "tests" / "lookup" / "data" / "towline_deckhand_cells.json"

# Hand calculations shown in docs/lookup/towline/README.md.
HAND_CELLS = [
    ("H1 stationary barge, 36 m/s wind (recorded Deckhand inputs)", "pull",
     dict(tow_speed_m_s=0.0, wind_speed_m_s=36.0, current_speed_m_s=1.0, hs_m=5.0,
          tug_efficiency=0.8, reflection_coefficient=0.67, wind_area_m2=2000.0,
          shape_coefficient=1.2, bow_area_m2=800.0, drag_coefficient=1.0, beam_m=40.0),
     {"wind_t": 193.79241637, "current_t": 41.80836473, "wave_drift_t": 57.5153125,
      "towline_load_t": 293.11609360, "required_bp_t": 366.39511700}),
    ("H2 under way at 2 m/s", "pull",
     dict(tow_speed_m_s=2.0, wind_speed_m_s=10.0, current_speed_m_s=0.5, hs_m=5.0,
          tug_efficiency=0.4, reflection_coefficient=0.45, wind_area_m2=800.0,
          shape_coefficient=1.1, bow_area_m2=400.0, drag_coefficient=1.2, beam_m=25.0),
     {"wind_t": 7.895246593, "current_t": 156.7813677, "wave_drift_t": 16.21582031,
      "towline_load_t": 180.89243465, "required_bp_t": 452.23108663}),
    ("H3 gear, 70 t tug", "gear", dict(bp_t=70.0, dynamic_factor=1.0),
     {"n001_mbl_other_t": 175.0, "n001_leg_other_t": 215.0, "n001_mbl_benign_t": 140.0,
      "dnv2020_mbl_t": 153.7171344, "dnv2010_mbl_t": 176.4, "abs2014_mbl_t": 140.0}),
    ("H4 gear, 40 t tug, dynamic factor 1.5", "gear", dict(bp_t=40.0, dynamic_factor=1.5),
     {"n001_mbl_other_t": 120.0, "n001_leg_other_t": 150.0, "dnv2010_mbl_t": 180.0,
      "abs2014_mbl_t": 120.0}),
    ("H5 beam wind under way", "drift_beam",
     dict(tow_speed_m_s=2.0, current_speed_m_s=0.0, wind_speed_m_s=25.0, water_area_m2=0.0,
          water_cd=0.0, air_area_m2=3000.0, air_cd=1.0),
     {"towline_load_n": 91942.81225, "side_force_n": 1149285.1531, "resultant_n": 1152957.0}),
    ("H6 drift per metre of beam", "drift_unit", dict(hs_m=4.0, reflection_coefficient=0.88),
     {"drift_unit_t_m": 1.58752}),
    ("H7 unit wind and current at 1 m/s tow speed", "speed_unit",
     dict(tow_speed_m_s=1.0, wind_speed_m_s=20.0, current_speed_m_s=1.0),
     {"wind_unit_t_m2": 0.02747635533, "current_unit_t_m2": 0.2090418237}),
]

_CELL = {"pull": tl.pull_cell, "gear": tl.gear_cell, "drift_beam":
         lambda **k: tl.drift_cell(**k, heading="beam"), "drift_unit": tl.drift_unit_cell,
         "speed_unit": tl.speed_unit_cell}


def _hand():
    out = []
    for label, table, point, expect in HAND_CELLS:
        row = _CELL[table](**point)
        for col, hand in expect.items():
            v = row[col]
            out.append({"cell": label, "table": table, "inputs": point, "output": col,
                        "hand": hand, "module": v,
                        "rel_diff": abs(v - hand) / abs(hand) if hand else abs(v)})
    return out


def _pull_point(rng):
    return {"tow_speed_m_s": rng.uniform(0, 3), "wind_speed_m_s": rng.uniform(0, 40),
            "current_speed_m_s": rng.uniform(0, 2), "hs_m": rng.uniform(0, 8),
            "tug_efficiency": rng.uniform(0.4, 1.0), "reflection_coefficient": rng.uniform(0.4, 1),
            "wind_area_m2": rng.uniform(100, 10000), "shape_coefficient": rng.uniform(0.5, 1.5),
            "bow_area_m2": rng.uniform(50, 5000), "drag_coefficient": rng.uniform(0.5, 1.5),
            "beam_m": rng.uniform(10, 150)}


def compose(speed_unit, drift_unit, p):
    """Required BP from the two per-unit tables (README, "How to read the tables")."""
    tl._overrides(p, (*tl._PULL_AXES, "height_coefficient"), "pull")
    p = {key: tl._input(key, value) for key, value in p.items()}
    s = tl.lookup_towline(speed_unit, None, tow_speed_m_s=p["tow_speed_m_s"],
                          wind_speed_m_s=p["wind_speed_m_s"],
                          current_speed_m_s=p["current_speed_m_s"])
    d = tl.lookup_towline(drift_unit, ["drift_unit_t_m"], hs_m=p["hs_m"],
                          reflection_coefficient=p["reflection_coefficient"])
    if not s.trusted or not d.trusted:
        raise ValueError(f"untrusted unit lookup, outside grid: {s.outside_grid + d.outside_grid}")
    load = (s.values["wind_unit_t_m2"] * p["wind_area_m2"] * p["shape_coefficient"]
            * p.get("height_coefficient", tl.HEIGHT_COEFFICIENT)
            + s.values["current_unit_t_m2"] * p["bow_area_m2"] * p["drag_coefficient"]
            + d.values["drift_unit_t_m"] * p["beam_m"])
    return load, tl._finite("required_bp_t", load / p["tug_efficiency"])


def _stats(errs):
    errs = sorted(tl._input("relative error", e) for e in errs)
    if not errs:
        raise ValueError("at least one relative error is required")
    return {"median": statistics.median(errs), "p99": errs[math.ceil(0.99 * len(errs)) - 1],
            "max": errs[-1]}


def _accuracy(tables, n=2000, seed=223):
    if isinstance(n, bool) or not isinstance(n, int) or n < 1:
        raise ValueError("n must be a positive integer")
    rng = random.Random(seed)
    pts = [_pull_point(rng) for _ in range(n)]
    direct = [tl.pull_cell(**p)["required_bp_t"] for p in pts]
    t0 = time.perf_counter()
    full = [tl.lookup_towline(tables["pull"], ["required_bp_t"], **p).values["required_bp_t"]
            for p in pts]
    t_full = (time.perf_counter() - t0) / n
    t0 = time.perf_counter()
    comp = [compose(tables["speed_unit"], tables["drift_unit"], p)[1] for p in pts]
    t_comp = (time.perf_counter() - t0) / n
    t0 = time.perf_counter()
    for p in pts:
        tl.pull_cell(**p)
    t_direct = (time.perf_counter() - t0) / n
    return {"points": n, "ranges": "tow 0-3 m/s, wind 0-40 m/s, current 0-2 m/s, Hs 0-8 m, "
                                   "efficiency 0.4-1, R 0.4-1, areas, coefficients and beam "
                                   "uniform in ordinary ranges",
            "pull_table_rel_error": _stats([abs(a - d) / d for a, d in zip(full, direct)]),
            "unit_tables_rel_error": _stats([abs(a - d) / d for a, d in zip(comp, direct)]),
            "lookup_us": {"pull_table": t_full * 1e6, "unit_tables": t_comp * 1e6,
                          "direct_cell": t_direct * 1e6}}


def _deckhand(tables):
    doc = json.loads(DECKHAND.read_text(encoding="utf-8"))
    pull, worst = [], {}
    for c in doc["cells"] if "cells" in doc else doc["pull_cells"]:
        row = tl.pull_cell(**c["inputs"])
        look = tl.lookup_towline(tables["pull"], None, **c["inputs"])
        rel = {}
        for tool, col in (("wind_force_tf", "wind_t"), ("current_force_tf", "current_t"),
                          ("wave_drift_force_tf", "wave_drift_t"),
                          ("tow_force_tf", "towline_load_t"),
                          ("required_bollard_pull_tf", "required_bp_t")):
            t = c["result"][tool]
            rel[col] = abs(row[col] - t) / abs(t) if t else abs(row[col] - t)
            worst[col] = max(worst.get(col, 0.0), rel[col])
        t = c["result"]["required_bollard_pull_tf"]
        lt = look.values["required_bp_t"]
        rel["table_lookup"] = abs(lt - t) / abs(t) if t else abs(lt - t)
        worst["table_lookup"] = max(worst.get("table_lookup", 0.0), rel["table_lookup"])
        ut = compose(tables["speed_unit"], tables["drift_unit"], c["inputs"])[1]
        rel["unit_tables_lookup"] = abs(ut - t) / abs(t) if t else abs(ut - t)
        worst["unit_tables_lookup"] = max(worst.get("unit_tables_lookup", 0.0),
                                          rel["unit_tables_lookup"])
        pull.append({"inputs": c["inputs"], "tool_required_bp_t": t,
                     "module_required_bp_t": row["required_bp_t"], "table_lookup_t": lt,
                     "unit_tables_lookup_t": ut,
                     "lookup_outside_grid": look.outside_grid, "rel_diff": rel})
    gear, verdicts, withheld = [], 0, 0
    for c in doc["gear_cells"]:
        p = c["inputs"]
        g = tl.gear_cell(p["bp_t"], 1.0)
        k = "benign" if p["benign"] else "other"
        res = c["result"]
        rel_mbl = abs(g[f"n001_mbl_{k}_t"] - res["required_towline_mbl_t"]) / res[
            "required_towline_mbl_t"]
        rel_leg = abs(g[f"n001_leg_{k}_t"] - res["required_bridle_leg_ulc_t"]) / res[
            "required_bridle_leg_ulc_t"]
        worst["gear_mbl"] = max(worst.get("gear_mbl", 0.0), rel_mbl)
        worst["gear_leg"] = max(worst.get("gear_leg", 0.0), rel_leg)
        entry = {"inputs": p, "tool_mbl_t": res["required_towline_mbl_t"],
                 "module_mbl_t": g[f"n001_mbl_{k}_t"], "rel_mbl": rel_mbl, "rel_leg": rel_leg}
        if p["selected_mbl_t"] is not None:
            chk = check_towing_gear(TowEquipment(p["bp_t"] * tl.N_PER_TF, 1.0,
                                                 p["selected_mbl_t"] * tl.N_PER_TF,
                                                 1e12), benign_area=p["benign"])
            entry["tool_strong_enough"] = res["towline_strong_enough"]
            entry["module_towline_ok"] = chk.towline_ok
            if res["towline_strong_enough"] is None:
                withheld += 1  # the tool withholds a verdict when a unit check warns
            else:
                verdicts += chk.towline_ok == res["towline_strong_enough"]
        gear.append(entry)
    return {"source": doc["note"], "server_commit": doc["server_commit"],
            "retrieved_utc": doc["retrieved_utc"], "pull_cells": pull, "gear_cells": gear,
            "max_rel_diff": worst,
            "gear_verdicts_agree": verdicts,
            "gear_verdicts_withheld_by_tool": withheld,
            "gear_verdicts_checked": sum(1 for c in doc["gear_cells"]
                                         if c["inputs"]["selected_mbl_t"] is not None)
            - withheld}


def _continuity():
    """Factor on either side of each rule breakpoint (the rules have no steps)."""
    out = []
    for col, bp in (("n001_factor_other", 40.0), ("n001_factor_other", 100.0),
                    ("dnv2010_factor", 40.0), ("dnv2010_factor", 90.0),
                    ("dnv2020_factor", 200.0 / tl.GRAVITY_M_S2),
                    ("dnv2020_factor", 1000.0 / tl.GRAVITY_M_S2)):
        lo, hi = tl.gear_cell(bp * (1 - 1e-9), 1.0)[col], tl.gear_cell(bp, 1.0)[col]
        out.append({"factor": col, "bp_t": bp, "below": lo, "at": hi, "step": abs(hi - lo)})
    return out


def main(argv=None):
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--out", default=str(ROOT / "reports" / "lookup" / "towline"))
    ap.add_argument("--docs", default=str(ROOT / "docs" / "lookup" / "towline"))
    args = ap.parse_args(argv)
    out, docs = Path(args.out), Path(args.docs)
    out.mkdir(parents=True, exist_ok=True)
    docs.mkdir(parents=True, exist_ok=True)

    t0 = time.perf_counter()
    base = tl.build_all(refine=False)
    t_base = time.perf_counter() - t0
    t0 = time.perf_counter()
    tables = tl.build_all()
    t_build = time.perf_counter() - t0

    per_table, all_violations = {}, []
    for name in tl.TABLES:
        t, b = tables[name], base[name]
        rep, brep = check(t, tl.invariants(name)), check(b, tl.invariants(name))
        paths = save(t, out / name)
        viol = [{"table": name, **v.__dict__} for v in rep.violations]
        all_violations += viol
        per_table[name] = {
            "function": t.meta["function"],
            "base": {"axes": {k: len(v) for k, v in b.axes.items()}, "cells": len(b),
                     "violations": {k: n for k, n in brep.counts().items() if n}},
            "refined": {
                "axes": {k: len(v) for k, v in t.axes.items()},
                "axis_ranges": {k: [v[0], v[-1]] for k, v in t.axes.items()},
                "cells": len(t),
                "refine_passes": t.meta["refine_passes"],
                "refine_capped": t.meta["refine_capped"],
                "invariants": len(rep.checked),
                "checked": rep.checked,
                "violations": {k: n for k, n in rep.counts().items() if n},
                "violating_cells": len(rep.cells()),
                "file_bytes": {k: Path(p).stat().st_size for k, p in paths.items()},
            },
        }
    (out / "violations.json").write_text(json.dumps(all_violations, indent=0, default=str),
                                         encoding="utf-8")
    summary = {
        "cells_refined_total": sum(len(t) for t in tables.values()),
        "cells_base_total": sum(len(t) for t in base.values()),
        "invariants_total": sum(p["refined"]["invariants"] for p in per_table.values()),
        "violations_total": len(all_violations),
        "build_seconds": {"base": t_base, "refined": t_build},
        "tables": per_table,
        "accuracy": _accuracy(tables),
        "continuity": _continuity(),
        "deckhand": _deckhand(tables),
        "hand_checks": _hand(),
        "probes": tl.run_probes(),
    }
    text = json.dumps(summary, indent=1, default=float) + "\n"
    with open(docs / "summary.json", "w", encoding="utf-8", newline="\n") as fh:
        fh.write(text)
    print(json.dumps({k: summary[k] for k in ("cells_refined_total", "violations_total",
                                               "accuracy", "build_seconds")}, indent=1))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
