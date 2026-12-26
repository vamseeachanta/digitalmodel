#!/usr/bin/env python
"""Build the linear wave dispersion (wave number) lookup tables.

Usage:
    python scripts/lookup/build_wave_number_table.py [--out reports/lookup/wave_number]
        [--docs docs/lookup/wave_number]

Writes the four tables (CSV, Parquet when pyarrow imports, meta JSON) and the
violation list to ``--out`` (ignored by git), and ``summary.json`` to ``--docs``.
"""

from __future__ import annotations

import argparse
import json
import math
import random
import sys
import time
from pathlib import Path

import numpy as np

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "src"))

from digitalmodel.hydrodynamics.diffraction.long_wave_limits import wavenumber  # noqa: E402
from digitalmodel.lookup import check, lookup, save  # noqa: E402
from digitalmodel.lookup import wave_number as wn  # noqa: E402
from digitalmodel.wave_loads.theory import apparent_period  # noqa: E402

DECKHAND = ROOT / "tests" / "lookup" / "data" / "wave_number_deckhand_cells.json"

# Hand calculations shown in docs/lookup/wave_number/README.md (bisection on
# x tanh x = s, and closed forms in the two limits and for a deep-water current).
HAND_CELLS = [
    ("H1 T 10 s, h 50 m (solve_dispersion docstring, #5056)", "dispersion", {"T": 10.0, "h": 50.0},
     {"k": 0.04154100063, "L": 151.252623}),
    ("H2 T 8 s, h 10 m (Deckhand spot check)", "dispersion", {"T": 8.0, "h": 10.0},
     {"k": 0.08864112882, "L": 70.88340808}),
    ("H3 T 12 s, h 30 m", "dispersion", {"T": 12.0, "h": 30.0},
     {"k": 0.03549778802, "L": 177.0021643}),
    ("H4 T 10 s, h 3 m (CEM Example II-1-1)", "dispersion", {"T": 10.0, "h": 3.0},
     {"k": 0.1182240711, "L": 53.14641298}),
    ("H5 deep: T 5 s, h 100 m, k = omega^2 / g", "dispersion", {"T": 5.0, "h": 100.0},
     {"k": 0.16102712997550614, "L_over_L0": 1.0 - 2.0650148e-14}),
    ("H6 shallow: T 3600 s, h 4000 m, k = omega / sqrt(g h) (1 + s/6)", "dispersion",
     {"T": 3600.0, "h": 4000.0}, {"k": 8.814079837e-06}),
    ("H7 deep current: T 5 s, U +1 m/s, h 3000 m", "current", {"U": 1.0, "T": 5.0, "h": 3000.0},
     {"k": 0.1295395311, "T_app": 5.574659813}),
    ("H8 deep current: T 5 s, U -0.5 m/s, h 3000 m", "current", {"U": -0.5, "T": 5.0, "h": 3000.0},
     {"k": 0.185702415, "T_app": 4.655976233}),
]
HAND_TOL = {"k": 2e-9, "L": 2e-9, "L_over_L0": 1e-15, "T_app": 2e-9}

# Unusual inputs: (label, function, args, expected). "refuse" means a ValueError.
# A result other than the expected one is a finding; KNOWN_CAUSES names the issue.
_lw = wavenumber
PROBES = [
    ("omega NaN", _lw, (math.nan, 10.0), "refuse"),
    ("depth NaN", _lw, (1.0, math.nan), "refuse"),
    ("gravity NaN", _lw, (1.0, 10.0, math.nan), "refuse"),
    ("omega 0", _lw, (0.0, 10.0), "refuse"),
    ("depth 0", _lw, (1.0, 0.0), "refuse"),
    ("depth -5", _lw, (1.0, -5.0), "refuse"),
    ("omega inf", _lw, (math.inf, 10.0), "refuse"),
    ("depth inf (deep water, documented)", _lw, (1.0, math.inf), "finite"),
    ("numpy int64 omega and depth", _lw, (np.int64(1), np.int64(10)), "finite"),
    ("numpy float32 omega", _lw, (np.float32(0.5), 10.0), "finite"),
    ("omega True", _lw, (True, 10.0), "refuse"),
    ("depth True", _lw, (1.0, True), "refuse"),
    ("gravity True", _lw, (1.0, 10.0, True), "refuse"),
    ("omega 1e160 (omega^2 overflows)", _lw, (1e160, 10.0), "refuse"),
    ("omega 100, depth 1e306 (omega^2 h / g overflows)", _lw, (100.0, 1e306), "refuse"),
    ("omega 1e-200 (omega^2 / g underflows)", _lw, (1e-200, 10.0), "refuse"),
    ("current NaN", apparent_period, (10.0, 50.0, math.nan), "refuse_not_blocked"),
    # Refused, but by a NumPy message that does not name the current (#6394).
    ("current +inf", apparent_period, (10.0, 50.0, math.inf), "refuse_not_blocked"),
    ("current True", apparent_period, (10.0, 50.0, True), "refuse"),
]
# Issue that explains each probe whose result is not the expected one.
KNOWN_CAUSES = {
    "omega True": 6393, "depth True": 6393, "gravity True": 6393, "current True": 6393,
    "omega 1e160 (omega^2 overflows)": 6392,
    "omega 100, depth 1e306 (omega^2 h / g overflows)": 6392,
    "omega 1e-200 (omega^2 / g underflows)": 6392,
    "current NaN": 6394,
}


def _outcome(func, args):
    try:
        r = func(*args)
    except ValueError as exc:
        return "refuse_blocked" if "block" in str(exc) else "refuse", repr(exc)[:120]
    except Exception as exc:  # noqa: BLE001 - the probe records any exception type
        return f"raises {type(exc).__name__}", repr(exc)[:120]
    v = r[1] if isinstance(r, tuple) else r
    return ("finite" if math.isfinite(float(v)) else "non-finite"), repr(r)[:120]


def _probes():
    out = []
    for label, func, args, expect in PROBES:
        got, detail = _outcome(func, args)
        # "refuse_not_blocked": a ValueError that does not report blocking.
        ok = got == ("refuse" if expect == "refuse_not_blocked" else expect)
        out.append({"probe": label, "function": func.__module__ + "." + func.__name__,
                    "expected": expect, "got": got, "detail": detail, "as_expected": ok,
                    "issue": None if ok else KNOWN_CAUSES.get(label)})
    return out


def _row_at(table, point):
    return table[table.index[tuple(float(point[a]) for a in table.inputs)]]


def _timing(tables, n=2000, seed=2211):
    rng = random.Random(seed)
    disp, uni, cur = tables["dispersion"], tables["universal"], tables["current"]

    def logu(lo, hi):
        return math.exp(rng.uniform(math.log(lo), math.log(hi)))

    pts = [(logu(0.1, 90000.0), logu(0.01, 12000.0)) for _ in range(n)]
    direct = [wn.dispersion_cell(T, h)["k"] for T, h in pts]
    t0 = time.perf_counter()
    via_disp = [10.0 ** lookup(disp, {"T": T, "h": h}, ["log10_k"]).values["log10_k"]
                for T, h in pts]
    t_disp = (time.perf_counter() - t0) / n
    t0 = time.perf_counter()
    via_uni = [wn.lookup_wave(uni, T, h)["k"] for T, h in pts]
    t_uni = (time.perf_counter() - t0) / n
    t0 = time.perf_counter()
    for T, h in pts:
        wn.dispersion_cell(T, h)
    t_direct = (time.perf_counter() - t0) / n

    def stats(est, ref):
        e = sorted(abs(a / b - 1.0) for a, b in zip(est, ref))
        return {"median": e[len(e) // 2], "p99": e[int(0.99 * (len(e) - 1))], "max": e[-1]}

    cpts, cdir, cest, cratio = [], [], [], []
    while len(cpts) < 500:
        p = {"U": rng.uniform(-3.0, 3.0), "T": logu(0.5, 30.0), "h": logu(1.0, 3000.0)}
        r = lookup(cur, p, ["k", "L_over_L_still"])
        if not r.trusted:
            continue
        d = wn.current_cell(p["U"], p["T"], p["h"])
        if d["blocked"]:
            continue
        cpts.append(p)
        cdir.append(d["k"])
        cest.append(r.values["k"])
        # k from the still-water k (universal table) and the interpolated ratio.
        cratio.append(wn.lookup_current(cur, uni, p["U"], p["T"], p["h"])["k"])
    return {
        "points": n,
        "dispersion_lookup_us": t_disp * 1e6,
        "universal_lookup_us": t_uni * 1e6,
        "direct_call_us": t_direct * 1e6,
        "rel_error_k_dispersion_table_log10_k": stats(via_disp, direct),
        "rel_error_k_universal_table": stats(via_uni, direct),
        "current_points_trusted_not_blocked": len(cpts),
        "rel_error_k_current_table": stats(cest, cdir),
        "rel_error_k_current_table_via_ratio": stats(cratio, cdir),
    }


def _deckhand():
    doc = json.loads(DECKHAND.read_text(encoding="utf-8"))
    out, worst = [], {}
    regimes_agree = 0
    pairs = (("wave_number_rad_per_m", "k"), ("wavelength_m", "L"), ("phase_speed_m_s", "c"),
             ("kh", "kh"), ("depth_to_wavelength", "h_over_L"),
             ("wavelength_to_deep_water_wavelength", "L_over_L0"),
             ("wavelength_to_shallow_water_wavelength", "L_over_Ls"))
    for c in doc["cells"]:
        p = c["inputs"]
        row = wn.dispersion_cell(p["T"], p["h"], p["g"])
        rel = {col: abs(row[col] / c[tool] - 1.0) for tool, col in pairs}
        for col, v in rel.items():
            worst[col] = max(worst.get(col, 0.0), v)
        regime = "deep" if row["deep"] else "shallow" if row["shallow"] else "intermediate"
        agree = regime == c["depth_regime"]
        regimes_agree += agree
        out.append({"inputs": p, "tool_k": c["wave_number_rad_per_m"], "table_k": row["k"],
                    "tool_regime": c["depth_regime"], "table_regime": regime,
                    "max_rel_diff": max(rel.values()), "regime_agrees": agree})
    return {"source": doc["note"], "server_commit": doc["server_commit"],
            "retrieved_utc": doc["retrieved_utc"], "cells_checked": len(out),
            "regimes_agree": regimes_agree, "max_rel_diff": worst, "cells": out}


def _hand(tables):
    out = []
    for label, name, point, expect in HAND_CELLS:
        row = _row_at(tables[name], point)
        for col, hand in expect.items():
            v = row[col]
            rel = abs(v / hand - 1.0)
            out.append({"cell": label, "table": name, "inputs": point, "output": col,
                        "hand": hand, "table_value": v, "rel_diff": rel,
                        "within": rel <= HAND_TOL[col]})
    return out


def _limits(tables):
    """How close the ends of the depth range come to the deep and shallow limits."""
    d = tables["dispersion"]
    h_max, h_min = d.axes["h"][-1], d.axes["h"][0]
    deep = [r for r in d if r["h"] == h_max and r["T"] <= 60.0]
    shallow = [r for r in d if r["h"] == h_min and r["T"] >= 10.0]
    u = tables["universal"]
    return {
        "deepest_h_m": h_max,
        "deepest_T_le_60s_max_1_minus_L_over_L0": max(1.0 - r["L_over_L0"] for r in deep),
        "shallowest_h_m": h_min,
        "shallowest_T_ge_10s_max_1_minus_L_over_Ls": max(1.0 - r["L_over_Ls"] for r in shallow),
        "universal_s_min": u[0]["s"], "universal_L_over_Ls_at_s_min": u[0]["L_over_Ls"],
        "universal_s_max": u[-1]["s"], "universal_L_over_L0_at_s_max": u[-1]["L_over_L0"],
    }


def _solver_breaks(table, report):
    """Per solver: breaking cells, worst residual, and the period range where they occur."""
    out = {}
    for s in wn.SOLVERS:
        col = f"res_{s}"
        bad = [r for r in table if not r[col] <= wn.RESIDUAL_TOL]
        entry = {"cells": len(bad), "max_residual": max((r[col] for r in table), default=0.0),
                 "issue": wn.SOLVER_BREAK_ISSUES.get(s) if bad else None}
        if bad:
            entry["T_min_s"] = min(r["T"] for r in bad)
            entry["h_range_m"] = [min(r["h"] for r in bad), max(r["h"] for r in bad)]
            w = max(bad, key=lambda r: r[col])
            entry["worst_cell"] = {"T": w["T"], "h": w["h"], "residual": w[col]}
        out[s] = entry
    return out


def main(argv=None):
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--out", default=str(ROOT / "reports" / "lookup" / "wave_number"))
    ap.add_argument("--docs", default=str(ROOT / "docs" / "lookup" / "wave_number"))
    args = ap.parse_args(argv)
    out, docs = Path(args.out), Path(args.docs)
    out.mkdir(parents=True, exist_ok=True)
    docs.mkdir(parents=True, exist_ok=True)

    t0 = time.perf_counter()
    base = wn.build_all(refine=False)
    t_base = time.perf_counter() - t0
    t0 = time.perf_counter()
    tables = wn.build_all()
    t_build = time.perf_counter() - t0

    per_table, all_violations = {}, []
    for name in wn.TABLES:
        t, b = tables[name], base[name]
        rep, brep = check(t, wn.invariants(name)), check(b, wn.invariants(name))
        paths = save(t, out / name)
        viol = [{"table": name, **v.__dict__} for v in rep.violations]
        all_violations += viol
        entry = {
            "function": t.meta["function"],
            "base": {"axes": {k: len(v) for k, v in b.axes.items()}, "cells": len(b),
                     "violations": {k: n for k, n in brep.counts().items() if n}},
            "refined": {
                "axes": {k: len(v) for k, v in t.axes.items()},
                "axis_ranges": {k: [v[0], v[-1]] for k, v in t.axes.items()},
                "cells": len(t),
                "refine_passes": t.meta["refine_passes"],
                "refine_capped": t.meta["refine_capped"],
                "checked": rep.checked,
                "violations": {k: n for k, n in rep.counts().items() if n},
                "violating_cells": len(rep.cells()),
                "file_bytes": {k: Path(p).stat().st_size for k, p in paths.items()},
            },
        }
        if name == "dispersion":
            entry["refined"]["deep_cells"] = sum(1 for r in t if r["deep"])
            entry["refined"]["shallow_cells"] = sum(1 for r in t if r["shallow"])
            entry["refined"]["max_residual"] = max(r["residual"] for r in t)
        if name == "universal":
            entry["refined"]["max_residual"] = max(r["residual"] for r in t)
        if name == "current":
            entry["refined"]["blocked_cells"] = sum(1 for r in t if r["blocked"])
            entry["refined"]["max_residual"] = max(r["residual"] for r in t if not r["blocked"])
        if name == "solvers":
            entry["refined"]["breaks_by_solver"] = _solver_breaks(t, rep)
        per_table[name] = entry
    (out / "violations.json").write_text(json.dumps(all_violations, indent=0, default=str),
                                         encoding="utf-8")
    module_tables = ("dispersion", "universal", "current")
    summary = {
        "g": wn.G,
        "residual_tol": wn.RESIDUAL_TOL,
        "cells_refined_total": sum(len(t) for t in tables.values()),
        "cells_base_total": sum(len(t) for t in base.values()),
        "violations_total": len(all_violations),
        "violations_module_tables": sum(1 for v in all_violations if v["table"] in module_tables),
        "violations_solvers_table": sum(1 for v in all_violations if v["table"] == "solvers"),
        "build_seconds": {"base": t_base, "refined": t_build},
        "tables": per_table,
        "limits": _limits(tables),
        "timing": _timing(tables),
        "deckhand": _deckhand(),
        "hand_checks": _hand(tables),
        "probes": _probes(),
    }
    text = json.dumps(summary, indent=1, default=float) + "\n"
    with open(docs / "summary.json", "w", encoding="utf-8", newline="\n") as fh:
        fh.write(text)
    print(json.dumps({k: summary[k] for k in ("cells_refined_total", "violations_total",
                                              "violations_module_tables", "build_seconds")}))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
