"""Reduce HT-03 runs: pressure drop, thermocouple rises, heat balance, grid uncertainty.

Usage: python reduce.py <runs folder> <output folder>   (writes results.json, CSV files and figures)
"""

from __future__ import annotations

import csv
import json
import sys
from pathlib import Path

import numpy as np

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
sys.path.insert(0, str(HERE.parents[0] / "common"))
import make_case as mc  # noqa: E402
import ofcase as of  # noqa: E402
import study  # noqa: E402

# Read from the paper's scanned figures: rises from Fig. 6a (deg C), pressure drop from Fig. 4 (bar).
MEASURED = {226: dict(rise=[39.8, 49.1, 61.4, 70.2], dp=0.045), 890: dict(rise=[24.0, 28.7, 33.9, 39.2], dp=0.305),
            1454: dict(rise=[20.8, 24.6, 28.9, 32.9], dp=0.697)}
# The paper's own prediction, read from Fig. 7a (less the inlet temperature) and Fig. 4b
PAPER = {226: dict(rise=[40.0, 52.0, 63.3, 73.0], dp=0.062), 890: dict(rise=[25.0, 32.4, 37.8, 42.6], dp=0.373),
         1454: dict(rise=[22.1, 28.5, 33.5, 37.7], dp=0.738)}


def last(case, rel, n=1):
    hits = sorted((case / "postProcessing").glob(rel))
    return np.array(of.table(hits[-1])[-n:])


def reduce_case(case):
    s = json.loads((case / "case_setup.json").read_text(encoding="utf-8"))
    m = json.loads((case / "manifest.json").read_text(encoding="utf-8"))
    t_in, u = s["T_in_C"] + 273.15, s["u_in"]
    tc = last(case, "thermocouples/copper/*/T", 11)
    dp_ch = last(case, "water/pIn/*/surfaceFieldValue.dat", 11)[:, 1]
    mdot = abs(last(case, "water/mIn/*/surfaceFieldValue.dat")[0, 1])
    t_out = last(case, "water/tOut/*/surfaceFieldValue.dat")[0, 1]
    g_in = last(case, "water/gIn/*/surfaceFieldValue.dat")[0, 1]
    q = {}
    for r in mc.REGIONS:
        f = sorted((case / "postProcessing").glob(f"{r}/q_{r}/*/wallHeatFlux.dat"))[-1]
        for line in f.read_text(encoding="utf-8").splitlines():
            if not line.startswith("#"):
                w = line.split()
                q[f"{r}:{w[1]}"] = float(w[4])
    heat = s["heat_half_cell_W"]
    to_water = mdot * mc.CP * (t_out - t_in)
    # conduction out of the inlet face; the outward normal gradient is grad(T).n
    q_inlet = float(mc.k_w(t_in) * g_in)
    plenum = mc.RHO * u**2                       # contraction + expansion, loss coefficients 1 (paper, Eqs. 19 to 22)
    rise = tc[-1, 1:] - t_in
    meas, paper = MEASURED[s["Re"]], PAPER[s["Re"]]
    return {
        "Re": s["Re"], "grid": s["grid"], "refinement": s["refinement"], "cells": m["cells_total"],
        "water_cells": m["cells"]["water"], "iterations": m["steps"], "wall_s": m["wall_s"]["solver"],
        "partition_md5": m["partition_md5"],
        "rise_K": [float(x) for x in rise], "rise_measured_K": meas["rise"],
        "rise_error_pct": [float(100 * (a / b - 1)) for a, b in zip(rise, meas["rise"])],
        "rise_paper_model_K": paper["rise"], "dp_paper_model_bar": paper["dp"],
        "rise_vs_paper_model_pct": [float(100 * (a / b - 1)) for a, b in zip(rise, paper["rise"])],
        "dp_vs_paper_model_pct": float(100 * ((dp_ch[-1] + plenum) / 1e5 / paper["dp"] - 1)),
        "dp_channel_Pa": float(dp_ch[-1]), "dp_plenum_Pa": float(plenum),
        "dp_total_bar": float((dp_ch[-1] + plenum) / 1e5), "dp_measured_bar": meas["dp"],
        "dp_error_pct": float(100 * ((dp_ch[-1] + plenum) / 1e5 / meas["dp"] - 1)),
        "f_Re_apparent": float(dp_ch[-1] * mc.D_H / (2 * mc.L * mc.RHO * u**2) * s["Re"]),
        "heat_in_W": heat, "heat_to_water_W": float(to_water), "heat_out_inlet_W": q_inlet,
        "heat_balance_pct": float(100 * (to_water + q_inlet - q.get("cover:coverTop", 0.0) - heat) / heat),
        "interface": {k: v for k, v in q.items() if "_to_" in k},
        "interface_mismatch_pct": float(100 * abs(q["copper:copper_to_water"] + q["water:water_to_copper"]) / heat),
        "share_side_and_floor_pct": float(100 * q["water:water_to_copper"] / heat),
        "drift_last_100_iterations": {
            "rise_K": float(np.max(np.abs(tc[-1, 1:] - tc[0, 1:]))),
            "dp_pct": float(100 * abs(dp_ch[-1] / dp_ch[0] - 1))}}


def duct_theory(re):
    """Laminar rectangular duct (Shah and London): developed f Re, and apparent f Re from a uniform inlet.

    The excess-pressure number K and constant C of the developing-flow fit are
    interpolated between aspect ratios 0.2 and 0.5.
    """
    a = 2 * mc.W_CH / mc.H_CH
    f_re = 24 * (1 - 1.3553 * a + 1.9467 * a**2 - 1.7012 * a**3 + 0.9564 * a**4 - 0.2537 * a**5)
    k, c = np.interp(a, (0.2, 0.5), (0.931, 1.28)), np.interp(a, (0.2, 0.5), (7.6e-5, 2.1e-4))
    x = mc.L / (mc.D_H * re)
    e = 3.44 / np.sqrt(x)
    return float(f_re), float(e + (k / (4 * x) + f_re - e) / (1 + c / x**2))


def reduce_unheated(case):
    """Friction of the unheated run: the developed gradient near the outlet, and the whole channel."""
    s = json.loads((case / "case_setup.json").read_text(encoding="utf-8"))
    a = np.loadtxt(sorted((case / "postProcessing").glob("lineWater/water/*/centre_*.xy"))[-1])
    m = (a[:, 0] > 0.8 * mc.L) & (a[:, 0] < 0.97 * mc.L)
    grad = -np.polyfit(a[m, 0], a[m, 2], 1)[0]
    u, re = s["u_in"], s["Re"]
    dyn = 2 * mc.RHO * u**2 / mc.D_H
    f_dev, f_app = duct_theory(re)
    dp = last(case, "water/pIn/*/surfaceFieldValue.dat", 11)[:, 1]
    r = dict(run=case.name, Re=re, grid=s["grid"], f_Re_outlet=float(grad / dyn * re), f_Re_developed_theory=f_dev,
             f_Re_apparent=float(dp[-1] / mc.L / dyn * re), f_Re_apparent_theory=f_app,
             drift_pct=float(100 * abs(dp[-1] / dp[0] - 1)), dp_channel_Pa=float(dp[-1]))
    r["outlet_error_pct"] = 100 * (r["f_Re_outlet"] / f_dev - 1)
    r["apparent_error_pct"] = 100 * (r["f_Re_apparent"] / f_app - 1)
    return r


def main(runs, out):
    runs, out = Path(runs), Path(out)
    out.mkdir(parents=True, exist_ok=True)
    rows = []
    for re in mc.FLOWS:
        for g in mc.GRIDS:
            c = runs / f"re{re}_{g}"
            m = c / "manifest.json"
            if m.exists() and json.loads(m.read_text(encoding="utf-8"))["finished"]:
                rows.append(reduce_case(c))
    res = {"case": "HT-03", "runs": rows, "grid_uncertainty": {}, "unheated_check": [
        reduce_unheated(c) for c in sorted(runs.glob("unheated_*"))
        if (c / "manifest.json").exists() and json.loads((c / "manifest.json").read_text(encoding="utf-8"))["finished"]]}
    for re in mc.FLOWS:
        trip = {r["grid"]: r for r in rows if r["Re"] == re}
        if len(trip) == 3:
            h = [1 / trip[g]["refinement"] for g in mc.GRIDS]
            qty = {f"rise_T{i + 1}_K": [trip[g]["rise_K"][i] for g in mc.GRIDS] for i in range(4)}
            qty["dp_channel_Pa"] = [trip[g]["dp_channel_Pa"] for g in mc.GRIDS]
            res["grid_uncertainty"][str(re)] = {k: study.uncertainty(h, v) for k, v in qty.items()}
    (out / "results.json").write_text(json.dumps(res, indent=1) + "\n", encoding="utf-8")
    with open(out / "runs.csv", "w", newline="", encoding="utf-8") as f:
        w = csv.writer(f)
        w.writerow(["Re", "grid", "cells", "T1_K", "T2_K", "T3_K", "T4_K", "dp_channel_Pa", "dp_total_bar",
                    "dp_measured_bar", "heat_balance_pct"])
        for r in rows:
            w.writerow([r["Re"], r["grid"], r["cells"], *(f"{x:.3f}" for x in r["rise_K"]), f"{r['dp_channel_Pa']:.1f}",
                        f"{r['dp_total_bar']:.4f}", r["dp_measured_bar"], f"{r['heat_balance_pct']:.3f}"])
    return res


if __name__ == "__main__":
    r = main(*sys.argv[1:3])
    for x in r["runs"]:
        print(x["Re"], x["grid"], x["cells"], "rise err %", [round(e, 1) for e in x["rise_error_pct"]], "dp",
              round(x["dp_total_bar"], 4), round(x["dp_error_pct"], 1), "bal", round(x["heat_balance_pct"], 3),
              "fRe", round(x["f_Re_apparent"], 2), "drift", x["drift_last_100_iterations"])
    for x in r["unheated_check"]:
        print(x)
    for re, u in r["grid_uncertainty"].items():
        for k, v in u.items():
            print(re, k, v)
