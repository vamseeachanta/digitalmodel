"""Reduce the SW-01 runs to results.json and the figure, and compare them with IEC TR 60890.

    python reduce.py <runs folder> <this folder>

The runs folder holds coarse/, medium/ and fine/ (the grid study) and, when run, the
coarse-grid sensitivity cases named in SENSITIVITY. Every value is the mean over the
last WINDOW iterations; its half-range is the iterative uncertainty.
"""

from __future__ import annotations

import json
import math
import sys
from pathlib import Path

import numpy as np

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
sys.path.insert(0, str(HERE.parent / "common"))
import make_case as mc  # noqa: E402
import study  # noqa: E402

WINDOW = 500                       # iterations; function objects write every 10
GRIDS = ["coarse", "medium", "fine"]
SENSITIVITY = {"eps_bars_0p1": "bar emissivity 0.1", "eps_bars_0p9": "bar emissivity 0.9",
               "i1600": "1600 A (power x 1.638)"}
LEVELS = {"Tz0250": 0.25, "Tz0500": 0.5, "Tz0750": 0.75, "Tz0900": 0.9, "Tz0975": 0.975}
SIGMA = 5.670374419e-8


def settled(case: Path, name: str, col: int = 1, offset: float = 0.0) -> dict:
    rows = mc.history(case, name)
    v = np.array([r[col] for r in rows if r[0] > rows[-1][0] - WINDOW]) - offset
    half = len(v) // 2
    return {"mean": float(v.mean()), "half_range": float((v.max() - v.min()) / 2),
            "drift": float(v[half:].mean() - v[:half].mean()), "samples": int(len(v))}


def iec(power: float) -> dict:
    """IEC TR 60890 calculation, values only (case.yaml, iec_tr_60890)."""
    cfg = mc.CFG["iec_tr_60890"]
    w, d, h = mc.W, mc.D, mc.H
    b = cfg["surface_factor_b"]
    a_e = w * d * b["exposed_top"] + 2 * (w + d) * h * b["exposed_side"]
    ae_k = np.array(cfg["k_from_figure_3"])
    k = float(np.interp(a_e, ae_k[:, 0], ae_k[:, 1]))
    x, dd, c = cfg["exponent_x_no_ventilation"], cfg["factor_d_no_partitions"], cfg["c_at_f_2p8_all_sides_free"]
    dt05 = k * dd * power**x
    return {"A_e_m2": a_e, "f": h**1.35 / (w * d), "k": k, "d": dd, "x": x, "c": c, "P_W": power,
            "dt_0p5_K": dt05, "dt_0p75_K": dt05 * (1 + c) / 2, "dt_1p0_K": c * dt05,
            "k_read_uncertainty": 0.01, "dt_0p5_band_K": [(k - 0.01) * dd * power**x, (k + 0.01) * dd * power**x]}


def reduce_case(case: Path) -> dict:
    setup = json.loads((case / "case_setup.json").read_text(encoding="utf-8"))
    man = json.loads((case / "manifest.json").read_text(encoding="utf-8"))
    ta, p = setup["ambient_k"], setup["power"]["total_w"]
    out = {"setup": setup, "manifest": man}
    out["air_rise_K"] = {f"{z:g}": settled(case, n, offset=ta) for n, z in LEVELS.items()}
    out["air_mean_rise_K"] = settled(case, "airMean", offset=ta)
    out["bars_mean_rise_K"] = settled(case, "bars_volAverage", offset=ta)
    out["bars_max_rise_K"] = settled(case, "bars_max", offset=ta)
    t_w = settled(case, "T_walls")["mean"]
    t_r = settled(case, "T_roof")["mean"]
    eps = mc.CFG["enclosure_m"]["emissivity_outside"]

    def loss(t, h, a):
        return a * (h * (t - ta) + eps * SIGMA * (t**4 - ta**4))

    a_w, a_r = 2 * (mc.W + mc.D) * mc.H, mc.W * mc.D
    q_w, q_r = loss(t_w, setup["h_out_wall"], a_w), loss(t_r, setup["h_out_roof"], a_r)
    out["outside"] = {"wall_rise_K": t_w - ta, "roof_rise_K": t_r - ta, "loss_walls_W": q_w, "loss_roof_W": q_r,
                      "h_wall_suggested": mc.h_vertical(t_w), "h_roof_suggested": mc.h_roof(t_r),
                      "h_wall_used": setup["h_out_wall"], "h_roof_used": setup["h_out_roof"],
                      "radiative_part_of_loss": (q_w + q_r - setup["h_out_wall"] * a_w * (t_w - ta)
                                                 - setup["h_out_roof"] * a_r * (t_r - ta)) / (q_w + q_r)}
    out["heat_balance"] = {"power_W": p, "outer_surfaces_W": q_w + q_r, "error_pct": 100 * ((q_w + q_r) / p - 1),
                           "bars_solid_side_W": -settled(case, "q_bars", 3)["mean"],
                           "basis": "outer loss from the patch-mean wall and roof temperatures with the boundary formula "
                                    "h (T - Ta) + eps sigma (T^4 - Ta^4); the T^4 averaging error is below 0.5 %"}
    try:
        qr = {pch: settled(case, f"qr_{pch}")["mean"] for pch in ("walls", "roof", "floor", "air_to_bars")}
        out["radiation"] = {"net_absorbed_W": qr, "bars_radiated_W": -qr["air_to_bars"],
                            "bars_radiated_share": -qr["air_to_bars"] / p, "closure_W": sum(qr.values())}
    except FileNotFoundError:
        out["radiation"] = None
    yp = [r for r in (Path(case).glob("postProcessing/air/yPlus/*/yPlus.dat"))]
    rows = {}
    for f in sorted(yp, key=lambda q: float(q.parent.name)):
        for line in f.read_text(encoding="utf-8").splitlines():
            if line.strip() and not line.startswith("#"):
                t, patch, mn, mx, av = line.split()
                rows[patch] = {"min": float(mn), "max": float(mx), "mean": float(av)}
    out["y_plus"] = rows
    out["iec"] = iec(p)
    for key, z in (("dt_0p5_K", "0.5"), ("dt_1p0_K", "0.975")):
        out.setdefault("against_iec_pct", {})[key] = 100 * (out["air_rise_K"][z]["mean"] / out["iec"][key] - 1)
    out["c_cfd"] = out["air_rise_K"]["0.975"]["mean"] / out["air_rise_K"]["0.5"]["mean"]
    return out


def grid_study(res: dict) -> dict:
    n = [res[g]["manifest"]["cells_total"] for g in GRIDS]
    h = [(1.0 / x) ** (1 / 3) for x in n]
    items = {
        "air rise at 0.5 h (K)": lambda r: r["air_rise_K"]["0.5"],
        "air rise at 0.975 h (K)": lambda r: r["air_rise_K"]["0.975"],
        "air rise at 0.75 h (K)": lambda r: r["air_rise_K"]["0.75"],
        "air mean rise (K)": lambda r: r["air_mean_rise_K"],
        "bar mean rise (K)": lambda r: r["bars_mean_rise_K"],
        "bar max rise (K)": lambda r: r["bars_max_rise_K"],
    }
    out = {"cells": n, "refinement_ratios": [(n[1] / n[0]) ** (1 / 3), (n[2] / n[1]) ** (1 / 3)], "items": {}}
    for name, get in items.items():
        vals = [get(res[g])["mean"] for g in GRIDS]
        u = study.uncertainty(h, vals)
        u_i = 100 * get(res["fine"])["half_range"] / abs(vals[-1])
        u_g = u.get("U_fine_pct")
        u["U_iterative_fine_pct"] = u_i
        u["U_numerical_fine_pct"] = math.hypot(u_g, u_i) if u_g is not None else None
        out["items"][name] = u
    return out


def figure(res: dict, runs: Path, path: Path) -> None:
    import matplotlib

    matplotlib.use("Agg")
    import matplotlib.pyplot as plt

    fig, (a, b) = plt.subplots(1, 2, figsize=(8.0, 3.6), gridspec_kw={"width_ratios": [1, 1.1]})
    for g, style in zip(GRIDS, (":", "--", "-")):
        z = [0.0] + list(LEVELS.values())
        v = [0.0] + [res[g]["air_rise_K"][f"{q:g}"]["mean"] for q in LEVELS.values()]
        a.plot(v[1:], z[1:], style, marker="o", ms=3, label=f"CFD {g}")
    i = res["fine"]["iec"]
    a.plot([i["dt_0p5_K"], i["dt_1p0_K"]], [0.5, 1.0], "k-", lw=2, label="IEC TR 60890 (calc.)")
    a.plot([0, i["dt_0p5_K"]], [0, 0.5], "k:", lw=1)
    a.set_xlabel("Air temperature rise (K)")
    a.set_ylabel("Height / enclosure height")
    a.set_ylim(0, 1)
    a.legend(fontsize=7, loc="lower right")
    a.set_title("(a) Plane-averaged air rise", fontsize=9)
    raw = sorted((runs / "fine/postProcessing").glob("**/cut/*/T_mid.raw"), key=lambda q: float(q.parent.name))
    if raw:
        d = np.loadtxt(raw[-1], comments="#")
        sc = b.tricontourf(d[:, 0], d[:, 2], d[:, 3] - mc.T_AMB, levels=np.linspace(0, 30, 31), cmap="inferno",
                           extend="max")
        fig.colorbar(sc, ax=b, label="Rise (K)")
        b.set_aspect("equal")
        b.set_xlabel("x (m)")
        b.set_ylabel("z (m)")
        b.set_title("(b) Fine grid, plane through the bars", fontsize=9)
    fig.tight_layout()
    fig.savefig(path, dpi=110)


def write_md(out: dict, path: Path) -> None:
    """results.md: the numbers of results.json as tables (written by this script; do not edit)."""
    g = out["grids"]
    f = g["fine"]
    i = f["iec"]
    lines = ["# SW-01 results", "",
             "Written by `reduce.py` from `results.json`; README.md explains the case. Calculation comparison with "
             "IEC TR 60890, not a comparison with measurements. Values are means over the last "
             f"{out['window_iterations']} iterations; ± is half the range over that window.", "",
             "| Quantity | Coarse | Medium | Fine |", "|---|---:|---:|---:|",
             "| Cells | " + " | ".join(f"{g[k]['manifest']['cells_total']:,}".replace(",", " ") for k in GRIDS) + " |"]
    for z in ("0.25", "0.5", "0.75", "0.9", "0.975"):
        lines.append(f"| Air rise at {z} h (K) | " + " | ".join(
            f"{g[k]['air_rise_K'][z]['mean']:.3f} ± {g[k]['air_rise_K'][z]['half_range']:.3f}" for k in GRIDS) + " |")
    for lab, key in (("Mean air rise (K)", "air_mean_rise_K"), ("Bar mean rise (K)", "bars_mean_rise_K"),
                     ("Bar maximum rise (K)", "bars_max_rise_K")):
        lines.append(f"| {lab} | " + " | ".join(f"{g[k][key]['mean']:.3f}" for k in GRIDS) + " |")
    lines += ["| Outer loss (W) | " + " | ".join(f"{g[k]['heat_balance']['outer_surfaces_W']:.2f}" for k in GRIDS) + " |",
              "| Heat balance (%) | " + " | ".join(f"{g[k]['heat_balance']['error_pct']:+.2f}" for k in GRIDS) + " |",
              "| Bar heat radiated (share) | " + " | ".join(f"{g[k]['radiation']['bars_radiated_share']:.3f}"
                                                         for k in GRIDS) + " |",
              "| Radiation closure (W) | " + " | ".join(f"{g[k]['radiation']['closure_W']:+.2f}" for k in GRIDS) + " |",
              "| y+ mean / max, bars | " + " | ".join(
                  f"{g[k]['y_plus']['air_to_bars']['mean']:.1f} / {g[k]['y_plus']['air_to_bars']['max']:.1f}"
                  for k in GRIDS) + " |",
              "| Solver wall time (s), 4 ranks | " + " | ".join(f"{g[k]['manifest']['wall_s']['solver']:.0f}"
                                                              for k in GRIDS) + " |",
              "", "Table 1. Grid study at 145.05 W.", "",
              "| IEC TR 60890 item | Value |", "|---|---:|",
              f"| A_e (m²) | {i['A_e_m2']:.3f} |", f"| k (read from Figure 3) | {i['k']:.3f} ± 0.01 |",
              f"| x; d; c (c assumed) | {i['x']}; {i['d']:.2f}; {i['c']} |",
              f"| Δt_0.5 (K) | {i['dt_0p5_K']:.2f} ({i['dt_0p5_band_K'][0]:.2f} to {i['dt_0p5_band_K'][1]:.2f}) |",
              f"| Δt_1.0 (K) | {i['dt_1p0_K']:.2f} |",
              f"| Fine grid against Δt_0.5; against Δt_1.0 | {f['against_iec_pct']['dt_0p5_K']:+.1f} %; "
              f"{f['against_iec_pct']['dt_1p0_K']:+.1f} % |", "", "Table 2. Calculation and comparison.", "",
              "| Quantity | Behaviour | U grid (%) | U iteration (%) | U numerical (%) |", "|---|---|---:|---:|---:|"]
    for name, u in out["grid_study"]["items"].items():
        ug = "not established" if u.get("U_fine_pct") is None else f"{u['U_fine_pct']:.2f}"
        un = "not established" if u.get("U_numerical_fine_pct") is None else f"{u['U_numerical_fine_pct']:.2f}"
        lines.append(f"| {name} | {u['state']} | {ug} | {u['U_iterative_fine_pct']:.2f} | {un} |")
    lines += ["", "Table 3. Numerical uncertainty, fine grid.", "",
              "| Coarse-grid case | Power (W) | Rise 0.5 h (K) | Rise 0.975 h (K) | Bar mean rise (K) | Against IEC 0.5 h / 1.0 h |",
              "|---|---:|---:|---:|---:|---:|"]
    for key, r in [("base", g["coarse"])] + list(out["sensitivity_coarse"].items()):
        lab = r.get("label", "base")
        lines.append(f"| {lab} | {r['setup']['power']['total_w']:.2f} | {r['air_rise_K']['0.5']['mean']:.2f} | "
                     f"{r['air_rise_K']['0.975']['mean']:.2f} | {r['bars_mean_rise_K']['mean']:.1f} | "
                     f"{r['against_iec_pct']['dt_0p5_K']:+.1f} % / {r['against_iec_pct']['dt_1p0_K']:+.1f} % |")
    lines += ["", "Table 4. Sensitivity, coarse grid.", "", "Checks on the fine grid: "
              + "; ".join(f"{k} = {v if not isinstance(v, float) else round(v, 2)}"
                          for k, v in out["checks_on_fine_grid"].items()) + ".", ""]
    path.write_text("\n".join(lines), encoding="utf-8")


def main(runs: str, outdir: str) -> None:
    runs, outdir = Path(runs), Path(outdir)
    res = {g: reduce_case(runs / g) for g in GRIDS if (runs / g / "manifest.json").exists()}
    out = {"case": "SW-01", "comparison": "calculation comparison with IEC TR 60890; not validation",
           "window_iterations": WINDOW, "grids": res}
    if len(res) == 3:
        out["grid_study"] = grid_study(res)
        crit, fine = mc.CFG["pass"], res["fine"]
        u_mid = out["grid_study"]["items"]["air rise at 0.5 h (K)"]["U_numerical_fine_pct"]
        out["checks_on_fine_grid"] = {
            "mid_height_rise_against_iec_pct": fine["against_iec_pct"]["dt_0p5_K"],
            "mid_height_rise_within_limit": abs(fine["against_iec_pct"]["dt_0p5_K"])
            <= crit["mid_height_rise_within_pct_of_iec"],
            "numerical_uncertainty_mid_height_pct": u_mid,
            "numerical_uncertainty_within_limit": u_mid <= crit["grid_uncertainty_mid_height_rise_pct"],
            "heat_balance_pct_all_grids": [res[g]["heat_balance"]["error_pct"] for g in GRIDS],
            "heat_balance_within_limit": all(abs(res[g]["heat_balance"]["error_pct"]) <= crit["heat_balance_pct"]
                                             for g in GRIDS)}
    out["sensitivity_coarse"] = {}
    for key, label in SENSITIVITY.items():
        if (runs / key / "manifest.json").exists():
            r = reduce_case(runs / key)
            r["label"] = label
            out["sensitivity_coarse"][key] = r
    (outdir / "results.json").write_text(json.dumps(out, indent=1) + "\n", encoding="utf-8")
    if len(res) == 3:
        figure(res, runs, outdir / "profiles.png")
        write_md(out, outdir / "results.md")
    print(json.dumps({g: {k: round(res[g]["air_rise_K"][k]["mean"], 3) for k in res[g]["air_rise_K"]}
                      for g in res}, indent=1))


if __name__ == "__main__":
    main(*sys.argv[1:3])
