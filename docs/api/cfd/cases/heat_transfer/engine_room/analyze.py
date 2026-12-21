"""Post-process the engine room run: temperatures against ISO 8861, energy balance, plots.

usage: python analyze.py <run_dir> <out_dir>
Writes results.json, slice CSVs (downsampled) and PNG plots to out_dir.
"""

from __future__ import annotations

import json
import sys
from pathlib import Path

import numpy as np

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parent / "common"))

from foamread import SEQ_CMAP, SERIES, TEXT2, latest_time, read_dat, read_internal  # noqa: E402


def outflow_balance(run: Path, t_amb: float, cp: float = 1007.0) -> dict:
    pp = run / "postProcessing"
    flows = {n: read_dat(next((pp / f"flow_{n}").rglob("*.dat")))[-1, 1]
             for n in ("supply", "exhaust", "meIntake", "gs1Intake", "gs2Intake")}
    t_exh = read_dat(next((pp / "outflows").rglob("*.dat")))[-1, 1]
    t_out = {"exhaust": t_exh}
    for n in ("meIntake", "gs1Intake", "gs2Intake"):
        d = pp / f"T_{n}"
        if d.is_dir():
            t_out[n] = read_dat(next(d.rglob("*.dat")))[-1, 1]
    heat_out = sum(flows[n] * cp * (t_out[n] - t_amb) for n in t_out) if len(t_out) == 4 else None
    return {"mass_flow_kg_s": flows, "outflow_T_flux_weighted_K": t_out,
            "exhaust_rise_K": t_exh - t_amb, "heat_leaving_by_outflows_W": heat_out}


def main() -> None:
    run, out = Path(sys.argv[1]), Path(sys.argv[2])
    out.mkdir(parents=True, exist_ok=True)
    setup = json.loads((run / "case_setup.json").read_text())
    t_amb = setup["T_ambient_K"]
    hc = setup["hand_calc"]
    tdir = latest_time(run)
    T = read_internal(tdir / "T")
    C = read_internal(tdir / "C")
    U = read_internal(tdir / "U")
    dT = T - t_amb
    z = C[:, 2]
    above = dT > hc["rise_design_k"]
    imax = int(np.argmax(dT))
    # occupied lower level (tank top to 2 m) and upper level (7.5 to 9.5 m platform zone)
    low = z < 2.0
    upper = (z > 7.5) & (z < 9.5)
    hist = read_dat(next((run / "postProcessing" / "volT").rglob("*.dat")))
    last = hist[hist[:, 0] >= hist[-1, 0] * 0.8, 1]

    # energy balance from flux-weighted outflow temperatures: sum over outflow boundaries
    bal = outflow_balance(run, t_amb)
    # intakes: flux-weighted T approximated by cell temperatures adjacent to the intake patches
    heat_w = sum(setup["heat_w"].values())
    m_total = setup["supply_kg_s"]
    mixed_hand = heat_w / (m_total * 1007.0)

    res = {
        "openfoam_time_dir": tdir.name,
        "cells": int(len(T)),
        "ambient_C": t_amb - 273.15,
        "volume_mean_rise_K": float(dT.mean()),
        "volume_mean_rise_last20pct_drift_K": float(last.max() - last.min()),
        "max_rise_K": float(dT[imax]),
        "max_rise_location_m": [float(v) for v in C[imax]],
        "lower_level_mean_rise_K": float(dT[low].mean()),
        "lower_level_max_rise_K": float(dT[low].max()),
        "upper_level_mean_rise_K": float(dT[upper].mean()),
        "upper_level_max_rise_K": float(dT[upper].max()),
        "volume_fraction_above_12p5K": float(above.mean()),
        "p95_rise_K": float(np.percentile(dT, 95)),
        "mean_speed_m_s": float(np.linalg.norm(U, axis=1).mean()),
        "exhaust": bal,
        "hand": {
            "heat_kw": hc["heat_kw"], "q_total_m3s": hc["q_total_m3s"], "q_heat_m3s": hc["q_heat_m3s"],
            "q_combustion_m3s": hc["q_combustion_m3s"], "design_rise_K": hc["rise_design_k"],
            "mixed_rise_room_air_combustion_K": mixed_hand,
            "rise_if_combustion_air_ducted_K": hc["rise_exhaust_ducted_combustion_k"],
        },
    }
    # hot spot clusters: cells above design rise, grouped by nearest heat source
    src_boxes = setup["boxes"]
    spots = {}
    for name, (lo, hi) in src_boxes.items():
        lo, hi = np.array(lo), np.array(hi)
        near = np.all((C > lo - 1.0) & (C < hi + 1.0), axis=1)
        spots[name] = {"cells_above_design": int((above & near).sum()),
                       "max_rise_within_1m_K": float(dT[near].max()) if near.any() else None}
    res["hot_spots_by_source"] = spots
    res["hot_cells_not_near_sources"] = int(above.sum() - sum(s["cells_above_design"] for s in spots.values()))
    (out / "results.json").write_text(json.dumps(res, indent=2) + "\n")

    import matplotlib
    matplotlib.use("Agg")
    import matplotlib.pyplot as plt

    cell = setup["cell_m"]
    vmax = max(15.0, float(np.percentile(dT, 99.5)))
    fig, axes = plt.subplots(1, 3, figsize=(16, 5.2), constrained_layout=True)
    planes = [("y", 0.15, "x", "z", "Section through the main engine (y = 0.15 m)"),
              ("z", 1.35, "x", "y", "Lower level, 1.35 m above tank top"),
              ("z", 8.25, "x", "y", "Upper level, 8.25 m above tank top")]
    idx = {"x": 0, "y": 1, "z": 2}
    for ax, (ax_n, val, h, v, title) in zip(axes, planes):
        sel = np.abs(C[:, idx[ax_n]] - val) < cell / 2
        pts = C[sel]
        im = ax.tricontourf(pts[:, idx[h]], pts[:, idx[v]], dT[sel], levels=np.linspace(0, vmax, 16),
                            cmap=SEQ_CMAP, extend="max")
        cs = ax.tricontour(pts[:, idx[h]], pts[:, idx[v]], dT[sel], levels=[hc["rise_design_k"]],
                           colors=TEXT2, linewidths=1.0)
        ax.clabel(cs, fmt="12.5 K", fontsize=8)
        for name, (lo, hi) in src_boxes.items():
            a0, a1 = lo[idx[h]], hi[idx[h]]
            b0, b1 = lo[idx[v]], hi[idx[v]]
            inside = lo[idx[ax_n]] <= val <= hi[idx[ax_n]]
            if inside:
                ax.add_patch(plt.Rectangle((a0, b0), a1 - a0, b1 - b0, fc="#d9d9d9", ec=TEXT2, lw=0.8, zorder=3))
        ax.set_aspect("equal")
        ax.set_title(title, fontsize=10)
        ax.set_xlabel(f"{h} (m)")
        ax.set_ylabel(f"{v} (m)")
        sl = np.column_stack([pts[:, idx[h]], pts[:, idx[v]], dT[sel]])
        np.savetxt(out / f"slice_{ax_n}{val:g}.csv", sl, delimiter=",", fmt="%.3f",
                   header=f"{h}_m,{v}_m,rise_K", comments="")
    fig.colorbar(im, ax=axes, shrink=0.8, label="Air temperature rise above 35 C ambient (K)")
    fig.savefig(out / "engine_room_temperature.png", dpi=110)
    plt.close(fig)

    fig, ax = plt.subplots(figsize=(6, 3.6), constrained_layout=True)
    ax.plot(hist[:, 0], hist[:, 1] - t_amb, color=SERIES[0], lw=2)
    ax.axhline(hc["rise_design_k"], color=TEXT2, lw=1, ls="--")
    ax.text(hist[-1, 0], hc["rise_design_k"], "ISO 8861 design rise 12.5 K", ha="right", va="bottom",
            fontsize=8, color=TEXT2)
    ax.set_xlabel("SIMPLE iteration")
    ax.set_ylabel("Volume-mean rise (K)")
    ax.grid(alpha=0.3)
    fig.savefig(out / "engine_room_convergence.png", dpi=110)
    plt.close(fig)
    print(json.dumps(res, indent=1))


if __name__ == "__main__":
    main()
