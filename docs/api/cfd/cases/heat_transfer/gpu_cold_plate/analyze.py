"""Post-process the GPU cold plate run against the thermal resistance hand calculation.

usage: python analyze.py <run_dir> <out_dir>
"""

from __future__ import annotations

import json
import sys
from pathlib import Path

import numpy as np

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parent / "common"))

from foamread import SEQ_CMAP, SERIES, TEXT2, latest_time, read_dat, read_internal  # noqa: E402


def last(pp: Path, name: str, col: int = 1) -> float:
    return float(read_dat(next(pp.rglob(f"{name}/*/*.dat")))[-1, col])


def main() -> None:
    run, out = Path(sys.argv[1]), Path(sys.argv[2])
    out.mkdir(parents=True, exist_ok=True)
    setup = json.loads((run / "case_setup.json").read_text())
    hc = setup["hand_calc"]
    q = hc["inputs"]["power_w"]
    tin = hc["inputs"]["t_in_c"]
    tdir = latest_time(run, "die")
    pp = run / "postProcessing"
    Td = read_internal(tdir / "die" / "T") - 273.15
    Cd = read_internal(tdir / "die" / "C")
    zmin = Cd[:, 2].min()
    bottom = np.abs(Cd[:, 2] - zmin) < 1e-6
    p_in, p_out = last(pp, "pIn"), last(pp, "pOut")
    t_out = last(pp, "tOut") - 273.15
    t_bot = last(pp, "dieBottom") - 273.15
    t_top = last(pp, "dieTop") - 273.15
    t_jmax = float(Td.max())
    hs = hc["summary"]
    cfd = {"t_junction_max_c": t_jmax, "t_junction_avg_c": t_bot, "t_case_avg_c": t_top,
           "t_out_c": t_out, "dp_pa": p_in - p_out,
           "r_ja_k_w": (t_bot - tin) / q, "r_ca_k_w": (t_top - tin) / q,
           "r_jmax_a_k_w": (t_jmax - tin) / q}
    rows = {}
    for k in ("t_junction_max_c", "t_junction_avg_c", "t_case_avg_c", "t_out_c", "dp_pa", "r_ja_k_w", "r_ca_k_w"):
        h = hs[k]
        c = cfd[k]
        if k.startswith("t_"):  # compare temperature rises above the inlet
            diff = ((c - tin) - (h - tin)) / (h - tin) * 100
        else:
            diff = (c - h) / h * 100
        rows[k] = {"cfd": c, "hand": h, "diff_pct": diff}
    hist = read_dat(next(pp.rglob("dieBottom/*/*.dat")))
    tail = hist[hist[:, 0] >= hist[-1, 0] * 0.9, 1]
    res = {"openfoam_time_dir": tdir.name, "comparison": rows, "cfd": cfd,
           "die_bottom_avg_drift_last10pct_K": float(tail.max() - tail.min()),
           "energy_check_W": None, "hand_calc": hc}
    # energy check: half model, m cp (Tout - Tin) * 2
    from math import isfinite
    w = hc["inputs"]["water"]
    m_full = hc["inputs"]["flow_lpm"] / 60000.0 * w["rho"]
    e = m_full * w["cp"] * (t_out - tin)
    res["energy_check_W"] = e if isfinite(e) else None
    (out / "results.json").write_text(json.dumps(res, indent=2) + "\n")

    import matplotlib
    matplotlib.use("Agg")
    import matplotlib.pyplot as plt

    fig, axes = plt.subplots(1, 2, figsize=(12, 4.4), constrained_layout=True)
    ax = axes[0]
    xb, yb, tb = Cd[bottom, 0] * 1e3, Cd[bottom, 1] * 1e3, Td[bottom]
    # mirror the half model about the symmetry plane for display
    X = np.concatenate([xb, xb])
    Y = np.concatenate([yb, -yb])
    Tt = np.concatenate([tb, tb])
    cf = ax.tricontourf(X, Y, Tt, levels=16, cmap=SEQ_CMAP)
    ax.set_aspect("equal")
    ax.set_xlabel("x along coolant flow (mm)")
    ax.set_ylabel("y (mm)")
    ax.set_title(f"Die active-face temperature (C), {q:g} W, {hc['inputs']['flow_lpm']:g} L/min", fontsize=10)
    fig.colorbar(cf, ax=ax, shrink=0.85, label="C")
    ax = axes[1]
    names = ["t_junction_max_c", "t_junction_avg_c", "t_case_avg_c", "t_out_c"]
    labels = ["Junction max", "Junction mean", "Case (die top) mean", "Water outlet"]
    yy = np.arange(len(names))
    ax.barh(yy + 0.2, [rows[n]["hand"] - tin for n in names], height=0.36, color=SERIES[0], label="Hand calculation")
    ax.barh(yy - 0.2, [rows[n]["cfd"] - tin for n in names], height=0.36, color=SERIES[1], label="CFD")
    ax.set_yticks(yy, labels)
    ax.invert_yaxis()
    ax.set_xlabel(f"Rise above {tin:g} C water inlet (K)")
    ax.legend(frameon=False, fontsize=8)
    ax.grid(axis="x", alpha=0.3)
    for n, y in zip(names, yy):
        ax.text(rows[n]["cfd"] - tin, y - 0.2, f" {rows[n]['cfd'] - tin:.1f}", va="center", fontsize=8, color=TEXT2)
        ax.text(rows[n]["hand"] - tin, y + 0.2, f" {rows[n]['hand'] - tin:.1f}", va="center", fontsize=8,
                color=TEXT2)
    fig.savefig(out / "gpu_cold_plate.png", dpi=110)
    plt.close(fig)
    print(json.dumps({"comparison": rows, "drift": res["die_bottom_avg_drift_last10pct_K"],
                      "energy_W": res["energy_check_W"]}, indent=1))


if __name__ == "__main__":
    main()
