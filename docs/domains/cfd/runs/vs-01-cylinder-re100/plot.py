"""Figures for VS-01: python plot.py <runs folder> <results folder>

Reads ``results.json`` and ``history_*.csv`` from the results folder; the
vorticity figure reads the final fields of the fine run from the runs folder.
"""

from __future__ import annotations

import json
import sys
from pathlib import Path

import numpy as np

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parent / "common"))
sys.path.insert(0, str(HERE))
import ofcase as of  # noqa: E402
import style as st  # noqa: E402
from reduce import REFERENCES  # noqa: E402

plt = st.plt
GRIDS = ("coarse", "medium", "fine")


def history(out, res):
    fig, axes = plt.subplots(2, 2, figsize=(10, 5.6), gridspec_kw={"width_ratios": [2.2, 1]})
    for g in GRIDS:
        if g not in res["runs"]:
            continue
        a = np.loadtxt(out / f"history_{g}.csv", delimiter=",", skiprows=1)
        r = res["runs"][g]
        lab = f"{g}, {r['cells']:,} cells"
        for row, col in ((0, 2), (1, 1)):
            axes[row, 0].plot(a[:, 0], a[:, col], color=st.GRID_COLOURS[g], lw=1.0, label=lab)
            t1 = r["window"][1]
            m = (a[:, 0] >= t1 - 3 / r["St"]) & (a[:, 0] <= t1)
            axes[row, 1].plot(a[m, 0] - (t1 - 3 / r["St"]), a[m, col], color=st.GRID_COLOURS[g], label=lab)
    w = res["runs"]["fine"]["window"] if "fine" in res["runs"] else None
    for ax in axes[:, 0]:
        if w:
            ax.axvspan(*w, color=st.GRID, alpha=0.6, lw=0)
        ax.set_xlim(0, None)
    axes[0, 0].set(title="Lift coefficient (shaded: fine-grid averaging window)", ylabel="Cl", ylim=(-0.45, 0.45))
    axes[1, 0].set(title="Drag coefficient", ylabel="Cd", xlabel="Time, D/U", ylim=(1.15, 1.75))
    axes[0, 1].set(title="Last three cycles", ylabel="Cl")
    axes[1, 1].set(title="Last three cycles", ylabel="Cd", xlabel="Time in the last three cycles, D/U")
    if axes[0, 0].get_legend_handles_labels()[0]:
        axes[1, 0].legend(*axes[0, 0].get_legend_handles_labels(), loc="lower right", fontsize=8)
    st.save(fig, out / "history.png")


def convergence(out, res):
    fig, axes = plt.subplots(1, 3, figsize=(10.5, 3.6))
    keys = (("Cd_mean", "Mean drag coefficient"), ("Cl_rms", "RMS lift coefficient"), ("St", "Strouhal number"))
    for ax, (k, title) in zip(axes, keys):
        h = [1 / {"coarse": 1.0, "medium": 1.5, "fine": 2.25}[g] for g in GRIDS if g in res["runs"]]
        v = [res["runs"][g][k] for g in GRIDS if g in res["runs"]]
        ax.plot(h, v, color=st.BLUE, marker="o", label="this work, H = 40 D")
        u = res.get("grid_uncertainty", {}).get(k)
        if u and u.get("U_fine_pct") is not None:
            e = u["fine"] * u["U_fine_pct"] / 100
            ax.errorbar([h[-1]], [u["fine"]], yerr=[e], color=st.BLUE, capsize=4, lw=1.2)
        if u and u.get("extrapolated") is not None:
            ax.plot([0], [u["extrapolated"]], marker="s", color=st.BLUE, markerfacecolor="white", linestyle="none",
                    label="extrapolated")
        if "medium_wide" in res["runs"]:
            ax.plot([1 / 1.5], [res["runs"]["medium_wide"][k]], marker="D", color=st.ORANGE, linestyle="none",
                    label="medium grid, H = 80 D")
        for ref in REFERENCES:
            if k in ref["values"] and ref.get("plot"):
                ax.axhline(ref["values"][k], color=st.MUTED, lw=1, ls=ref["plot"], label=ref["short"])
        ax.set(title=title, xlabel="Grid size h (coarse = 1)", xlim=(-0.05, 1.08))
        if k == "St":
            ax.set_ylim(0.1615, 0.1670)
    for ax, loc in zip(axes, ("center left", "center left", "lower left")):
        ax.legend(fontsize=7, loc=loc)
    st.save(fig, out / "convergence.png")


def vorticity(runs, out, run="fine"):
    case = Path(runs) / run
    last = max((d for d in case.iterdir() if d.is_dir() and of._isnum(d.name) and float(d.name) > 0),
               key=lambda d: float(d.name), default=None)
    if last is None or not (last / "vorticity").exists():
        print("no final vorticity field; figure skipped")
        return
    c, w = of._internal(last / "C"), of._internal(last / "vorticity")[:, 2]
    m = (c[:, 0] > -3) & (c[:, 0] < 25) & (np.abs(c[:, 1]) < 5)
    fig, ax = plt.subplots(figsize=(10, 3.2))
    lev = np.linspace(-2, 2, 41)
    cs = ax.tricontourf(c[m, 0], c[m, 1], w[m], levels=lev, cmap="RdBu_r", extend="both")
    ax.add_patch(plt.Circle((0, 0), 0.5, color=st.INK))
    ax.set(aspect="equal", xlim=(-3, 25), ylim=(-4, 4), xlabel="x / D", ylabel="y / D",
           title=f"Vorticity at t = {float(last.name):g} D/U, {run} grid (colour scale saturates at ±2 U/D)")
    ax.grid(False)
    fig.colorbar(cs, ax=ax, ticks=[-2, -1, 0, 1, 2], fraction=0.02, pad=0.01, aspect=15)
    fig.subplots_adjust(left=0.06, right=0.97, bottom=0.17, top=0.9)
    fig.savefig(out / "vorticity.png", metadata={"Software": None})
    plt.close(fig)


def main(runs, out):
    out = Path(out)
    res = json.loads((out / "results.json").read_text(encoding="utf-8"))
    history(out, res)
    convergence(out, res)
    vorticity(runs, out)


if __name__ == "__main__":
    main(*sys.argv[1:3])
