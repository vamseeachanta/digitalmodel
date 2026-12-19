"""Figures for HT-02: python plot.py <runs folder> <published data folder> <output folder>"""

import json
import sys
from pathlib import Path

import numpy as np

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parents[0] / "common"))
import style as st  # noqa: E402

plt = st.plt


def main(runs, published, out):
    runs, published, out = Path(runs), Path(published), Path(out)
    rows = {r["run"]: r for r in json.loads((out / "results.json").read_text(encoding="utf-8"))["runs"]}
    fig, axes = plt.subplots(1, 2, figsize=(10, 4.2), sharex=True)
    for ax, mode, tag, title in ((axes[0], "free", "Free", "Free convection (reference: Saitoh, computed)"),
                                 (axes[1], "forced", "Forced", "Forced convection, time average (reference: measured)")):
        for g, c in st.GRID_COLOURS.items():
            if f"{mode}_{g}" in rows:
                a = np.loadtxt(out / f"nu_{mode}_{g}.csv", delimiter=",", skiprows=1)
                ax.plot(a[:, 0], a[:, 1], color=c, label=f"this work, {g} grid")
        if f"{mode}_published" in rows:
            a = np.loadtxt(out / f"nu_{mode}_published.csv", delimiter=",", skiprows=1)
            ax.plot(a[:, 0], a[:, 1], color=st.MUTED, linestyle="--", label="published mesh, first-order scheme")
        d = np.loadtxt(published / f"{tag}ConvectionCHT/{tag}ConvectionCHT/results/NuExp{tag}.dat")
        ax.plot(d[:, 0], d[:, 1], label="reference", **st.REF)
        ax.set(title=title, xlabel="Angle from the bottom of the pipe (deg)", xlim=(0, 180), ylim=(0, 12))
        ax.set_xticks(range(0, 181, 30))
    axes[0].set_ylabel("Local Nusselt number")
    axes[0].legend(loc="lower left")
    st.save(fig, out / "nusselt.png")

    fig, axes = plt.subplots(1, 2, figsize=(8, 4.6))
    for ax, mode, tmax in ((axes[0], "free", 315), (axes[1], "forced", 330)):
        for g in ("fine", "medium", "coarse"):
            hits = sorted((runs / f"{mode}_{g}/postProcessing").glob("plane/*/T_mid.raw"))
            if hits and f"{mode}_{g}" in rows:
                break
        t = np.loadtxt(hits[-1])
        m = (abs(t[:, 1]) < 0.2) & (t[:, 2] > -0.12) & (t[:, 2] < 0.5)
        import matplotlib.tri as tri
        tr = tri.Triangulation(t[m, 1] * 1e3, t[m, 2] * 1e3)
        mid = np.hypot(tr.x[tr.triangles].mean(1), tr.y[tr.triangles].mean(1))
        tr.set_mask(mid < 22.1)
        im = ax.tricontourf(tr, t[m, 3] - 300, levels=np.linspace(0, tmax - 300, 13), cmap="Blues", extend="both")
        ax.add_patch(plt.Circle((0, 0), 22.1, color=st.INK))
        ax.set(aspect="equal", title=f"{mode.capitalize()}, {g} grid, final instant", xlabel="y (mm)", ylabel="z (mm)",
               xlim=(-150, 150), ylim=(-100, 450))
        ax.grid(False)
        fig.colorbar(im, ax=ax, label="Air temperature rise (K)", shrink=0.8)
    st.save(fig, out / "temperature.png")


if __name__ == "__main__":
    main(*sys.argv[1:4])
