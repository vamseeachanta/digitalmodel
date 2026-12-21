"""Figures for HT-04: python plot.py <runs folder> <output folder>"""

import json
import sys
from pathlib import Path

import matplotlib.tri as tri
import numpy as np

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
sys.path.insert(0, str(HERE.parents[0] / "common"))
import make_case as mc  # noqa: E402
import style as st  # noqa: E402

plt = st.plt


def main(runs, out):
    runs, out = Path(runs), Path(out)
    rows = [r for r in json.loads((out / "results.json").read_text(encoding="utf-8"))["runs"] if r["run"] == f"v{r['speed']}_{r['grid']}"]
    fig, axes = plt.subplots(1, 2, figsize=(10, 4.2))
    ax = axes[0]
    v = [p[0] / (mc.DUCT_B * mc.DUCT_H) for p in mc.POINTS.values()]
    ax.plot(v, [p[3] for p in mc.POINTS.values()], label="measured", **st.REF)
    for g, c in st.GRID_COLOURS.items():
        s = sorted((r["u_in"], r["R_ja"]) for r in rows if r["grid"] == g)
        if s:
            ax.plot(*zip(*s), color=c, marker="s", markersize=6, markeredgecolor="white", label=f"computed, {g} grid")
    ax.set(title="Junction-to-air thermal resistance", xlabel="Air speed in the duct (m/s)", ylabel="R (K/W)", ylim=(0.8, 1.45))
    ax.legend()
    ax = axes[1]
    top = "fine" if sum(r["grid"] == "fine" for r in rows) == 3 else "medium"
    med = sorted((r for r in rows if r["grid"] == top), key=lambda r: r["u_in"]) or rows
    x, w = np.arange(len(med)), 0.36
    for off, keys, hatch in ((-w / 2, ("R_jc", "R_base", "R_fins"), None), (w / 2, ("R_jc", "R_base_paper", "R_fins_paper"), "//")):
        b = np.zeros(len(med))
        for k, c, lab in zip(keys, (st.MUTED, st.ORANGE, st.BLUE), ("junction to case (data sheet)", "base and spreading", "fins to air")):
            h = np.array([r[k] for r in med])
            ax.bar(x + off, h - 0.006, w * 0.94, bottom=b, color=c, label=lab if hatch is None else None,
                   alpha=1 if hatch is None else 0.55)
            for i in x:
                ax.text(i + off, b[i] + h[i] / 2, f"{h[i]:.2f}", ha="center", va="center", color="white" if hatch is None else st.INK)
            b += h
    ax.set_xticks(x, [f"{r['speed']} m/s" for r in med])
    ax.set(title="Parts: this work (solid) and the paper's model (pale)", ylabel="R (K/W)", ylim=(0, 1.65))
    ax.legend(loc="upper right", fontsize=8)
    ax.grid(axis="x", visible=False)
    st.save(fig, out / "resistance.png")

    case = runs / next((f"v8.8_{g}" for g in ("fine", "medium", "coarse") if any(r["run"] == f"v8.8_{g}" for r in rows)))
    fig, axes = plt.subplots(1, 2, figsize=(10, 3.9), gridspec_kw={"width_ratios": (1, 1.6)})
    t = np.vstack([np.loadtxt(sorted((case / "postProcessing").glob(p))[-1]) for p in
                   ("airCuts/**/T_cross.raw", "sinkCuts/**/T_cross.raw")])
    m = (t[:, 1] < 0.028) & (t[:, 2] < 0.032)
    ax = axes[0]
    tr = tri.Triangulation(t[m, 1] * 1e3, t[m, 2] * 1e3)
    tr.set_mask((tr.x[tr.triangles].mean(1) > mc.W / 2 * 1e3) & (tr.y[tr.triangles].mean(1) < 0))
    im = ax.tricontourf(tr, t[m, 3] - mc.POINTS["8.8"][2] - 273.15, levels=14, cmap="Blues")
    ax.set(aspect="equal", title="Temperature rise (K), mid-length", xlabel="y (mm)", ylabel="z (mm)")
    ax.grid(False)
    fig.colorbar(im, ax=ax)
    u = np.loadtxt(sorted((case / "postProcessing").glob("airCuts/**/U_half.raw"))[-1])
    ax = axes[1]
    xs, ix = np.unique(np.round(u[:, 0], 8), return_inverse=True)
    ys, iy = np.unique(np.round(u[:, 1], 8), return_inverse=True)
    grid = np.full((len(ys), len(xs)), np.nan)           # fins stay blank
    grid[iy, ix] = u[:, 3]
    im = ax.pcolormesh(xs * 1e3, ys * 1e3, grid, cmap="Blues", shading="nearest", rasterized=True)
    ax.set(title="Streamwise air speed (m/s) at half fin height (fins blank)", xlabel="x (mm)", ylabel="y (mm)", xlim=(-30, 130), ylim=(0, 28))
    ax.grid(False)
    fig.colorbar(im, ax=ax)
    st.save(fig, out / "fields.png")


if __name__ == "__main__":
    main(*sys.argv[1:3])
