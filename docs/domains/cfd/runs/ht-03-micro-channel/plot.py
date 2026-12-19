"""Figures for HT-03: python plot.py <runs folder> <output folder>"""

import json
import sys
from pathlib import Path

import numpy as np

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
sys.path.insert(0, str(HERE.parents[0] / "common"))
import make_case as mc  # noqa: E402
import style as st  # noqa: E402

plt = st.plt


def main(runs, out):
    runs, out = Path(runs), Path(out)
    rows = json.loads((out / "results.json").read_text(encoding="utf-8"))["runs"]
    best = {}
    for r in rows:                                       # rows are ordered coarse to fine
        best[r["Re"]] = r
    fig, axes = plt.subplots(1, 2, figsize=(10, 4.2))
    ax = axes[0]
    for (re, r), c in zip(sorted(best.items()), (st.BLUE, st.ORANGE, st.AQUA)):
        f = sorted((runs / f"re{re}_{r['grid']}/postProcessing").glob("lineCopper/copper/*/tcPlane_T.xy"))[-1]
        a = np.loadtxt(f)
        ax.plot(a[:, 0] * 1e3, a[:, 1] - mc.FLOWS[re] - 273.15, color=c, label=f"Re {re}, computed")
        ax.plot(np.array(mc.X_TH) * 1e3, r["rise_measured_K"], linestyle="none", marker="o", markersize=7,
                markerfacecolor=c, markeredgecolor="white", label=f"Re {re}, measured")
        ax.plot(np.array(mc.X_TH) * 1e3, r["rise_paper_model_K"], linestyle="none", marker="x", markersize=6, color=st.INK,
                label="paper's own prediction" if re == min(best) else None)
    ax.set(title="Copper temperature rise at thermocouple depth", xlabel="Distance from inlet (mm)",
           ylabel="Rise above water inlet (K)", ylim=(0, 90))
    ax.legend(ncol=2, fontsize=8)
    ax = axes[1]
    x, w = np.arange(len(best)), 0.36
    ch = np.array([best[k]["dp_channel_Pa"] for k in sorted(best)]) / 1e5
    pl = np.array([best[k]["dp_plenum_Pa"] for k in sorted(best)]) / 1e5
    ms = np.array([best[k]["dp_measured_bar"] for k in sorted(best)])
    ax.bar(x - w / 2, ch, w * 0.94, color=st.BLUE, label="computed, channel")
    ax.bar(x - w / 2, pl, w * 0.94, bottom=ch + 0.004, color=st.ORANGE, label="inlet and outlet losses (formula)")
    ax.bar(x + w / 2, ms, w * 0.94, color=st.MUTED, label="measured, plenum to plenum")
    for i in x:
        ax.text(i - w / 2, ch[i] + pl[i] + 0.012, f"{ch[i] + pl[i]:.3f}", ha="center")
        ax.text(i + w / 2, ms[i] + 0.012, f"{ms[i]:.3f}", ha="center")
    ax.set_xticks(x, [f"Re {k}" for k in sorted(best)])
    ax.set(title="Pressure drop", ylabel="Pressure drop (bar)", ylim=(0, 1.15 * max(ch + pl)))
    ax.legend()
    ax.grid(axis="x", visible=False)
    st.save(fig, out / "comparison.png")


if __name__ == "__main__":
    main(*sys.argv[1:3])
