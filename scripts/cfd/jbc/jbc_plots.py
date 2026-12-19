"""Static figures for the JBC report (light mode, PNG).

Series colours follow the fixed categorical order: CFD fine/medium/coarse in
slots 1-3 (blue, orange, aqua), EFD in text ink with open markers so it reads
as the reference, not a fourth series.
"""
from __future__ import annotations

from pathlib import Path

import matplotlib

matplotlib.use("Agg")
import matplotlib.pyplot as plt  # noqa: E402
import numpy as np  # noqa: E402

from digitalmodel.solvers.openfoam import jbc_reference as jr  # noqa: E402

SERIES = {"fine": "#257de0", "medium": "#f47230", "coarse": "#00b894", "double_body": "#6a4ce2"}
INK, INK2, GRID = "#191919", "#666666", "#e6e6e6"
#: Figure window around the propeller disk (y/Lpp half-width, z/Lpp range).
WIN_Y, WIN_Z = 0.027, (-0.057, -0.024)


def _style(ax):
    ax.grid(True, color=GRID, lw=0.6)
    ax.set_axisbelow(True)
    for s in ("top", "right"):
        ax.spines[s].set_visible(False)
    for s in ("left", "bottom"):
        ax.spines[s].set_color(INK2)
    ax.tick_params(colors=INK2, labelsize=8)


def histories(out: Path, record: dict, hist: dict) -> None:
    fig, axes = plt.subplots(1, 2, figsize=(10, 3.6))
    ax = axes[0]
    for g in ("coarse", "medium", "fine"):
        if g in hist:
            h = hist[g]
            ax.plot(np.arange(1, len(h) + 1), 1e3 * h[:, 0], color=SERIES[g], lw=1.2, label=f"CFD {g}")
    ax.axhline(1e3 * jr.CASE_1_1A["ct"], color=INK, lw=1.0, ls="--")
    ax.text(0.99, 1e3 * jr.CASE_1_1A["ct"], "EFD 4.289", ha="right", va="bottom", fontsize=8, color=INK,
            transform=ax.get_yaxis_transform())
    ax.set_ylim(3.0, 5.5)
    ax.set_xlabel("LTS iteration", fontsize=9, color=INK)
    ax.set_ylabel("CT x 10^3", fontsize=9, color=INK)
    ax.set_title("Case 1.1a total resistance, free surface", fontsize=10, color=INK, loc="left")
    ax.legend(frameon=False, fontsize=8)
    _style(ax)
    ax = axes[1]
    if "double_body" in hist:
        h = hist["double_body"]
        cf0 = jr.ittc57_cf(jr.CONDITION["reynolds"])
        ax.plot(np.arange(1, len(h) + 1), h[:, 0] / cf0, color=SERIES["double_body"], lw=1.2)
        ax.axhline(jr.FORM_FACTOR_EFD, color=INK, lw=1.0, ls="--")
        ax.text(0.99, jr.FORM_FACTOR_EFD, "EFD 1.314", ha="right", va="bottom", fontsize=8, color=INK,
                transform=ax.get_yaxis_transform())
        ax.set_ylim(1.0, 1.6)
    ax.set_xlabel("SIMPLE iteration", fontsize=9, color=INK)
    ax.set_ylabel("1 + k = CT,db / CF0", fontsize=9, color=INK)
    ax.set_title("Double body form factor", fontsize=10, color=INK, loc="left")
    _style(ax)
    fig.tight_layout()
    fig.savefig(out / "jbc_force_histories.png", dpi=150)
    plt.close(fig)


def grid_study(out: Path, record: dict) -> None:
    grids = record.get("grids", {})
    if len(grids) < 2:
        return
    fig, ax = plt.subplots(figsize=(5.2, 3.6))
    order = [g for g in ("fine", "medium", "coarse") if g in grids]
    h = np.array([grids[g]["h_celik_m"] for g in order]) / grids[order[0]]["h_celik_m"]
    for name, mk in (("ct", "o"), ("cf", "s"), ("cp", "^")):
        v = 1e3 * np.array([grids[g][name] for g in order])
        ax.plot(h, v, marker=mk, color=SERIES["fine"] if name == "ct" else INK2, lw=1.2, ms=6,
                label=f"CFD {name.upper()}")
    ax.plot([0], [1e3 * jr.CASE_1_1A["ct"]], marker="o", mfc="white", mec=INK, ms=8, ls="none", label="EFD CT")
    gci = record.get("gci", {}).get("ct", {})
    if "f_ext" in gci:
        ax.plot([0], [1e3 * gci["f_ext"]], marker="D", color=SERIES["fine"], ms=6, ls="none",
                label="CT Richardson extrapolation")
    ax.set_xlabel("h / h_fine, h = (V/N)^(1/3)", fontsize=9, color=INK)
    ax.set_ylabel("coefficient x 10^3", fontsize=9, color=INK)
    ax.set_title("Three-grid study, case 1.1a", fontsize=10, color=INK, loc="left")
    ax.set_xlim(-0.1, h.max() + 0.2)
    ax.legend(frameon=False, fontsize=8)
    _style(ax)
    fig.tight_layout()
    fig.savefig(out / "jbc_grid_study.png", dpi=150)
    plt.close(fig)


def _disk(ax):
    r = jr.PROPELLER["diameter_m"] / 2 / jr.HULL["lpp_m"]
    zc = -jr.PROPELLER["z_below_wl_lpp"]
    t = np.linspace(0, 2 * np.pi, 200)
    ax.plot(r * np.cos(t), zc + r * np.sin(t), color=INK, lw=0.8, ls=":")


def wake_contours(out: Path, record: dict, spiv: np.ndarray, cases: Path, case: str | None = None) -> None:
    from matplotlib.tri import Triangulation

    if case is None:
        case = next((f"vof_{g}" for g in ("fine", "medium", "coarse")
                     if (cases / f"vof_{g}" / "wake_s4.npz").is_file()), None)
    grid = case
    fig, ax = plt.subplots(figsize=(6.2, 5.4))
    levels = np.round(np.arange(0.1, 1.01, 0.1), 2)
    # Display only: drop the spurious edge vectors (u/U outside -0.1..1.15,
    # all at the window border); the disk reductions use every valid point.
    keep = ((spiv[:, 2] > -0.1) & (spiv[:, 2] < 1.15) & (np.abs(spiv[:, 0]) < WIN_Y)
            & (spiv[:, 1] > WIN_Z[0]) & (spiv[:, 1] < WIN_Z[1]))
    ye, ze, ue = spiv[keep, 0], spiv[keep, 1], spiv[keep, 2]
    left = ye <= 0.0
    tri = Triangulation(-np.abs(ye[left]), ze[left])
    cs = ax.tricontour(tri, ue[left], levels=levels, colors=INK, linewidths=0.8)
    ax.clabel(cs, fontsize=6, fmt="%.1f")
    if grid:
        w = np.load(cases / grid / "wake_s4.npz")
        m = (np.abs(w["y"]) < WIN_Y) & (w["z"] > WIN_Z[0]) & (w["z"] < WIN_Z[1])
        tri = Triangulation(np.abs(w["y"][m]), w["z"][m])
        cs = ax.tricontour(tri, w["u"][m], levels=levels, colors=SERIES["fine"], linewidths=0.9)
        ax.clabel(cs, fontsize=6, fmt="%.1f")
    _disk(ax)
    ax.axvline(0, color=INK2, lw=0.6)
    ax.set_aspect("equal")
    ax.set_xlim(-WIN_Y, WIN_Y)
    ax.set_ylim(*WIN_Z)
    ax.set_xlabel("y / Lpp", fontsize=9, color=INK)
    ax.set_ylabel("z / Lpp (from waterline)", fontsize=9, color=INK)
    ax.set_title("Nominal wake u/U at plane S4 (x/Lpp = 0.9843), interval 0.1\n"
                 f"left: EFD, NMRI SPIV (black); right: CFD {grid or '(not run)'} (blue); "
                 "dotted: propeller disk", fontsize=9, color=INK, loc="left")
    _style(ax)
    fig.tight_layout()
    fig.savefig(out / f"jbc_wake_s4_contours_{grid or 'efd'}.png", dpi=150)
    plt.close(fig)


def wake_profiles(out: Path, record: dict) -> None:
    fig, ax = plt.subplots(figsize=(5.2, 3.6))
    e = record["wake_efd"]
    ax.plot(e["r_over_R"], e["u_mean"], marker="o", mfc="white", mec=INK, color=INK, lw=0.8, ms=6,
            label=f"EFD, 1 - wn = {1 - e['wn']:.3f}")
    for g, w in record.get("wake_cfd", {}).items():
        ax.plot(w["r_over_R"], w["u_mean"], color=SERIES[g], lw=1.6, label=f"CFD {g}, 1 - wn = {1 - w['wn']:.3f}")
    ax.set_xlabel("r / R", fontsize=9, color=INK)
    ax.set_ylabel("circumferential mean u/U", fontsize=9, color=INK)
    ax.set_title("Nominal wake, plane S4", fontsize=10, color=INK, loc="left")
    ax.legend(frameon=False, fontsize=8)
    _style(ax)
    fig.tight_layout()
    fig.savefig(out / "jbc_wake_s4_circumferential.png", dpi=150)
    plt.close(fig)


def write_all(out: Path, record: dict, hist: dict, spiv: np.ndarray, cases: Path) -> None:
    histories(out, record, hist)
    grid_study(out, record)
    wake_contours(out, record, spiv, cases)
    if (cases / "double_body" / "wake_s4.npz").is_file():
        wake_contours(out, record, spiv, cases, "double_body")
    wake_profiles(out, record)
