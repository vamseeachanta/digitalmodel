"""Reduce the mesh topology study: tables, Celik et al. (2008) GCI, plots and
run manifest, all written under ``results/``.

usage (from the repository root):

    uv run python docs/api/cfd/cases/mesh_topology/report.py
"""

from __future__ import annotations

import json
import math
import os
import platform
import subprocess
from pathlib import Path

import matplotlib
import matplotlib.ticker

matplotlib.use("Agg")
import matplotlib.pyplot as plt  # noqa: E402
import numpy as np  # noqa: E402

from digitalmodel.solvers.openfoam.grid_convergence import (  # noqa: E402
    GridConvergenceError,
    grid_convergence,
)

HERE = Path(__file__).resolve().parent
RESULTS = HERE / "results"

TOPOLOGIES = ("hex", "snappy", "tet", "poly", "polyhex")
LABEL = {
    "hex": "structured hex (blockMesh)",
    "snappy": "hex-dominant (snappyHexMesh)",
    "tet": "triangular prism (tet analogue)",
    "poly": "polygonal prism (dual, poly analogue)",
    "polyhex": "poly-hex (cfMesh cartesian2DMesh)",
}
SHORT = {"hex": "hex", "snappy": "snappy", "tet": "tet", "poly": "poly", "polyhex": "poly-hex"}
# validated default categorical slots 1 to 5, fixed order; markers are the
# secondary encoding past the three-slot cap for point marks
COLOR = dict(zip(TOPOLOGIES, ["#257de0", "#f47230", "#00b894", "#f2a600", "#ee7fac"]))
MARKER = dict(zip(TOPOLOGIES, ["s", "D", "^", "h", "o"]))
TEXT, TEXT2, GRID = "#191919", "#666666", "#e5e5e5"
LEVELS = ("coarse", "medium", "fine")

DOMAIN_AREA = {"cavity": 1.0 * 1.0, "sloshing": 1.0 * 0.6}
REF = {
    "cavity": {"Nu_avg": 4.519, "u_max": 34.73, "v_max": 68.59},
    # f1 from omega^2 = (pi g / L) tanh(pi h / L), L = 1 m, h = 0.3 m, g = 9.80665
    "sloshing": {"f1_zc_hz": 0.7580539, "damping_ratio": 0.0},
}
KEYS = {
    "cavity": [("Nu_avg", "Nu_avg"), ("u_max", "u_max"), ("v_max", "v_max")],
    "sloshing": [("f1_zc_hz", "f1 [Hz]"), ("damping_ratio", "damping ratio")],
}


def load(case: str) -> dict[tuple[str, str], dict]:
    rows = {}
    for f in sorted((RESULTS / case).glob("*_*.json")):
        if f.name.startswith("summary"):
            continue
        d = json.loads(f.read_text())
        rows[(d["topology"], d["level"])] = d
    return rows


def h_rep(case: str, cells: int) -> float:
    """Celik et al. (2008) eq. 1, 2-D: h = (A / N)^(1/2)."""
    return math.sqrt(DOMAIN_AREA[case] / cells)


def gci_table(case: str, rows: dict) -> dict:
    out = {}
    for t in TOPOLOGIES:
        if not all((t, lv) in rows and rows[(t, lv)]["status"] == "completed" for lv in LEVELS):
            continue
        fine, med, coarse = (rows[(t, lv)] for lv in ("fine", "medium", "coarse"))
        hs = [h_rep(case, r["mesh"]["cells"]) for r in (fine, med, coarse)]
        out[t] = {}
        for key, _ in KEYS[case]:
            fs = [r["result"][key] for r in (fine, med, coarse)]
            try:
                g = grid_convergence(hs, fs).to_dict()
                g["status"] = "ok" if g["monotone"] else "oscillatory"
            except GridConvergenceError as exc:
                g = {"h": hs, "f": fs, "status": f"not established: {exc}"}
            out[t][key] = g
    return out


def _fmt(v, nd=3):
    if v is None or (isinstance(v, float) and not math.isfinite(v)):
        return "n/a"
    return f"{v:.{nd}f}"


def markdown(case: str, rows: dict, gci: dict) -> str:
    lines = []
    if case == "cavity":
        lines.append("| Topology | Level | Cells | Max non-orth. (deg) | Wall time (s) | SIMPLE iterations "
                     "| Nu_avg (err %) | u_max (err %) | v_max (err %) | GCI fine Nu_avg (%) |")
        lines.append("|---|---|---:|---:|---:|---:|---:|---:|---:|---:|")
    else:
        lines.append("| Topology | Level | Cells | Max non-orth. (deg) | Wall time (s) | p_rgh iterations per step "
                     "| f1 Hz (err %) | Damping ratio | GCI fine f1 (%) |")
        lines.append("|---|---|---:|---:|---:|---:|---:|---:|---:|")
    for t in TOPOLOGIES:
        for lv in LEVELS:
            r = rows.get((t, lv))
            if not r:
                continue
            m = r["mesh"]
            if r["status"] != "completed":
                lines.append(f"| {SHORT[t]} | {lv} | {m['cells']} | {_fmt(m['max_non_orthogonality_deg'], 1)} "
                             f"| failed | | | | | |")
                continue
            res = r["result"]
            g = ""
            if lv == "fine" and t in gci:
                key = "Nu_avg" if case == "cavity" else "f1_zc_hz"
                gg = gci[t][key]
                g = _fmt(gg.get("gci_fine_pct"), 2) if gg["status"] == "ok" else gg["status"].split(":")[0]
            if case == "cavity":
                conv = "" if res["converged"] else " (not converged)"
                lines.append(
                    f"| {SHORT[t]} | {lv} | {m['cells']} | {_fmt(m['max_non_orthogonality_deg'], 1)} "
                    f"| {_fmt(res['wall_time_s'], 0)} | {res['iterations']}{conv} "
                    f"| {_fmt(res['Nu_avg'], 3)} ({res['Nu_avg_err_pct']:+.2f}) "
                    f"| {_fmt(res['u_max'], 2)} ({res['u_max_err_pct']:+.2f}) "
                    f"| {_fmt(res['v_max'], 2)} ({res['v_max_err_pct']:+.2f}) | {g} |")
            else:
                lines.append(
                    f"| {SHORT[t]} | {lv} | {m['cells']} | {_fmt(m['max_non_orthogonality_deg'], 1)} "
                    f"| {_fmt(res['wall_time_s'], 0)} | {_fmt(res['p_rgh_iters_per_step'], 1)} "
                    f"| {res['f1_zc_hz']:.4f} ({res['f1_err_pct']:+.2f}) "
                    f"| {res['damping_ratio']:.4f} | {g} |")
    return "\n".join(lines) + "\n"


def gci_markdown(case: str, gci: dict) -> str:
    lines = ["| Topology | Quantity | f fine | f medium | f coarse | Observed p | Extrapolated | GCI fine (%) "
             "| GCI medium (%) | Status |",
             "|---|---|---:|---:|---:|---:|---:|---:|---:|---|"]
    for t, per in gci.items():
        for key, label in KEYS[case]:
            g = per[key]
            f = g["f"]
            nd = 5 if case == "sloshing" else 3
            lines.append(
                f"| {SHORT[t]} | {label} | {f[0]:.{nd}f} | {f[1]:.{nd}f} | {f[2]:.{nd}f} "
                f"| {_fmt(g.get('p'), 2)} | {_fmt(g.get('f_ext'), nd)} | {_fmt(g.get('gci_fine_pct'), 2)} "
                f"| {_fmt(g.get('gci_medium_pct'), 2)} | {g['status']} |")
    return "\n".join(lines) + "\n"


# --------------------------------------------------------------------------- #
# plots (static PNG; axis and direct labels stand in for a table view)
# --------------------------------------------------------------------------- #


def _style(ax):
    ax.grid(True, color=GRID, lw=0.6)
    ax.set_axisbelow(True)
    for s in ("top", "right"):
        ax.spines[s].set_visible(False)
    for s in ("left", "bottom"):
        ax.spines[s].set_color(TEXT2)
    ax.tick_params(colors=TEXT2, labelsize=8)
    ax.xaxis.label.set_color(TEXT)
    ax.yaxis.label.set_color(TEXT)


def plot_cost_accuracy(case: str, rows: dict, path: Path) -> None:
    fig, ax = plt.subplots(figsize=(6.4, 5.0), dpi=130)
    for t in TOPOLOGIES:
        pts = []
        for lv in LEVELS:
            r = rows.get((t, lv))
            if not r or r["status"] != "completed":
                continue
            res = r["result"]
            if case == "cavity":
                err = max(abs(res[f"{k}_err_pct"]) for k in ("Nu_avg", "u_max", "v_max"))
            else:
                # the frequency error sits within probe resolution on every
                # mesh; numerical damping is the mesh-sensitive measure
                err = res["damping_ratio"]
            pts.append((res["wall_time_s"], err, lv))
        if not pts:
            continue
        x, y, lv = zip(*pts)
        ax.plot(x, y, "-", color=COLOR[t], lw=2, marker=MARKER[t], ms=8, mec="white", mew=1.5,
                label=LABEL[t])
        # label the coarse end, where the series sit apart
        ax.annotate(SHORT[t], (x[0], y[0]), xytext=(-8, -11 if t == "snappy" else 0), textcoords="offset points",
                    fontsize=8, color=TEXT, va="center", ha="right")
    ax.set_xscale("log")
    ax.set_xlabel("Solver wall time, one core (s)")
    ax.set_ylabel("Largest error against reference (%)" if case == "cavity"
                  else "Numerical damping ratio (reference 0)")
    ax.xaxis.set_major_formatter(matplotlib.ticker.ScalarFormatter())
    ax.xaxis.set_minor_formatter(matplotlib.ticker.NullFormatter())
    ax.set_xlim(ax.get_xlim()[0] / 2.5, ax.get_xlim()[1])
    _style(ax)
    ax.legend(fontsize=7, frameon=False, loc="upper center", bbox_to_anchor=(0.5, -0.16), ncol=2)
    fig.tight_layout()
    fig.savefig(path)
    plt.close(fig)


def plot_cavity_profiles(rows: dict, path: Path) -> None:
    fig, axs = plt.subplots(1, 3, figsize=(11, 3.8), dpi=130)
    for t in TOPOLOGIES:
        r = rows.get((t, "medium"))
        if not r or r["status"] != "completed":
            continue
        p = r["result"]["_profiles"]
        kw = dict(color=COLOR[t], lw=2, label=SHORT[t])
        axs[0].plot(p["vertical_u"], p["vertical_y"], **kw)
        axs[1].plot(p["horizontal_x"], p["horizontal_v"], **kw)
        axs[2].plot(p["hot_wall_Nu"], p["hot_wall_y"], **kw)
    axs[0].plot([34.73], [0.855], "x", color=TEXT, ms=9, mew=2, label="de Vahl Davis")
    axs[1].plot([0.066], [68.59], "x", color=TEXT, ms=9, mew=2, label="de Vahl Davis")
    axs[2].plot([7.717], [0.081], "x", color=TEXT, ms=9, mew=2, label="de Vahl Davis")
    axs[0].set(xlabel="u L / alpha on x = 0.5", ylabel="y / L")
    axs[1].set(xlabel="x / L", ylabel="v L / alpha on y = 0.5", xlim=(0, 0.25), ylim=(0, 75))
    axs[2].set(xlabel="local Nu, hot wall", ylabel="y / L")
    for ax in axs:
        _style(ax)
    axs[1].legend(fontsize=7, frameon=False)
    fig.tight_layout()
    fig.savefig(path)
    plt.close(fig)


def plot_sloshing_signals(rows: dict, path: Path) -> None:
    present = [t for t in TOPOLOGIES if rows.get((t, "medium"), {}).get("status") == "completed"]
    fig, axs = plt.subplots(len(present), 1, figsize=(7.5, 1.5 * len(present) + 0.6), dpi=130,
                            sharex=True, sharey=True)
    axs = np.atleast_1d(axs)
    for ax, t in zip(axs, present):
        s = rows[(t, "medium")]["result"]["_signal"]
        eta = np.array(s["eta"]) - 0.3
        ax.plot(s["t"], 1000 * eta, color=COLOR[t], lw=1.2)
        r = rows[(t, "medium")]["result"]
        ax.text(0.99, 0.92, f"{SHORT[t]}: f1 {r['f1_err_pct']:+.2f} %, damping ratio {r['damping_ratio']:.4f}",
                transform=ax.transAxes, ha="right", va="top", fontsize=8, color=TEXT)
        ax.set_ylabel("eta (mm)", fontsize=8)
        _style(ax)
    axs[-1].set_xlabel("Time (s)")
    fig.tight_layout()
    fig.savefig(path)
    plt.close(fig)


def plot_convergence(case: str, rows: dict, gci: dict, path: Path) -> None:
    key, ref, ylabel = {
        "cavity": ("Nu_avg", 4.519, "Nu_avg, hot wall"),
        "sloshing": ("f1_zc_hz", REF["sloshing"]["f1_zc_hz"], "First-mode frequency (Hz)"),
    }[case]
    fig, ax = plt.subplots(figsize=(6.4, 4.0), dpi=130)
    for t in TOPOLOGIES:
        pts = [(h_rep(case, rows[(t, lv)]["mesh"]["cells"]), rows[(t, lv)]["result"][key])
               for lv in LEVELS if rows.get((t, lv), {}).get("status") == "completed"]
        if len(pts) < 2:
            continue
        h, f = zip(*sorted(pts))
        ax.plot(h, f, "-", color=COLOR[t], lw=2, marker=MARKER[t], ms=8, mec="white", mew=1.5,
                label=SHORT[t])
        g = gci.get(t, {}).get(key, {})
        if g.get("status") == "ok":
            ax.errorbar([h[0]], [f[0]], yerr=[abs(f[0]) * g["gci_fine_pct"] / 100], color=COLOR[t],
                        capsize=4, lw=1)
    ax.axhline(ref, color=TEXT2, lw=1, ls="--")
    ax.annotate("reference", (ax.get_xlim()[1], ref), xytext=(-4, 4), textcoords="offset points",
                ha="right", fontsize=8, color=TEXT2)
    ax.set_xlabel("Representative cell size h = (A / N)^(1/2) (m)")
    ax.set_ylabel(ylabel)
    _style(ax)
    ax.legend(fontsize=7, frameon=False)
    fig.tight_layout()
    fig.savefig(path)
    plt.close(fig)


# --------------------------------------------------------------------------- #
# manifest
# --------------------------------------------------------------------------- #


def cpu_model() -> str:
    try:
        for line in Path("/proc/cpuinfo").read_text(encoding="utf-8").splitlines():
            if line.startswith("model name"):
                return line.split(":", 1)[1].strip()
    except OSError:
        pass
    return platform.processor() or "unknown"


def manifest(all_rows: dict) -> dict:
    commit = subprocess.run(["git", "rev-parse", "--short", "HEAD"], capture_output=True, text=True,
                            cwd=HERE, check=False).stdout.strip()
    runs = []
    for case, rows in all_rows.items():
        for (t, lv), r in sorted(rows.items()):
            res = r.get("result", {})
            runs.append({
                "case": case, "topology": t, "level": lv, "h_core_m": r["h"],
                "cells": r["mesh"]["cells"], "cell_shapes": r["mesh"]["cell_shapes"],
                "max_non_orthogonality_deg": r["mesh"]["max_non_orthogonality_deg"],
                "max_skewness": r["mesh"]["max_skewness"],
                "mesh_time_s": r["mesh_time_s"], "solver_wall_time_s": res.get("wall_time_s"),
                "status": r["status"],
            })
    return {
        "study": "CFDMESH1 mesh topology study",
        "openfoam": {"version": os.environ.get("WM_PROJECT_VERSION", "2606"),
                     "install": os.environ.get("WM_PROJECT_DIR", "/usr/lib/openfoam/openfoam2606"),
                     "meshers": "blockMesh, snappyHexMesh, cfMesh cartesian2DMesh (bundled), "
                                "tri2d.py (distmesh + median dual; gmsh not installed)"},
        "hardware": {"cpu": cpu_model(), "logical_cpus": os.cpu_count(),
                     "cores_per_run": 1, "max_concurrent_runs": 6,
                     "note": "Shared host. Runs were serial (one MPI rank) and 1 to 6 ran side by side, "
                             "so wall times carry a few per cent of contention noise; compare within "
                             "a case, not across hosts."},
        "scripts_commit": commit,
        "runs": runs,
    }


def main() -> None:
    all_rows, summary = {}, {}
    md = []
    for case in ("cavity", "sloshing"):
        rows = load(case)
        if not rows:
            continue
        all_rows[case] = rows
        gci = gci_table(case, rows)
        summary[case] = {"reference": REF[case], "gci": gci}
        md.append(f"## {case}\n\n" + markdown(case, rows, gci) + "\n### GCI\n\n" + gci_markdown(case, gci))
        plot_cost_accuracy(case, rows, RESULTS / f"{case}_cost_accuracy.png")
        plot_convergence(case, rows, gci, RESULTS / f"{case}_convergence.png")
        if case == "cavity":
            plot_cavity_profiles(rows, RESULTS / "cavity_profiles.png")
        else:
            plot_sloshing_signals(rows, RESULTS / "sloshing_signals.png")
    (RESULTS / "tables.md").write_text("# Mesh topology study tables (generated by report.py)\n\n" + "\n".join(md))
    (RESULTS / "gci.json").write_text(json.dumps(summary, indent=1, default=float) + "\n")
    (RESULTS / "run_manifest.json").write_text(json.dumps(manifest(all_rows), indent=1) + "\n")
    print((RESULTS / "tables.md").read_text())


if __name__ == "__main__":
    main()
