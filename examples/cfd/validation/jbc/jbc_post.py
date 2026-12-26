"""Post-process the JBC calm-water runs: coefficients, convergence, attitude check, grid study, plots.

Reads the run folders written by ``scripts/cfd/rerun_case.sh`` (``manifest.json``,
``summary.json``, ``forces.csv.gz``, ``results.tar.zst``) and the case plans written
by ``jbc_case.py``. Writes, into ``--out``:

* ``jbc_summary.csv``   one row per grid: cells, sizes, C_T, C_F, C_P, U_I, y+, cost;
* ``jbc_vv.json``       comparison with EFD, attitude check, grid study (Roache GCI and
                        ITTC 7.5-03-01-01 factor-of-safety U_G), whichever the grids allow;
* ``jbc_ct_history.png``, ``jbc_ct_grid.png``, ``jbc_wave_pattern.png``.

    python jbc_post.py --runs <runs dir> --cases <cases dir> --geom <geom dir> --out <dir>

Coefficients use the Tokyo 2015 convention: C = R / (0.5 rho U^2 S0) with the
published S0 = 0.2494 Lpp^2 (whole hull, at rest), forces doubled for the half model.
"""

from __future__ import annotations

import argparse
import csv
import gzip
import io
import json
import math
import re
import struct
import subprocess
import tarfile
from pathlib import Path

import numpy as np

EFD = {  # NMRI, Tokyo 2015 Case 1.1a, [Identifier]_V&V_1-1a.xls (Table 1.1a-1)
    "CT": 4.289e-3, "UD_CT_pct": 1.0, "sinkage_pct_lpp": -0.086, "trim_pct_lpp": -0.18,
    "source": "https://t2015.nmri.go.jp/Instructions_JBC/instruction_JBC_files/[Identifier]_V&V_1-1a.xls",
}
GRID_ORDER = ["fine", "medium", "coarse"]
COLORS = {"coarse": "#257de0", "medium": "#f47230", "fine": "#00b894"}  # validated categorical slots 1-3
INK, INK2, GRID_INK = "#191919", "#666666", "#e6e6e6"


# ---------------------------------------------------------------- reading
def read_forces(run: Path) -> dict[str, np.ndarray]:
    with gzip.open(run / "forces.csv.gz", "rt") as fh:
        rows = list(csv.reader(fh))
    head = rows[0]
    data = np.array([[float(x) for x in r] for r in rows[1:]])
    return {h: data[:, i] for i, h in enumerate(head)}


def tar_member(run: Path, pattern: str) -> dict[str, bytes]:
    """Members of results.tar.zst whose name matches ``pattern`` (regex)."""
    raw = subprocess.run(["zstd", "-dc", str(run / "results.tar.zst")], check=True, capture_output=True).stdout
    out = {}
    with tarfile.open(fileobj=io.BytesIO(raw)) as tf:
        for m in tf.getmembers():
            if m.isfile() and re.search(pattern, m.name):
                out[m.name] = tf.extractfile(m).read()
    return out


def read_dat(text: str) -> np.ndarray:
    rows = []
    for line in text.splitlines():
        if line.startswith("#") or not line.strip():
            continue
        try:
            rows.append([float(v) for v in line.replace("(", " ").replace(")", " ").split()])
        except ValueError:
            continue
    return np.array(rows)


def read_vtk_polydata(blob: bytes) -> tuple[np.ndarray, list[list[int]]]:
    """Points and polygons from a legacy VTK POLYDATA file (ASCII or BINARY)."""
    text_head = blob[:256].decode("latin-1")
    binary = "BINARY" in text_head.split("\n")[2]
    pos = 0

    def line():
        nonlocal pos
        end = blob.index(b"\n", pos)
        s = blob[pos:end].decode("latin-1").strip()
        pos = end + 1
        return s

    pts, polys = None, []
    while pos < len(blob):
        s = line()
        if s.startswith("POINTS"):
            n, typ = int(s.split()[1]), s.split()[2]
            if binary:
                size = 4 if typ == "float" else 8
                fmt = ">" + ("f" if size == 4 else "d") * 3 * n
                pts = np.array(struct.unpack(fmt, blob[pos:pos + 3 * n * size])).reshape(n, 3)
                pos += 3 * n * size
            else:
                vals = []
                while len(vals) < 3 * n:
                    vals += line().split()
                pts = np.array(vals, float).reshape(n, 3)
        elif s.startswith("POLYGONS"):
            npoly, nint = int(s.split()[1]), int(s.split()[2])
            nxt = blob[pos:pos + 64].decode("latin-1", "replace")
            if nxt.startswith("OFFSETS"):  # VTK >= 5.1 layout
                line()
                typ8 = "int64" in nxt.split("\n")[0]
                size = 8 if typ8 else 4
                if binary:
                    offs = struct.unpack(">" + ("q" if typ8 else "i") * (npoly), blob[pos:pos + npoly * size])
                    pos += npoly * size
                    line() if blob[pos:pos + 1] == b"\n" else None
                    hdr = line()
                    nconn = nint
                    conn = struct.unpack(">" + ("q" if "int64" in hdr else "i") * nconn,
                                         blob[pos:pos + nconn * (8 if "int64" in hdr else 4)])
                    pos += nconn * (8 if "int64" in hdr else 4)
                else:
                    offs = []
                    while len(offs) < npoly:
                        offs += [int(v) for v in line().split()]
                    line()
                    conn = []
                    while len(conn) < nint:
                        conn += [int(v) for v in line().split()]
                polys = [list(conn[offs[i]:offs[i + 1]]) for i in range(len(offs) - 1)]
            else:
                if binary:
                    flat = struct.unpack(">" + "i" * nint, blob[pos:pos + 4 * nint])
                    pos += 4 * nint
                else:
                    flat = []
                    while len(flat) < nint:
                        flat += [int(v) for v in line().split()]
                k = 0
                while k < len(flat):
                    polys.append(list(flat[k + 1:k + 1 + flat[k]]))
                    k += 1 + flat[k]
            break
    if pts is None:
        raise ValueError("no POINTS in VTK file")
    return pts, polys


def read_vtp(blob: bytes) -> tuple[np.ndarray, list[list[int]]]:
    """Points and polygons from a VTK XML PolyData file (ascii or uncompressed base64 binary)."""
    import base64
    text = blob.decode("latin-1")
    if "compressor=" in text[:400]:
        raise ValueError("compressed VTP is not supported")
    hdr64 = "header_type='UInt64'" in text[:400] or 'header_type="UInt64"' in text[:400]
    types = {"Float32": "<f4", "Float64": "<f8", "Int32": "<i4", "Int64": "<i8", "UInt32": "<u4", "UInt64": "<u8"}

    def array(name: str) -> np.ndarray:
        m = re.search(r"<DataArray([^>]*Name=['\"]%s['\"][^>]*)>(.*?)</DataArray>" % re.escape(name), text, re.S)
        attrs, body = m.group(1), m.group(2).strip()
        typ = types[re.search(r"type=['\"](\w+)['\"]", attrs).group(1)]
        if "format='ascii'" in attrs or 'format="ascii"' in attrs:
            return np.array(body.split(), dtype=typ)
        raw = base64.b64decode(body)
        return np.frombuffer(raw[8 if hdr64 else 4:], dtype=typ)

    pts = array("Points").astype(float).reshape(-1, 3)
    conn, offs = array("connectivity"), array("offsets")
    starts = np.r_[0, offs[:-1]]
    return pts, [list(conn[a:b]) for a, b in zip(starts, offs)]


# ---------------------------------------------------------------- analysis
def dominant_period(y: np.ndarray, lo: int = 100) -> int | None:
    """Dominant oscillation period (iterations) of the second half of a history, or None."""
    x = y[len(y) // 2:] - y[len(y) // 2:].mean()
    if len(x) < 4 * lo:
        return None
    f = np.abs(np.fft.rfft(x))
    fr = np.fft.rfftfreq(len(x))
    ok = (fr > 0) & (fr < 1.0 / lo)
    if not ok.any():
        return None
    return int(round(1.0 / fr[ok][np.argmax(f[ok])]))


def coefficients(run: Path, cond: dict, window: int = 0, cycles: int = 2, settle_frac: float = 0.4) -> dict:
    """Coefficient statistics.

    Primary value: mean over the settled window (iterations after ``settle_frac`` of the run).
    U_I: half the range of the one-cycle running mean inside that window (the uncertainty of a
    whole-cycle mean). Also reported: the two-cycle final mean and the raw half-range of the final
    cycle, 1/2 (S_U - S_L), which ITTC 7.5-03-01-01 uses for an oscillating history."""
    f = read_forces(run)
    q = 0.5 * cond["rho_kgm3"] * cond["U_mps"] ** 2 * cond["s0_m2"]
    it = f["Time"]
    ct = -2 * f["total_x"] / q
    cf = -2 * f["viscous_x"] / q
    cp = -2 * f["pressure_x"] / q
    period = dominant_period(ct)
    if window <= 0:
        window = cycles * period if period else 500
    w = min(window, len(ct) // 2)
    one = period if period and period <= w else w
    last = slice(-w, None)
    out = {"iterations": int(it[-1]), "window": w, "period": period}
    n0 = int(settle_frac * len(ct))
    out["settled_from_it"] = int(it[n0])
    P = period or 500
    for name, s in (("CT", ct), ("CF", cf), ("CP", cp)):
        m = float(s[n0:].mean())
        fin = s[-one:]
        out[name] = m
        out[name + "_final2cyc"] = float(s[last].mean())
        out[name + "_UI_raw_pct"] = float((fin.max() - fin.min()) / 2 / abs(m) * 100)
        rm = np.convolve(s[n0:], np.ones(P) / P, mode="valid") if len(s) - n0 > P else s[n0:]
        out[name + "_UI_pct"] = float((rm.max() - rm.min()) / 2 / abs(m) * 100)
        out[name + "_drift_pct"] = float(abs(s[-one:].mean() - s[-2 * one:-one].mean()) / abs(m) * 100)
        if period:
            n = min(6, len(s) // period)
            out[name + "_cycle_means"] = [float(s[len(s) - (k + 1) * period:len(s) - k * period].mean())
                                          for k in range(n)][::-1]
    out["Fz_N"] = float(2 * f["total_z"][n0:].mean())
    out["history"] = {"it": it, "CT": ct, "CF": cf, "CP": cp}
    return out


def attitude_check(run: Path, geom_check: dict, cond: dict, fz: float, window: int) -> dict:
    """Residual vertical force and pitch moment at the imposed (measured) attitude.

    A free model is in equilibrium: CFD lift + buoyancy = weight, and zero net pitch moment
    about G. Residuals are converted to the sinkage and trim change that would remove them
    with the waterplane stiffness of the attitude-set hull (first-order).
    """
    rho, g = cond["rho_kgm3"], cond["g_mps2"]
    vol0 = geom_check["even_keel"]["volume_m3"]  # model floats at the design draft at rest
    W = rho * g * vol0
    hyd = geom_check.get("waterplane", {})
    res = {"weight_N": W, "Fz_N": fz, "Fz_minus_W_N": fz - W, "Fz_minus_W_pct_W": (fz - W) / W * 100}
    if hyd:
        res["implied_extra_sinkage_m"] = (W - fz) / (rho * g * hyd["Awp_m2"]) * -1  # + up
        res["implied_extra_sinkage_pct_lpp"] = res["implied_extra_sinkage_m"] / cond["lpp_m"] * 100
    mom = tar_member(run, r"postProcessing/forces/.*/moment\.dat$")
    if mom and hyd:
        d = read_dat(next(iter(mom.values())).decode())
        my = 2 * d[-window:, 2].mean()  # total_y about CofR (midship, waterline)
        xg, zg = hyd["xG_m"], hyd["zG_m"]
        mw = (xg - 0.5 * cond["lpp_m"]) * W  # weight -W e_z at G, about CofR: My = (x - xc) W
        net = my + mw
        res.update({"My_cfd_Nm": my, "My_weight_Nm": mw, "My_net_Nm": net})
        # bow-down positive My (x forward, z up: +My pushes the bow down). Restoring: rho g I_L dtheta.
        dtheta = -net / (rho * g * hyd["IL_m4"])  # bow-up angle change that removes the moment
        res["implied_extra_trim_deg"] = math.degrees(dtheta)
        res["implied_extra_trim_pct_lpp"] = math.tan(dtheta) * 100
    return res


def xing_stern_ug(e21: float, e32: float, r: float, s1: float, p_th: float = 2.0) -> dict:
    """ITTC 7.5-03-01-01 factor-of-safety grid uncertainty (Xing and Stern 2010).

    Raises ``ValueError`` for non-finite input or ``r`` <= 1. With e32 = 0 the
    ratio R is undefined (as in ``study.uncertainty``), unless e21 is 0 too.
    """
    if not all(math.isfinite(x) for x in (e21, e32, r, s1, p_th)) or not r > 1:
        raise ValueError(f"need finite inputs and r > 1: e21 {e21}, e32 {e32}, r {r}, s1 {s1}")
    if e32 == 0:
        if e21 == 0:
            return {"R": None, "convergence": "no change", "UG": 0.0, "UG_pct_S1": 0.0}
        return {"R": None, "convergence": "undefined", "UG_pct_S1": None}
    R = e21 / e32
    if not (0 < R < 1):
        conv = "monotonic divergence" if R >= 1 else ("oscillatory" if R > -1 else "oscillatory divergence")
        out = {"R": R, "convergence": conv}
        if -1 < R < 0:  # oscillatory: U_G from the range of solutions (ITTC: 1/2 (S_U - S_L))
            out["UG_pct_S1"] = None
        return out
    p = math.log(e32 / e21) / math.log(r)
    d_re = e21 / (r**p - 1)
    P = p / p_th
    fs = 1.6 * P + 2.45 * (1 - P) if P <= 1 else 1.6 * P + 14.8 * (P - 1)
    ug = fs * abs(d_re)
    return {"R": R, "convergence": "monotonic", "p": p, "P": P, "delta_RE": d_re, "FS": fs,
            "UG": ug, "UG_pct_S1": ug / abs(s1) * 100 if s1 != 0 else None, "S_C": s1 - d_re}


def grid_study(rows: dict[str, dict]) -> dict:
    have = [g for g in GRID_ORDER if g in rows]
    if len(have) < 3:
        return {"status": "not established", "grids_available": have,
                "missing": [g for g in GRID_ORDER if g not in rows]}
    import sys
    sys.path.insert(0, str(Path(__file__).resolve().parents[4] / "src"))
    out = {"status": "computed", "grids": have}
    for key in ("CT", "CF", "CP"):
        S = [rows[g][key] for g in GRID_ORDER]
        h = [rows[g]["h0_m"] for g in GRID_ORDER]
        hN = [rows[g]["h_cells_m"] for g in GRID_ORDER]
        r = h[1] / h[0]
        e21, e32 = S[1] - S[0], S[2] - S[1]
        try:  # NaN coefficient (diverged run) or r <= 1: reported, as for Roache below
            xs = xing_stern_ug(e21, e32, r, S[0])
        except ValueError as exc:
            xs = {"convergence": f"not established: {exc}", "UG_pct_S1": None}
        entry = {"S_fine_medium_coarse": S, "r_h0": r, "r_cells": [hN[1] / hN[0], hN[2] / hN[1]],
                 "eps12_pct_S1": abs(e21) / abs(S[0]) * 100 if S[0] != 0 else None, "xing_stern": xs}
        try:
            from digitalmodel.verification import grid_convergence
            gc = grid_convergence(h, S)
            entry["roache_gci"] = {"p": gc.p, "f_ext": gc.f_ext, "gci_fine_pct": gc.gci_fine_pct,
                                   "gci_medium_pct": gc.gci_medium_pct, "monotone": gc.monotone,
                                   "oscillatory": gc.oscillatory}
        except Exception as exc:  # divergent or identical values: reported, not hidden
            entry["roache_gci"] = {"status": f"not established: {exc}"}
        out[key] = entry
    return out


# ---------------------------------------------------------------- plots
def _style(ax):
    ax.set_facecolor("white")
    for s in ("top", "right"):
        ax.spines[s].set_visible(False)
    for s in ("left", "bottom"):
        ax.spines[s].set_color(INK2)
    ax.tick_params(colors=INK2, labelsize=9)
    ax.grid(True, color=GRID_INK, lw=0.8)
    ax.set_axisbelow(True)


def plot_history(res: dict, out: Path):
    import matplotlib
    matplotlib.use("Agg")
    import matplotlib.pyplot as plt
    fig, ax = plt.subplots(figsize=(7.5, 4.2), dpi=130)
    _style(ax)
    for g in ["coarse", "medium", "fine"]:
        if g not in res:
            continue
        h = res[g]["history"]
        ax.plot(h["it"], h["CT"] * 1e3, lw=0.8, color=COLORS[g], alpha=0.35)
        P = res[g].get("period") or 500
        if len(h["CT"]) > P:
            rm = np.convolve(h["CT"], np.ones(P) / P, mode="valid")
            ax.plot(h["it"][P - 1:], rm * 1e3, lw=2, color=COLORS[g], label=f"{g} (running mean over {P} it.)")
        ax.hlines(res[g]["CT"] * 1e3, res[g]["settled_from_it"], h["it"][-1], color=COLORS[g], lw=1, ls=":")
        ax.annotate(f"{g} {res[g]['CT']*1e3:.3f}", (h["it"][-1], res[g]["CT"] * 1e3), xytext=(6, 0),
                    textcoords="offset points", va="center", fontsize=9, color=INK)
    ax.axhline(EFD["CT"] * 1e3, color=INK2, lw=1, ls="--")
    ax.annotate(f"EFD {EFD['CT']*1e3:.3f}", (0, EFD["CT"] * 1e3), xytext=(4, 4), textcoords="offset points",
                fontsize=9, color=INK2)
    ax.set_ylim(EFD["CT"] * 1e3 * 0.6, EFD["CT"] * 1e3 * 1.4)
    ax.set_xlabel("LTS iteration", color=INK)
    ax.set_ylabel("C_T × 10³", color=INK)
    ax.set_title("JBC case 1.1a, Fr 0.142: C_T history (thin: per iteration; thick: one-cycle running mean)",
                 color=INK, fontsize=10, loc="left")
    ax.legend(frameon=False, fontsize=9, loc="lower right")
    fig.tight_layout(rect=(0, 0, 0.9, 1))
    fig.savefig(out, dpi=130)
    plt.close(fig)


def plot_grid(rows: dict, gs: dict, out: Path):
    import matplotlib
    matplotlib.use("Agg")
    import matplotlib.pyplot as plt
    fig, ax = plt.subplots(figsize=(6.0, 4.0), dpi=130)
    _style(ax)
    have = [g for g in ["coarse", "medium", "fine"] if g in rows]
    hmin = min(rows[g]["h0_m"] for g in have)
    for g in have:
        x = rows[g]["h0_m"] / hmin
        ax.errorbar([x], [rows[g]["CT"] * 1e3], yerr=[rows[g]["CT"] * rows[g]["CT_UI_pct"] / 100 * 1e3],
                    fmt="o", ms=8, color=COLORS[g], mec="white", mew=2, capsize=3)
        ax.annotate(f"{g}\n{rows[g]['cells']/1e6:.2f} M", (x, rows[g]["CT"] * 1e3), xytext=(8, -4),
                    textcoords="offset points", fontsize=8.5, color=INK)
    ax.axhline(EFD["CT"] * 1e3, color=INK2, lw=1, ls="--")
    ax.axhspan(EFD["CT"] * 1e3 * 0.99, EFD["CT"] * 1e3 * 1.01, color="#efefef", zorder=0)
    ax.annotate("EFD ± U_D (1 %)", (1.0, EFD["CT"] * 1e3 * 1.01), xytext=(0, 3), textcoords="offset points",
                fontsize=8.5, color=INK2)
    ext = gs.get("CT", {}).get("xing_stern", {}).get("S_C")
    if ext:
        ax.plot([0], [ext * 1e3], marker="D", ms=7, color=INK2, ls="none")
        ax.annotate("extrapolated", (0, ext * 1e3), xytext=(8, -4), textcoords="offset points", fontsize=8.5, color=INK2)
    ax.set_xlim(-0.15, 2.4)
    ax.set_xlabel("h / h_fine (background cell size ratio)", color=INK)
    ax.set_ylabel("C_T × 10³", color=INK)
    ax.set_title("C_T against grid size (bars: iterative U_I)", color=INK, fontsize=10, loc="left")
    fig.tight_layout()
    fig.savefig(out, dpi=130)
    plt.close(fig)


def plot_waves(run: Path, cond: dict, out: Path, grid: str):
    import matplotlib
    matplotlib.use("Agg")
    import matplotlib.pyplot as plt
    from matplotlib.colors import LinearSegmentedColormap, TwoSlopeNorm
    from matplotlib.tri import Triangulation
    vtk = tar_member(run, r"postProcessing/snapshots/[^/]+/freeSurface\.vt[kp]$")
    if not vtk:
        return None
    name, blob = next(iter(vtk.items()))
    pts, polys = read_vtp(blob) if name.endswith(".vtp") else read_vtk_polydata(blob)
    tris = []
    for p in polys:
        for k in range(1, len(p) - 1):
            tris.append([p[0], p[k], p[k + 1]])
    L = cond["lpp_m"]
    x = np.r_[pts[:, 0], pts[:, 0]] / L
    y = np.r_[pts[:, 1], -pts[:, 1]] / L
    z = np.r_[pts[:, 2], pts[:, 2]] / L * 1e3
    t = np.array(tris)
    tri = Triangulation(x, y, np.r_[t, t + len(pts)])
    keep = (x > -1.0) & (x < 1.5) & (np.abs(y) < 0.6)
    tri.set_mask(~keep[tri.triangles].all(axis=1))
    zl = float(np.nanpercentile(np.abs(z[keep]), 99.5))
    cmap = LinearSegmentedColormap.from_list("div", ["#257de0", "#efefef", "#ec4647"])
    fig, ax = plt.subplots(figsize=(9, 3.6), dpi=130)
    cs = ax.tricontourf(tri, z, levels=np.linspace(-zl, zl, 21), cmap=cmap, norm=TwoSlopeNorm(0, -zl, zl),
                        extend="both")
    ax.tricontour(tri, z, levels=np.linspace(-zl, zl, 21), colors=INK2, linewidths=0.25)
    ax.set_aspect("equal")
    ax.set_xlim(-1.0, 1.5)
    ax.set_ylim(-0.6, 0.6)
    ax.set_xlabel("x / Lpp (AP = 0, FP = 1, flow from right)", color=INK)
    ax.set_ylabel("y / Lpp", color=INK)
    ax.tick_params(colors=INK2, labelsize=9)
    cb = fig.colorbar(cs, ax=ax, shrink=0.85, pad=0.01)
    cb.set_label("wave elevation z / Lpp × 10³", color=INK)
    ax.set_title(f"JBC case 1.1a, Fr 0.142: free-surface elevation, {grid} grid (mirrored about the centreplane)",
                 color=INK, fontsize=10, loc="left")
    fig.tight_layout()
    fig.savefig(out, dpi=130)
    plt.close(fig)
    return {"grid": grid, "max_crest_z_over_lpp": float(z[keep].max() / 1e3),
            "min_trough_z_over_lpp": float(z[keep].min() / 1e3)}


def free_surface(run: Path):
    vtk = tar_member(run, r"postProcessing/snapshots/[^/]+/freeSurface\.vt[kp]$")
    if not vtk:
        return None
    name, blob = next(iter(vtk.items()))
    return read_vtp(blob) if name.endswith(".vtp") else read_vtk_polydata(blob)


def wave_cut(run: Path, L: float, y_over_l: float = 0.1, n: int = 200):
    """Elevation z/Lpp along y = -y_over_l Lpp (x/Lpp -0.5 to 1.5): intersections of the iso-surface
    triangles with that line, averaged in x bins (robust to overlapping iso-surface pieces)."""
    fs = free_surface(run)
    if fs is None:
        return None
    pts, polys = fs
    y0 = -y_over_l * L
    xs, zs = [], []
    for p in polys:
        for k in range(1, len(p) - 1):
            t = pts[[p[0], p[k], p[k + 1]]]
            d = t[:, 1] - y0
            for i in range(3):
                j = (i + 1) % 3
                if (d[i] < 0) != (d[j] < 0):
                    w = d[i] / (d[i] - d[j])
                    q = t[i] + w * (t[j] - t[i])
                    xs.append(q[0] / L)
                    zs.append(q[2] / L)
    xs, zs = np.array(xs), np.array(zs)
    edges = np.linspace(-0.5, 1.5, n + 1)
    idx = np.digitize(xs, edges) - 1
    ok = (idx >= 0) & (idx < n)
    cnt = np.bincount(idx[ok], minlength=n)
    tot = np.bincount(idx[ok], weights=zs[ok], minlength=n)
    with np.errstate(invalid="ignore", divide="ignore"):
        z = np.where(cnt > 0, tot / cnt, np.nan)
    return 0.5 * (edges[1:] + edges[:-1]), z


def plot_wave_cuts(runs: Path, grids: list[str], L: float, out: Path, y_over_l: float = 0.1):
    import matplotlib
    matplotlib.use("Agg")
    import matplotlib.pyplot as plt
    fig, ax = plt.subplots(figsize=(8, 3.6), dpi=130)
    _style(ax)
    stats = {}
    for g in grids:
        wc = wave_cut(runs / f"jbc-{g}", L, y_over_l)
        if wc is None:
            continue
        x, z = wc
        ax.plot(x, z * 1e3, lw=2, color=COLORS[g], label=g)
        stats[g] = {"x_over_lpp": x[::10].round(3).tolist(), "z_over_lpp_e3": (z[::10] * 1e3).round(3).tolist()}
    ax.axvspan(0, 1, color="#efefef", zorder=0)
    ax.annotate("hull (AP to FP)", (0.5, ax.get_ylim()[1]), xytext=(0, -12), textcoords="offset points",
                ha="center", fontsize=8.5, color=INK2)
    ax.set_xlabel("x / Lpp (AP = 0, FP = 1)", color=INK)
    ax.set_ylabel("z / Lpp × 10³", color=INK)
    ax.set_title(f"Longitudinal wave cut at y / Lpp = {y_over_l}", color=INK, fontsize=10, loc="left")
    ax.legend(frameon=False, fontsize=9)
    fig.tight_layout()
    fig.savefig(out, dpi=130)
    plt.close(fig)
    return stats


# ---------------------------------------------------------------- main
def CONDITION_L(cases: Path, grid: str) -> float:
    return json.loads((cases / grid / "case_plan.json").read_text())["condition"]["lpp_m"]


def main(argv=None) -> int:
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--runs", type=Path, required=True, help="dir with jbc-<grid>/ run folders")
    ap.add_argument("--cases", type=Path, required=True, help="dir with <grid>/case_plan.json")
    ap.add_argument("--geom", type=Path, required=True, help="dir with geometry_check.json")
    ap.add_argument("--out", type=Path, required=True)
    ap.add_argument("--window", type=int, default=0,
                    help="final averaging window, iterations (0: two whole cycles of the dominant oscillation)")
    a = ap.parse_args(argv)
    a.out.mkdir(parents=True, exist_ok=True)
    geom = json.loads((a.geom / "geometry_check.json").read_text())
    rows, res = {}, {}
    for g in ["coarse", "medium", "fine"]:
        run = a.runs / f"jbc-{g}"
        if not (run / "forces.csv.gz").is_file():
            continue
        plan = json.loads((a.cases / g / "case_plan.json").read_text())
        cond = plan["condition"]
        man = json.loads((run / "manifest.json").read_text())
        summ = json.loads((run / "summary.json").read_text())
        c = coefficients(run, cond, a.window)
        res[g] = c
        cells = man["mesh_cells"]
        wall = man["wall_s"]
        ranks = man["decomposition"]["ranks"]
        yp = summ.get("yPlus", {}).get("hull", {})
        att = attitude_check(run, geom, cond, c["Fz_N"], c["iterations"] - c["settled_from_it"])
        solver_s = wall.get("interFoam")
        rows[g] = {
            "grid": g, "cells": cells, "h0_m": plan["h0_m"], "hull_zone_m": plan["hull_zone_m"],
            "h_cells_m": (2 * 4.5 * 1.2 * 1.5 * cond["lpp_m"] ** 3 / cells) ** (1 / 3),
            "fs_dz_m": plan["fs_dz_m"], "n_layers": plan["n_layers"], "first_layer_m": plan["first_layer_m"],
            "iterations": c["iterations"], "avg_window": c["window"], "osc_period": c["period"],
            "CT": c["CT"], "CF": c["CF"], "CP": c["CP"],
            "settled_from_it": c["settled_from_it"], "CT_final2cyc": c["CT_final2cyc"],
            "CT_UI_pct": c["CT_UI_pct"], "CT_UI_raw_pct": c["CT_UI_raw_pct"],
            "CT_drift_pct": c["CT_drift_pct"], "CF_UI_pct": c["CF_UI_pct"],
            "CP_UI_pct": c["CP_UI_pct"],
            "E_CT_pct_D": (EFD["CT"] - c["CT"]) / EFD["CT"] * 100,
            "CF_ITTC57": plan["cf_ittc57"], "CV_over_CF57": c["CF"] / plan["cf_ittc57"],
            "yplus_min": yp.get("min"), "yplus_mean": yp.get("average"), "yplus_max": yp.get("max"),
            "Fz_minus_W_pct": att["Fz_minus_W_pct_W"],
            "implied_extra_sinkage_pct_lpp": att.get("implied_extra_sinkage_pct_lpp"),
            "implied_extra_trim_pct_lpp": att.get("implied_extra_trim_pct_lpp"),
            "ranks": ranks, "wall_allrun_h": wall["allrun"] / 3600,
            "solver_h": solver_s / 3600 if solver_s else None,
            "core_hours": ranks * wall["allrun"] / 3600,
            "us_per_cell_iter": (solver_s * ranks / ranks) / (cells * c["iterations"]) * 1e6 if solver_s else None,
        }
        rows[g]["attitude"] = att
        rows[g]["CT_cycle_means"] = c.get("CT_cycle_means")
    if not rows:
        raise SystemExit("no runs found")
    cols = [k for k in next(iter(rows.values())) if k not in ("attitude", "CT_cycle_means")]
    with (a.out / "jbc_summary.csv").open("w", newline="") as fh:
        w = csv.DictWriter(fh, fieldnames=cols, extrasaction="ignore")
        w.writeheader()
        for g in ["coarse", "medium", "fine"]:
            if g in rows:
                w.writerow({k: (f"{v:.6g}" if isinstance(v, float) else v) for k, v in rows[g].items()})
    gs = grid_study(rows)
    finest = next(g for g in GRID_ORDER if g in rows)
    vv = {"efd": EFD, "finest_grid": finest, "rows": rows, "grid_study": gs}
    xs = gs.get("CT", {}).get("xing_stern", {}) if gs.get("status") == "computed" else {}
    if xs.get("UG_pct_S1") is not None:
        usn = math.hypot(rows[finest]["CT_UI_pct"], xs["UG_pct_S1"])
        uv = math.hypot(EFD["UD_CT_pct"], usn)
        vv["validation_CT"] = {"E_pct_D": rows[finest]["E_CT_pct_D"], "UI_pct": rows[finest]["CT_UI_pct"],
                               "UG_pct": xs["UG_pct_S1"], "USN_pct": usn, "UD_pct": EFD["UD_CT_pct"], "UV_pct": uv,
                               "validated_at_UV": abs(rows[finest]["E_CT_pct_D"]) < uv}
    plot_history(res, a.out / "jbc_ct_history.png")
    plot_grid(rows, gs, a.out / "jbc_ct_grid.png")
    wv = plot_waves(a.runs / f"jbc-{finest}", next(iter(json.loads((a.cases / finest / 'case_plan.json').read_text())
                                                          for _ in [0]))["condition"],
                    a.out / "jbc_wave_pattern.png", finest)
    vv["wave_pattern"] = wv
    vv["wave_cut_y0.1"] = plot_wave_cuts(a.runs, [g for g in ["coarse", "medium", "fine"] if g in rows],
                                         CONDITION_L(a.cases, finest), a.out / "jbc_wave_cut.png")
    (a.out / "jbc_vv.json").write_text(json.dumps(vv, indent=2, default=float))
    for g in ["coarse", "medium", "fine"]:
        if g in rows:
            r = rows[g]
            print(f"{g:7s} cells {r['cells']:>9,d}  CT {r['CT']*1e3:.4f}e-3  E%D {r['E_CT_pct_D']:+.2f}  "
                  f"UI {r['CT_UI_pct']:.2f}%  CF {r['CF']*1e3:.4f}  CP {r['CP']*1e3:.4f}  "
                  f"y+ {r['yplus_mean']}  core-h {r['core_hours']:.1f}")
    print(json.dumps(gs, indent=1, default=float)[:3000])
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
