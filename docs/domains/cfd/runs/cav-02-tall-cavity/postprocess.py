"""Reduce the cav-02 tall-cavity runs and compare them with Betts and Bokhari (2000).

usage: python postprocess.py --run-root DIR [--expt-dir DIR] [--out DIR]
       python postprocess.py --check CASE [--expt-dir DIR]   (does one finished case reduce? exit 1 if not)

Reads, for each mesh folder under the run root:
  postProcessing/sample/<time>/y0.<i>_T_U.xy   (x, T, Ux, Uy, Uz on z = 0)
  postProcessing/wallHeatFlux/0/wallHeatFlux.dat
  postProcessing/yPlus/0/yPlus.dat
  log.buoyantSimpleFoam
and the measured profiles mt_z0_<i>0_lo.dat (T, degC) and mv_z0_<i>0_lo.dat
(V, m/s), x in mm, shipped with the OpenFOAM buoyantCavity tutorial (ERCOFTAC
case 79). Writes results/comparison.csv, results/mesh_summary.csv,
results/profiles_cfd.csv, results/results.md and profiles.png (if matplotlib; next to
this script with the default --out, inside --out otherwise).

numpy and digitalmodel.verification (three-grid GCI with unequal ratios) are needed
for the numbers.
"""
from __future__ import annotations

import argparse
import csv
import math
import re
from pathlib import Path

import numpy as np

from digitalmodel.verification import GridConvergenceError, grid_convergence

HERE = Path(__file__).resolve().parent
EXPT_DIR = Path("/usr/lib/openfoam/openfoam2606/tutorials/heatTransfer/"
                "buoyantSimpleFoam/buoyantCavity/validation/exptData")

# Geometry and air, as in case/ (tutorial values).
WIDTH_M = 0.076
HEIGHT_M = 2.18
DEPTH_M = 0.52
T_COLD_K = 288.15
T_HOT_K = 307.75
DT_K = T_HOT_K - T_COLD_K                    # 19.6 K
MU, CP, PR = 1.831e-5, 1004.4, 0.705
K_AIR = MU * CP / PR                         # W/(m K), 0.02609
NU_REF = 5.85                                # hot-wall Nu, lower Ra: Aksouh et al. (2011) Table 3 (README ref. 4)

EXPT_WALL_M = 0.005                          # measured profiles must reach this close to each wall
HEIGHTS = (1, 3, 4, 5, 6, 7, 9)              # tenths of the height with measured profiles
MESHES = ("coarse", "medium", "fine")


# ---------------------------------------------------------------- readers
def read_sample(path: Path) -> np.ndarray:
    """OpenFOAM raw set file -> array (n, 5): x [m], T [K], Ux, Uy, Uz [m/s], sorted by x."""
    data = np.loadtxt(path, comments="#", ndmin=2)
    if data.shape[1] != 5:
        raise ValueError(f"{path}: expected 5 columns (x T Ux Uy Uz), got {data.shape[1]}")
    return data[np.argsort(data[:, 0])]


def read_expt(path: Path) -> np.ndarray:
    """Measured profile -> array (n, 2): x [m], value (T in K, V in m/s), checked.

    np.interp holds the end value beyond the CFD profile, so an infinite or out-of-gap x
    would be compared with a wall value and still give finite errors; both columns must be
    finite and every x within 0 to W. The profile must also span the gap: a reading within
    EXPT_WALL_M of each wall (the shipped files reach 0.33/75.87 mm for T, 1.2-3.0 and
    73.2-74.7 mm for V), so a file cut short in the core is not reduced. A velocity profile
    must hold both wall jets where they are: its minimum negative and in the cold quarter
    (x < W/4), its maximum positive and in the hot quarter (x > 3W/4); the shipped peaks
    lie at 3.7-8.0 and 68.7-73.2 mm. Otherwise a core reading or one jet would stand in for
    a measured peak. Each peak must also be closed on its wall side: some reading nearer
    that wall must be slower (V above the minimum toward the cold wall, below the maximum
    toward the hot wall), as in all seven shipped files. A file that ends while a jet is
    still speeding up has lost the true peak and would report the last reading instead
    (y/H 0.1 cut to 27 of 30 rows: +0.190 m/s at 71.2 mm for +0.193). A violation raises
    IncompleteCase.
    """
    raw = np.loadtxt(path, comments="#", ndmin=2)
    if raw.shape[1] < 2 or raw.shape[0] == 0:
        raise IncompleteCase(f"{path}: expected rows of x and a measured value")
    data = raw[:, :2].copy()
    if not np.all(np.isfinite(data)):
        raise IncompleteCase(f"{path}: measured values not finite")
    data[:, 0] /= 1000.0
    if np.any(data[:, 0] < 0.0) or np.any(data[:, 0] > WIDTH_M):
        raise IncompleteCase(f"{path}: measured x outside 0 to {WIDTH_M * 1000:g} mm")
    if data[:, 0].min() > EXPT_WALL_M or data[:, 0].max() < WIDTH_M - EXPT_WALL_M:
        raise IncompleteCase(f"{path}: measured x {data[:, 0].min() * 1000:g} to {data[:, 0].max() * 1000:g} mm "
                             f"does not reach within {EXPT_WALL_M * 1000:g} mm of both walls")
    if Path(path).name.startswith("mt_"):
        data[:, 1] += 273.15
        return data
    x, v = data[:, 0], data[:, 1]
    lo, hi = int(np.argmin(v)), int(np.argmax(v))
    if not (v[lo] < 0.0 and x[lo] < 0.25 * WIDTH_M and v[hi] > 0.0 and x[hi] > 0.75 * WIDTH_M):
        raise IncompleteCase(f"{path}: measured V lacks the down jet (V < 0, x < {0.25 * WIDTH_M * 1000:g} mm) "
                             f"or the up jet (V > 0, x > {0.75 * WIDTH_M * 1000:g} mm)")
    if not (np.any((x < x[lo]) & (v > v[lo])) and np.any((x > x[hi]) & (v < v[hi]))):
        raise IncompleteCase(f"{path}: measured V has no slower reading between a jet peak and its wall "
                             f"(down {v[lo]:g} m/s at {x[lo] * 1000:g} mm, up {v[hi]:g} m/s at {x[hi] * 1000:g} mm); "
                             f"the profile may end before the true peak")
    return data


def expt_files(expt_dir: Path, tenth: int) -> tuple[Path, Path]:
    return expt_dir / f"mt_z0_{tenth}0_lo.dat", expt_dir / f"mv_z0_{tenth}0_lo.dat"


def read_wall_heat_flux_history(path: Path) -> dict[float, dict[str, float]]:
    """wallHeatFlux.dat -> {time: {patch: integral [W]}}; the sign follows OpenFOAM's convention."""
    hist: dict[float, dict[str, float]] = {}
    for line in Path(path).read_text(encoding="utf-8").splitlines():
        if not line.strip() or line.startswith("#"):
            continue
        parts = line.split()
        hist.setdefault(float(parts[0]), {})[parts[1]] = float(parts[4])
    return hist


class IncompleteCase(ValueError):
    """A run whose profiles and logs do not belong to one final iteration."""


def _at(hist: dict, time: float | None, path: Path, what: str) -> tuple[float, dict]:
    """The row of `hist` at `time` (default: its last time); it must hold the hot and cold walls."""
    if not hist:
        raise IncompleteCase(f"{path}: no {what} rows")
    t = max(hist) if time is None else float(time)
    if t not in hist:
        raise IncompleteCase(f"{path}: no {what} row at the final sample time {t:g} "
                             f"(log ends at {max(hist):g})")
    if not {"hot", "cold"} <= set(hist[t]):
        raise IncompleteCase(f"{path}: {what} at time {t:g} lacks the hot or cold wall")
    return t, hist[t]


def read_wall_heat_flux(path: Path, time: float | None = None) -> dict[str, float]:
    """wallHeatFlux.dat at `time` (default: the last logged time) -> {patch: integral [W]}.

    A missing row at `time` raises IncompleteCase: the heat flow is never taken from
    another iteration than the profiles.
    """
    return _at(read_wall_heat_flux_history(path), time, path, "wall heat flow")[1]


def heat_flow_drift(path: Path, window: float = 500.0, end: float | None = None) -> dict[str, float | str | None]:
    """Change of the hot-wall heat flow over at least the last `window` iterations, in %.

    The interval ends at `end` (default: the last logged time). The earlier time is the
    latest one at least `window` before that. Without such a time there is no drift:
    {"pct": None, "window": ""}. The window actually used is returned as
    "<earlier>-<end>", so a longer interval is never labelled as `window`.
    """
    hist = read_wall_heat_flux_history(path)
    last, _ = _at(hist, end, path, "wall heat flow")
    earlier = [t for t in hist if t <= last - window and "hot" in hist[t]]
    if not earlier:
        return {"pct": None, "window": ""}
    t0 = max(earlier)
    return {"pct": pct(hist[last]["hot"], hist[t0]["hot"]), "window": f"{t0:g}-{last:g}"}


def read_yplus(path: Path, time: float | None = None) -> dict[str, tuple[float, float, float]]:
    """yPlus.dat at `time` (default: the last logged time) -> {patch: (min, max, average)}.

    A missing row at `time` raises IncompleteCase, as for the heat flow.
    """
    hist: dict[float, dict[str, tuple[float, float, float]]] = {}
    for line in Path(path).read_text(encoding="utf-8").splitlines():
        if not line.strip() or line.startswith("#"):
            continue
        parts = line.split()
        hist.setdefault(float(parts[0]), {})[parts[1]] = (float(parts[2]), float(parts[3]), float(parts[4]))
    return _at(hist, time, path, "y+")[1]


# ---------------------------------------------------------------- reduction
def pct(cfd: float, ref: float) -> float:
    return 100.0 * (cfd - ref) / abs(ref)


def compare_height(sample: np.ndarray, t_exp: np.ndarray, v_exp: np.ndarray) -> dict[str, float]:
    """Compare one CFD profile with the measured T and V profiles at the same height.

    Temperature errors are in % of the plate difference (19.6 K), because a
    percentage of an absolute temperature means nothing. Velocity errors are in
    % of the measured value (peaks) or of the largest measured |V| (RMS).
    """
    x, t, v = sample[:, 0], sample[:, 1], sample[:, 3]
    dt = np.interp(t_exp[:, 0], x, t) - t_exp[:, 1]
    dv = np.interp(v_exp[:, 0], x, v) - v_exp[:, 1]
    v_scale = float(np.max(np.abs(v_exp[:, 1])))
    # Core temperature: measured points in the middle half of the gap.
    core = (t_exp[:, 0] > 0.25 * WIDTH_M) & (t_exp[:, 0] < 0.75 * WIDTH_M)
    out = {
        "t_core_exp_K": float(np.mean(t_exp[core, 1])),
        "t_core_cfd_K": float(np.mean(np.interp(t_exp[core, 0], x, t))),
        "t_rms_pct_dT": 100.0 * float(np.sqrt(np.mean(dt ** 2))) / DT_K,
        "t_max_pct_dT": 100.0 * float(np.max(np.abs(dt))) / DT_K,
        "v_down_exp": float(np.min(v_exp[:, 1])),
        "v_down_cfd": float(np.min(v)),
        "v_up_exp": float(np.max(v_exp[:, 1])),
        "v_up_cfd": float(np.max(v)),
        "v_rms_pct_peak": 100.0 * float(np.sqrt(np.mean(dv ** 2))) / v_scale,
    }
    out["t_core_diff_pct_dT"] = 100.0 * (out["t_core_cfd_K"] - out["t_core_exp_K"]) / DT_K
    # Peak differences are on magnitude: + means the CFD jet is faster than measured.
    out["v_down_diff_pct"] = pct(abs(out["v_down_cfd"]), abs(out["v_down_exp"]))
    out["v_up_diff_pct"] = pct(out["v_up_cfd"], out["v_up_exp"])
    return out


def nusselt(q_w: float) -> float:
    """Mean Nusselt number from a wall heat flow [W]: Nu = q W / (k dT)."""
    return abs(q_w) / (HEIGHT_M * DEPTH_M) * WIDTH_M / (K_AIR * DT_K)


def mesh_cells(case: Path) -> tuple[int, int, int]:
    """Cells across, up and deep, from the case's system/blockMeshDict."""
    f = case / "system/blockMeshDict"
    m = re.search(r"\((\d+) (\d+) (\d+)\) simpleGrading", f.read_text()) if f.is_file() else None
    if not m:
        raise IncompleteCase(f"{f}: no '(nx ny nz) simpleGrading' block")
    return tuple(int(g) for g in m.groups())


def cell_count(case: Path) -> int:
    """Cell count from log.checkMesh; it must equal nx ny nz of the blockMeshDict."""
    f = case / "log.checkMesh"
    m = re.search(r"cells:\s+(\d+)", f.read_text(errors="replace")) if f.is_file() else None
    if not m:
        raise IncompleteCase(f"{f}: no cell count")
    nx, ny, nz = mesh_cells(case)
    if int(m.group(1)) != nx * ny * nz:
        raise IncompleteCase(f"{f}: {m.group(1)} cells, blockMeshDict gives {nx * ny * nz}")
    return int(m.group(1))


X_TOL_M = 1e-6                               # sample positions vs the uniform faces; committed max 0.049 um


def check_positions(path: Path, x: np.ndarray, nx: int) -> None:
    """Sorted x must be the nx + 1 uniform face positions linspace(0, W, nx + 1), each within 1 um.

    Count and end points alone let a duplicated face replace a missing interior one, and
    drift compares two writes row by row, so every position is checked.
    """
    faces = np.linspace(0.0, WIDTH_M, nx + 1)
    if x.shape != faces.shape or not np.allclose(x, faces, rtol=0.0, atol=X_TOL_M):
        raise IncompleteCase(f"{path}: x positions are not the {nx + 1} faces from 0 to {WIDTH_M:g} m")


def read_profile(path: Path, nx: int) -> np.ndarray:
    """read_sample, checked: finite values at the nx + 1 faces from the cold wall (x = 0) to the hot wall (x = W)."""
    if not path.is_file():
        raise IncompleteCase(f"{path}: missing")
    try:
        s = read_sample(path)
    except ValueError as exc:
        raise IncompleteCase(str(exc)) from exc
    if s.shape[0] != nx + 1:
        raise IncompleteCase(f"{path}: {s.shape[0]} points, expected {nx + 1} across {nx} cells")
    if not np.all(np.isfinite(s)):
        raise IncompleteCase(f"{path}: non-finite values")
    check_positions(path, s[:, 0], nx)
    return s


def times(sample_root: Path) -> list[str]:
    return sorted((p.name for p in sample_root.iterdir() if p.is_dir()), key=float)


def check_case(case: Path, solver_log: bool = False) -> str:
    """Raise IncompleteCase unless `case` holds one complete final iteration; return its time.

    Complete: a cell count in log.checkMesh equal to the blockMeshDict's nx ny nz; a
    sampled time after 0; at it, a finite profile of nx + 1 points from wall to wall
    (36, 50, 71 on the three meshes) at every measured height; wall heat flow and y+ rows
    for both walls at that same time; with `solver_log`, the solver log ending at that
    time too. `--check` then runs the whole reduction (reduce_mesh), so every file the
    reduction reads, including the earlier write used for drift, is read, and every
    output it returns must be finite, before run_all.sh replaces a previous result. The
    measured files must be finite, span the gap and hold both wall jets (read_expt).
    """
    sample_root = case / "postProcessing/sample"
    if not sample_root.is_dir() or not times(sample_root):
        raise IncompleteCase(f"{case}: no sampled times")
    last = times(sample_root)[-1]
    if float(last) <= 0:
        raise IncompleteCase(f"{case}: only the initial field (time {last}) was sampled")
    cell_count(case)
    nx = mesh_cells(case)[0]
    for i in HEIGHTS:
        read_profile(sample_root / last / f"y0.{i}_T_U.xy", nx)
    for rel, reader in (("wallHeatFlux/0/wallHeatFlux.dat", read_wall_heat_flux), ("yPlus/0/yPlus.dat", read_yplus)):
        f = case / "postProcessing" / rel
        if not f.is_file():
            raise IncompleteCase(f"{f}: missing")
        reader(f, float(last))
    if solver_log:
        log = case / "log.buoyantSimpleFoam"
        found = re.findall(r"^Time = (\S+)", log.read_text(errors="replace"), re.M) if log.is_file() else []
        if not found or float(found[-1]) != float(last):
            raise IncompleteCase(f"{log}: solver ends at {found[-1] if found else 'nothing'}, "
                                 f"last sample at {last}")
    return last


def reduce_mesh(case: Path, expt_dir: Path) -> tuple[dict, list[dict], list[list]]:
    """Reduce one mesh. Profiles, heat flow and y+ all come from the last sampled time;
    an incomplete case, or any nan or inf among the returned numbers, raises IncompleteCase
    instead of mixing iterations or publishing nan."""
    sample_root = case / "postProcessing/sample"
    last = check_case(case)
    tlist = times(sample_root)
    # Profile drift needs an earlier written solution; time 0 is the initial field.
    prev = tlist[-2] if len(tlist) > 1 and float(tlist[-2]) > 0 else None
    nx = mesh_cells(case)[0]
    rows, profiles = [], []
    drift_t = drift_v = 0.0 if prev is not None else None
    for i in HEIGHTS:
        s = read_profile(sample_root / last / f"y0.{i}_T_U.xy", nx)
        t_exp, v_exp = (read_expt(p) for p in expt_files(expt_dir, i))
        rows.append({"height": i / 10, **compare_height(s, t_exp, v_exp)})
        profiles += [[case.name, i / 10, *r[[0, 1, 3]]] for r in s]
        if prev is not None:
            p = read_profile(sample_root / prev / f"y0.{i}_T_U.xy", nx)
            drift_t = max(drift_t, float(np.max(np.abs(s[:, 1] - p[:, 1]))))
            drift_v = max(drift_v, float(np.max(np.abs(s[:, 3] - p[:, 3]))))
    q_log = case / "postProcessing/wallHeatFlux/0/wallHeatFlux.dat"
    q = read_wall_heat_flux(q_log, float(last))
    q_drift = heat_flow_drift(q_log, end=float(last))
    yp = read_yplus(case / "postProcessing/yPlus/0/yPlus.dat", float(last))
    nu_hot, nu_cold = nusselt(q["hot"]), nusselt(q["cold"])
    cells = cell_count(case)
    summary = {
        "mesh": case.name, "cells": cells, "iterations": int(float(last)),
        "drift_window": f"{prev}-{last}" if prev else "",
        "drift_T_K": drift_t, "drift_V_mps": drift_v,
        "drift_q_pct": q_drift["pct"], "drift_q_window": q_drift["window"],
        "nu_hot": nu_hot, "nu_cold": nu_cold, "nu_mean": 0.5 * (nu_hot + nu_cold),
        "nu_diff_pct": pct(0.5 * (nu_hot + nu_cold), NU_REF),
        "heat_balance_pct": 100.0 * abs(q["hot"] + q["cold"]) / abs(q["hot"]),
        "yplus_hot_avg": yp["hot"][2], "yplus_hot_max": yp["hot"][1],
        "yplus_cold_avg": yp["cold"][2], "yplus_cold_max": yp["cold"][1],
        "t_rms_pct_dT_all": float(np.sqrt(np.mean([r["t_rms_pct_dT"] ** 2 for r in rows]))),
        "v_rms_pct_peak_all": float(np.sqrt(np.mean([r["v_rms_pct_peak"] ** 2 for r in rows]))),
    }
    mid = next(r for r in rows if r["height"] == 0.5)
    summary.update(v_down_mid=mid["v_down_cfd"], v_up_mid=mid["v_up_cfd"])
    # A nan or inf in a heat-flow, y+ or measured value that the reduction uses ends up in
    # an output; reject it here. None (a missing drift pair) is the documented gap.
    bad = [f"{k} at y/H {r['height']:g}" for r in rows for k, v in r.items() if not math.isfinite(v)]
    bad += [k for k, v in summary.items() if isinstance(v, float) and not math.isfinite(v)]
    if bad:
        raise IncompleteCase(f"{case}: not finite: {', '.join(bad)}")
    return summary, rows, profiles


def grid_uncertainty(f1: float, f2: float, f3: float, cells: tuple[int, int, int]) -> dict:
    """Roache GCI on the fine value (f1 fine, f3 coarse), safety factor 1.25.

    The refinement ratios are the actual ones, from the effective spacing
    h = cells^(-1/3): a = h2/h1 and b = h3/h2. The order p solves
    (f3 - f2)/(f2 - f1) = (b^p - 1)/(1 - a^-p) and GCI = 1.25 |f2 - f1| / (|f1| (a^p - 1))
    (digitalmodel.verification.grid_convergence). Monotone convergence only; otherwise
    three times the spread of the three values over |f1|, the convention HT-01 uses for
    scattered grids (scripts/cfd/heat_transfer/htlib.py, gci(): "3 x spread of the three
    grids", which it attributes to Eca and Hoekstra). docs/domains/cfd/numerical-uncertainty.md
    does not prescribe this fallback.
    """
    h = [n ** (-1.0 / 3.0) for n in cells]
    try:
        g = grid_convergence(h, (f1, f2, f3))
        if g.monotone:
            return {"kind": f"GCI, p = {g.p:.2f}", "p": g.p, "r21": g.r21, "r32": g.r32,
                    "u_pct": g.gci_fine_pct}
    except GridConvergenceError:
        pass
    spread = max(f1, f2, f3) - min(f1, f2, f3)
    return {"kind": "3 x spread (no monotone convergence; HT-01 convention)", "p": None,
            "u_pct": 100.0 * 3 * spread / abs(f1)}


def error_to_uncertainty(f1: float, expt: float, u_pct: float) -> float:
    """Comparison error over grid uncertainty in the same unit: |f1 - expt| / (|f1| u)."""
    return abs(f1 - expt) / (abs(f1) * u_pct / 100.0) if u_pct > 0 else math.inf


# ---------------------------------------------------------------- outputs
def write_csv(path: Path, rows: list[dict] | list[list], header: list[str] | None = None) -> None:
    with path.open("w", newline="", encoding="utf-8") as fh:
        w = csv.writer(fh, lineterminator="\n")
        if rows and isinstance(rows[0], dict):
            keys = list(rows[0])
            w.writerow(keys)
            for r in rows:
                w.writerow([_cell(v) for v in r.values()])
        else:
            w.writerow(header)
            for r in rows:
                w.writerow([_cell(v) for v in r])


def _cell(v):
    if v is None:
        return ""
    return f"{v:.6g}" if isinstance(v, float) else v


def summary_markdown(summaries: list[dict], by_mesh: dict[str, list[dict]], gci: dict) -> str:
    best = summaries[-1]["mesh"]
    lines = [f"# cav-02 results ({best} mesh unless stated)", "",
             "| y/H | Peak down, expt (m/s) | CFD | Diff | Peak up, expt (m/s) | CFD | Diff "
             "| Core T, expt (degC) | CFD | Diff (% of dT) | T RMS (% of dT) | V RMS (% of peak) |",
             "|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|"]
    for r in by_mesh[best]:
        lines.append(
            f"| {r['height']:.1f} | {r['v_down_exp']:.3f} | {r['v_down_cfd']:.3f} | {r['v_down_diff_pct']:+.1f} % "
            f"| {r['v_up_exp']:.3f} | {r['v_up_cfd']:.3f} | {r['v_up_diff_pct']:+.1f} % "
            f"| {r['t_core_exp_K'] - 273.15:.2f} | {r['t_core_cfd_K'] - 273.15:.2f} | {r['t_core_diff_pct_dT']:+.1f} % "
            f"| {r['t_rms_pct_dT']:.1f} % | {r['v_rms_pct_peak']:.1f} % |")
    lines += ["", "| Mesh | Cells | Nu (hot/cold) | Nu diff vs 5.85 | Peak down / up at y/H 0.5 (m/s) "
              "| T RMS all heights | V RMS all heights | Heat balance | y+ avg hot/cold | Drift T / V (window) "
              "| Drift q (window) |",
              "|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|"]
    for s in summaries:
        lines.append(
            f"| {s['mesh']} | {s['cells']:,} | {s['nu_hot']:.2f} / {s['nu_cold']:.2f} | {s['nu_diff_pct']:+.1f} % "
            f"| {s['v_down_mid']:.3f} / {s['v_up_mid']:.3f} | {s['t_rms_pct_dT_all']:.1f} % "
            f"| {s['v_rms_pct_peak_all']:.1f} % | {s['heat_balance_pct']:.2f} % "
            f"| {s['yplus_hot_avg']:.2f} / {s['yplus_cold_avg']:.2f} "
            f"| {_drift_tv(s)} | {_drift_q(s)} |")
    if gci:
        lines += ["", "| Quantity (fine mesh) | Value | Measured | Uncertainty | Method | Error / uncertainty |",
                  "|---|---:|---:|---:|---|---:|"]
        lines += [f"| {k} | {v['value']:.4g} | {v['expt']:.4g} | {v['u_pct']:.3f} % | {v['kind']} "
                  f"| {v['error_to_u']:.1f} |" for k, v in gci.items()]
        r = next(iter(gci.values()))
        if r.get("r21"):
            lines += ["", f"Refinement ratios from cells^(1/3): fine/medium {r['r21']:.4f}, "
                          f"medium/coarse {r['r32']:.4f}. Error / uncertainty = |CFD - measured| / (|CFD| GCI)."]
    return "\n".join(lines) + "\n"


def _drift_tv(s: dict) -> str:
    if s["drift_T_K"] is None:
        return "n/a (no earlier write)"
    return f"{s['drift_T_K']:.3f} K / {s['drift_V_mps'] * 1000:.1f} mm/s ({s['drift_window']})"


def _drift_q(s: dict) -> str:
    if s["drift_q_pct"] is None:
        return "n/a (no pair 500 apart)"
    return f"{s['drift_q_pct']:+.2f} % ({s['drift_q_window']})"


def plot(by_mesh_profiles: list[list], expt_dir: Path, out: Path) -> None:
    try:
        import matplotlib
        matplotlib.use("Agg")
        import matplotlib.pyplot as plt
    except ImportError:
        print("matplotlib not available: no figure")
        return
    prof = np.array([[MESHES.index(r[0]), r[1], r[2], r[3], r[4]] for r in by_mesh_profiles])
    fig, ax = plt.subplots(2, len(HEIGHTS), figsize=(3 * len(HEIGHTS), 7), sharey="row")
    styles = {0: ":", 1: "--", 2: "-"}
    for j, i in enumerate(HEIGHTS):
        t_exp, v_exp = (read_expt(p) for p in expt_files(expt_dir, i))
        for m in sorted(set(prof[:, 0].astype(int))):
            sel = (prof[:, 0] == m) & np.isclose(prof[:, 1], i / 10)
            ax[0, j].plot(prof[sel, 2] * 1000, prof[sel, 3] - 273.15, "k" + styles[m], lw=1, label=MESHES[m])
            ax[1, j].plot(prof[sel, 2] * 1000, prof[sel, 4], "k" + styles[m], lw=1, label=MESHES[m])
        ax[0, j].plot(t_exp[:, 0] * 1000, t_exp[:, 1] - 273.15, "o", mfc="none", color="tab:red", ms=4, label="expt")
        ax[1, j].plot(v_exp[:, 0] * 1000, v_exp[:, 1], "o", mfc="none", color="tab:red", ms=4, label="expt")
        ax[0, j].set_title(f"y/H = 0.{i}")
        ax[1, j].set_xlabel("x (mm)")
        for a in ax[:, j]:
            a.grid(alpha=0.3)
    ax[0, 0].set_ylabel("T (degC)")
    ax[1, 0].set_ylabel("V (m/s)")
    ax[0, 0].legend(fontsize=8)
    fig.tight_layout()
    fig.savefig(out, dpi=110)
    print(f"wrote {out}")


def main(argv: list[str] | None = None) -> None:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("--run-root", type=Path)
    ap.add_argument("--check", type=Path, metavar="CASE",
                    help="only check that one finished case is complete (exit 1 if not)")
    ap.add_argument("--expt-dir", type=Path, default=EXPT_DIR)
    ap.add_argument("--out", type=Path, default=HERE / "results")
    a = ap.parse_args(argv)
    if a.check:
        try:
            last = check_case(a.check, solver_log=True)
            reduce_mesh(a.check, a.expt_dir)       # every file the reduction reads must reduce
        except (IncompleteCase, ValueError, IndexError, OSError) as exc:
            raise SystemExit(f"incomplete: {exc}")
        print(f"{a.check}: complete at time {last}, reduces")
        return
    if a.run_root is None:
        ap.error("--run-root is needed")
    a.out.mkdir(parents=True, exist_ok=True)
    summaries, by_mesh, profiles, comparison = [], {}, [], []
    for m in MESHES:
        case = a.run_root / m
        if not (case / "postProcessing/sample").is_dir():
            continue
        try:
            s, rows, prof = reduce_mesh(case, a.expt_dir)
        except IncompleteCase as exc:
            raise SystemExit(f"not reduced, no tables written: {exc}")
        summaries.append(s)
        by_mesh[m] = rows
        profiles += prof
        comparison += [{"mesh": m, **r} for r in rows]
    if not summaries:
        raise SystemExit(f"no reduced runs under {a.run_root}")
    gci = {}
    mid = next(r for r in by_mesh[summaries[-1]["mesh"]] if r["height"] == 0.5)
    expt = {"nu_mean": NU_REF, "v_down_mid": mid["v_down_exp"], "v_up_mid": mid["v_up_exp"]}
    if len(summaries) == 3:
        for key, label in [("nu_mean", "Mean Nusselt number"), ("v_down_mid", "Peak down velocity, y/H 0.5"),
                           ("v_up_mid", "Peak up velocity, y/H 0.5")]:
            f3, f2, f1 = (s[key] for s in summaries)
            g = grid_uncertainty(f1, f2, f3, tuple(s["cells"] for s in reversed(summaries)))
            g.update(value=f1, expt=expt[key], error_to_u=error_to_uncertainty(f1, expt[key], g["u_pct"]))
            gci[label] = g
    write_csv(a.out / "comparison.csv", comparison)
    write_csv(a.out / "mesh_summary.csv", summaries)
    write_csv(a.out / "profiles_cfd.csv", profiles, ["mesh", "y_over_H", "x_m", "T_K", "Uy_mps"])
    md = summary_markdown(summaries, by_mesh, gci)
    (a.out / "results.md").write_text(md, encoding="utf-8")
    print(md)
    # Default --out (results/ here): the committed figure next to this script. Any other
    # --out keeps the figure inside it, so a trial never overwrites the published one.
    fig = HERE / "profiles.png" if a.out.resolve() == (HERE / "results").resolve() else a.out / "profiles.png"
    plot(profiles, a.expt_dir, fig)


if __name__ == "__main__":
    main()
