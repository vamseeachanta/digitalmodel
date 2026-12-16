"""Reduce the JBC runs to the comparison table, GCI, form factor and wake.

    uv run --no-project --python 3.11 --no-sources --with-editable '.[test]' \
        --with matplotlib python scripts/cfd/jbc/reduce_jbc.py \
        --cases CASES_DIR --spiv S4-woDuct-woProp.dat --out OUT_DIR

Forces. ``postProcessing/forces/*/force.dat`` integrates the union of the hull
and boss patches over the half domain. Resistance is -Fx (flow in -x), doubled
for the full hull and divided by 0.5 rho U^2 S0 with the published S0. The
reported value is the mean over the last WINDOW iterations; settling is judged
by the relative change between the last two windows.

Wake. ``wake_s4.xy`` holds CFD velocity sampled at the SPIV points of plane
S4 (x/Lpp = 0.9843, case 1.3a), moved into the case frame with the hull
attitude; the half-domain solution is mirrored, so CFD and EFD are compared at
|y|. The nominal wake fraction is 1 - (area-mean u/U over the disk from the
hub radius to R), on the circles r/R = 0.2 ... 1.0.
"""
from __future__ import annotations

import argparse
import json
import math
from pathlib import Path

import numpy as np

from digitalmodel.solvers.openfoam import jbc_reference as jr
from digitalmodel.solvers.openfoam.grid_convergence import GridConvergenceError, grid_convergence

WINDOW = 2000
GRIDS = ("fine", "medium", "coarse")
RADII = np.round(np.arange(0.2, 1.0001, 0.05), 3)


def read_forces(case: Path) -> np.ndarray:
    """Rows of (iteration, total_x, pressure_x, viscous_x), all time dirs."""
    rows = []
    for f in sorted(case.glob("postProcessing/forces/*/force.dat"), key=lambda p: float(p.parent.name)):
        for line in f.read_text().splitlines():
            if not line.strip() or line.startswith("#"):
                continue
            v = [float(s) for s in line.replace("(", " ").replace(")", " ").split()]
            rows.append((v[0], v[1], v[4], v[7]))
    if not rows:
        raise FileNotFoundError(f"no force.dat under {case}")
    arr = np.array(rows)
    _, keep = np.unique(arr[:, 0], return_index=True)   # restarts overlap
    return arr[np.sort(keep)]


def coefficients(case: Path, window: int = WINDOW) -> dict:
    f = read_forces(case)
    q_s = 0.5 * jr.CONDITION["density_kg_m3"] * jr.CONDITION["velocity_m_s"] ** 2 * jr.HULL["wetted_surface_m2"]
    c = -2.0 * f[:, 1:] / q_s                # ct, cp, cf (full hull)
    last, prev = c[-window:], c[-2 * window:-window]
    out = {"iterations": int(f[-1, 0]), "window": window}
    for k, name in enumerate(("ct", "cp", "cf")):
        out[name] = float(last[:, k].mean())
        out[f"{name}_window_change_pct"] = float(100 * (last[:, k].mean() - prev[:, k].mean()) / last[:, k].mean())
        out[f"{name}_std_pct"] = float(100 * last[:, k].std() / abs(last[:, k].mean()))
    out["history"] = c
    return out


def mesh_cells(case: Path) -> int | None:
    log = case / "log.checkMesh"
    if not log.is_file():
        return None
    for line in log.read_text().splitlines():
        if line.strip().startswith("cells:"):
            return int(line.split()[1])
    return None


def wall_time(case: Path) -> dict:
    t = {}
    path = case / "timing.csv"
    if path.is_file():
        for line in path.read_text().splitlines()[1:]:
            stage, sec, _ = line.split(",")
            t[stage] = t.get(stage, 0) + int(sec)
    return t


def gci_table(results: dict) -> dict:
    out = {}
    h = [results[g]["base_cell_m"] for g in GRIDS]
    for name in ("ct", "cp", "cf"):
        f = [results[g][name] for g in GRIDS]
        try:
            out[name] = grid_convergence(h, f).to_dict()
        except GridConvergenceError as exc:
            out[name] = {"error": str(exc), "f": f, "h": h}
    return out


def load_spiv(path: Path) -> np.ndarray:
    d = np.loadtxt(path, skiprows=3)
    valid = (d[:, 2] != 0) | (d[:, 3] != 0) | (d[:, 4] != 0)
    return d[valid][:, :5]                     # Y, Z (x Lpp, z from WL), U, V, W (/U)


def disk_wake(y: np.ndarray, z: np.ndarray, u: np.ndarray) -> dict:
    """Circumferential means and the nominal wake fraction, in Lpp units."""
    r_prop = jr.PROPELLER["diameter_m"] / 2 / jr.HULL["lpp_m"]
    centre = (0.0, -jr.PROPELLER["z_below_wl_lpp"])
    yy = np.concatenate([np.abs(y), -np.abs(y)])   # symmetric, both halves
    zz, uu = np.concatenate([z, z]), np.concatenate([u, u])
    means = jr.circumferential_mean(yy, zz, uu, centre, RADII * r_prop)
    ok = np.isfinite(means)
    r = RADII[ok]
    area_mean = np.trapezoid(means[ok] * r, r) / np.trapezoid(r, r)
    return {"r_over_R": RADII.tolist(), "u_mean": means.tolist(), "wn": float(1 - area_mean),
            "r_range": [float(r.min()), float(r.max())]}


def main(argv=None) -> int:
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--cases", type=Path, required=True)
    ap.add_argument("--spiv", type=Path, required=True)
    ap.add_argument("--out", type=Path, required=True)
    ap.add_argument("--window", type=int, default=WINDOW)
    a = ap.parse_args(argv)
    a.out.mkdir(parents=True, exist_ok=True)
    import sys
    sys.path.insert(0, str(Path(__file__).parent))
    import jbc_plots

    ref = jr.reference_components()
    results, histories = {}, {}
    bases = json.loads((a.cases / "grids.json").read_text())
    for g in GRIDS:
        case = a.cases / f"vof_{g}"
        if not (case / "postProcessing").is_dir():
            continue
        c = coefficients(case, a.window)
        histories[g] = c.pop("history")
        c.update(base_cell_m=bases[g], cells=mesh_cells(case), wall_s=wall_time(case),
                 ranks=int((case / "run_env.txt").read_text().split("ranks=")[1].split()[0]))
        results[g] = c
    record = {"reference": ref, "efd": {"case_1_1a": jr.CASE_1_1A, "form_factor": jr.FORM_FACTOR_EFD},
              "sources": jr.SOURCES, "access_date": jr.ACCESS_DATE, "grids": results}
    if all(g in results for g in GRIDS):
        record["gci"] = gci_table(results)
    db = a.cases / "double_body"
    if (db / "postProcessing").is_dir():
        c = coefficients(db, min(a.window, 500))
        histories["double_body"] = c.pop("history")
        cf0 = jr.ittc57_cf(jr.CONDITION["reynolds"])
        c.update(cf0=cf0, one_plus_k=c["ct"] / cf0, cells=mesh_cells(db), wall_s=wall_time(db))
        record["double_body"] = c
    # wake
    spiv = load_spiv(a.spiv)
    record["wake_efd"] = disk_wake(spiv[:, 0], spiv[:, 1], spiv[:, 2])
    for g in GRIDS:
        s = a.cases / f"vof_{g}" / "wake_s4.npz"
        if s.is_file():
            w = np.load(s)
            record.setdefault("wake_cfd", {})[g] = disk_wake(w["y"], w["z"], w["u"])
    jbc_plots.write_all(a.out, record, histories, spiv, a.cases)
    (a.out / "jbc_results.json").write_text(json.dumps(record, indent=1, default=float) + "\n")
    print(json.dumps({k: v for k, v in record.items() if k not in ("sources",)}, indent=1, default=float)[:6000])
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
