"""Reduce the JBC runs to the comparison table, GCI, form factor and wake.

    uv run --no-project --python 3.11 --no-sources --with 'wkhtmltopdf==0.2' --with-editable '.[test]' \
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
import re
from pathlib import Path

import numpy as np

from digitalmodel.solvers.openfoam import jbc_reference as jr
from digitalmodel.solvers.openfoam.grid_convergence import GridConvergenceError, grid_convergence

# Celik, Ghia, Roache, Freitas, Coleman, Raad (2008), "Procedure for
# estimation and reporting of uncertainty due to discretization in CFD
# applications", J. Fluids Eng. 130(7), 078001.

_trapezoid = getattr(np, "trapezoid", None) or np.trapz

WINDOW = 2000
#: Self-propulsion restarts from a settled towed solution: shorter declared window.
SP_WINDOW = 1000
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
        out[f"{name}_window_change_pct"] = (float(100 * (last[:, k].mean() - prev[:, k].mean()) / last[:, k].mean())
                                            if len(prev) == window else None)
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


def self_propulsion(case: Path, towed: dict, window: int) -> dict:
    """Thrust deduction, towing force and an actuator-disk effective wake.

    t = (R_T(SP) - R_T) / T with R_T from the towed run on the same grid. The
    effective wake uses momentum theory for the prescribed-thrust disk: the
    zone-averaged axial velocity V is the inflow plus half the far-wake
    increment, so V_A = V - T / (2 rho A V), A the full disk area.
    """
    rec = json.loads((case / "self_propulsion.json").read_text())
    thrust = rec["thrust_full_n"]
    c = coefficients(case, window)
    q_s = 0.5 * jr.CONDITION["density_kg_m3"] * jr.CONDITION["velocity_m_s"] ** 2 * jr.HULL["wetted_surface_m2"]
    r_sp, r_tow = c["ct"] * q_s, towed["ct"] * q_s
    out = {**c, "thrust_n": thrust, "r_sp_n": r_sp, "r_tow_n": r_tow,
           "t": (r_sp - r_tow) / thrust, "tow_force_n": r_sp - thrust}
    files = sorted(case.glob("postProcessing/propellerInflow/*/volFieldValue.dat"),
                   key=lambda p: float(p.parent.name))
    rows = []
    for f in files:
        for line in f.read_text().splitlines():
            if line.startswith("#") or not line.strip():
                continue
            v = line.replace("(", " ").replace(")", " ").split()
            rows.append((float(v[0]), -float(v[1])))
    if rows:
        tail = np.array(rows)[-max(1, window // 10):, 1]
        v_disk = float(tail.mean())
        area = math.pi * (jr.PROPELLER["diameter_m"] / 2) ** 2
        v_a = v_disk - thrust / (2 * jr.CONDITION["density_kg_m3"] * area * v_disk)
        out.update(v_disk_m_s=v_disk, v_a_m_s=v_a, w_t_estimate=1 - v_a / jr.CONDITION["velocity_m_s"])
    else:
        out.update(v_disk_m_s=None, v_a_m_s=None, w_t_estimate=None)
    return out


def run_manifest(cases: Path) -> dict:
    """Hardware, OpenFOAM version, cells, ranks and wall time per case."""
    out = {}
    for case in sorted(p for p in cases.iterdir() if (p / "run_env.txt").is_file()):
        env_text = (case / "run_env.txt").read_text()
        stages = wall_time(case)
        run_ranks = int(env_text.split("ranks=")[1].split()[0])
        # Solver segments are "<solver>" (ranks from run_env) or "<solver>.np<N>"
        # when a run was continued on a different rank count.
        segments = []
        for key, sec in stages.items():
            m = re.fullmatch(r"(\w+Foam)(?:\.np(\d+))?", key)
            if m:
                segments.append({"stage": key, "seconds": sec, "ranks": int(m.group(2) or run_ranks)})
        solve_s = sum(s["seconds"] for s in segments) or None
        out[case.name] = {"run_env": env_text.strip().splitlines(), "cells": mesh_cells(case),
                          "checkmesh": (case / "CHECKMESH_VERDICT").read_text().strip()
                          if (case / "CHECKMESH_VERDICT").is_file() else None,
                          "mesh_wall_s": sum(v for k, v in stages.items()
                                             if not any(k == s["stage"] for s in segments)
                                             and k not in ("decomposePar", "renumberMesh")),
                          "solve_wall_s": solve_s, "solve_segments": segments,
                          "solve_core_hours": sum(s["seconds"] * s["ranks"] for s in segments) / 3600
                          if segments else None,
                          "stages_s": stages}
    return out


def gci_table(results: dict) -> dict:
    """Celik et al. (2008) three-grid GCI with h = (V / N)^(1/3).

    The domain volume is the same on all three grids, so the ratios follow the
    cell counts; the nominal base-cell ratio (sqrt 2) is recorded alongside.
    """
    out = {}
    h = [results[g]["h_celik_m"] for g in GRIDS]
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


def disk_wake(y: np.ndarray, z: np.ndarray, u: np.ndarray, mirror: bool) -> dict:
    """Circumferential means and the nominal wake fraction, in Lpp units.

    ``mirror`` reflects a one-sided (half-domain) sample about y = 0; the
    measured plane already spans both sides and is used as it is.
    """
    r_prop = jr.PROPELLER["diameter_m"] / 2 / jr.HULL["lpp_m"]
    centre = (0.0, -jr.PROPELLER["z_below_wl_lpp"])
    if mirror:
        on_axis = np.isclose(y, 0.0)
        yy = np.concatenate([np.abs(y), -np.abs(y[~on_axis])])
        zz, uu = np.concatenate([z, z[~on_axis]]), np.concatenate([u, u[~on_axis]])
    else:
        yy, zz, uu = y, z, u
    means = jr.circumferential_mean(yy, zz, uu, centre, RADII * r_prop)
    ok = np.isfinite(means)
    r = RADII[ok]
    area_mean = _trapezoid(means[ok] * r, r) / _trapezoid(r, r)
    return {"r_over_R": RADII.tolist(), "u_mean": means.tolist(), "wn": float(1 - area_mean),
            "r_range": [float(r.min()), float(r.max())]}


def _pct(s, d):
    return f"{jr.percent_difference(s, d):+.1f}" if s is not None and d else "n/a"


def _gci(record, name):
    g = record.get("gci", {}).get(name, {})
    if "gci_fine_pct" in g:
        tag = "" if g.get("monotone") else " (oscillatory)"
        return f"{g['gci_fine_pct']:.2f}{tag}"
    return "not established" if g else "n/a"


def tables(record: dict) -> str:
    """Markdown tables written from the record, so no number is retyped."""
    ref, grids = record["reference"], record.get("grids", {})
    best = next((g for g in GRIDS if g in grids), None)
    rows = ["| Quantity | Computed (" + (best or "-") + " grid) | Reference | Reference source | Difference % | GCI fine % |",
            "|---|---|---|---|---|---|"]
    for name, label, refv, src in (
            ("ct", "CT x 10^3", ref["ct"], "EFD, case 1.1a (NMRI)"),
            ("cf", "CF x 10^3", ref["cf0"], "ITTC-57 line at Re 7.46e6 (derived)"),
            ("cp", "CP x 10^3", ref["cr"], "CT(EFD) - CF0 (derived)")):
        val = grids[best][name] if best else None
        rows.append(f"| {label} | {1e3 * val:.3f} | {1e3 * refv:.3f} | {src} | {_pct(val, refv)} | {_gci(record, name)} |"
                    if val is not None else f"| {label} | not run | {1e3 * refv:.3f} | {src} | n/a | n/a |")
    db = record.get("double_body")
    if db:
        rows.append(f"| 1 + k | {db['one_plus_k']:.3f} | {jr.FORM_FACTOR_EFD:.3f} | NMRI test data (Hirata 2015) | "
                    f"{_pct(db['one_plus_k'], jr.FORM_FACTOR_EFD)} | single grid |")
    we, wc = record.get("wake_efd"), record.get("wake_cfd", {})
    wbest = next((g for g in GRIDS if g in wc), None)
    if we:
        val = wc[wbest]["wn"] if wbest else None
        rows.append(f"| nominal wake wn, S4, r/R 0.2-1.0 | {val:.3f} |" if val is not None else "| nominal wake wn, S4 | not run |")
        rows[-1] += f" {we['wn']:.3f} | SPIV case 1.3a (NMRI), same reduction | {_pct(val, we['wn'])} | n/a |"
    sp = record.get("self_propulsion")
    if sp:
        d = jr.derived_self_propulsion()
        rows.append(f"| thrust deduction t | {sp['t']:.3f} | {d['t']:.3f} | case 1.5a EFD, derived | {_pct(sp['t'], d['t'])} | single grid |")
        rows.append(f"| towing force R_T(SP) - T, N | {sp['tow_force_n']:.2f} | {jr.CASE_1_5A['sfc_n']:.2f} | case 1.5a SFC | "
                    f"{_pct(sp['tow_force_n'], jr.CASE_1_5A['sfc_n'])} | single grid |")
        if sp.get("w_t_estimate") is not None:
            rows.append(f"| effective wake wT (actuator-disk estimate) | {sp['w_t_estimate']:.3f} | {d['w_t']:.3f} | "
                        f"case 1.5a EFD, thrust identity | {_pct(sp['w_t_estimate'], d['w_t'])} | single grid |")
    out = ["\n".join(rows), ""]
    cost = ["| Case | Cells | Ranks | Iterations | Mesh wall s | Solve wall s | s per iteration | Solve core-hours |",
            "|---|---|---|---|---|---|---|---|"]
    for name, m in record.get("run_manifest", {}).items():
        it = None
        if name.startswith("vof_") and name[4:] in grids:
            it = grids[name[4:]]["iterations"]
        elif name == "double_body" and db:
            it = db["iterations"]
        elif name == "self_propulsion" and sp:
            it = sp["iterations"]
        segs = m.get("solve_segments") or []
        ranks = "+".join(str(s["ranks"]) for s in segs) or m["run_env"][2].split("ranks=")[1].split()[0]
        sw = m["solve_wall_s"]
        per = f"{sw / it:.2f}" if sw and it and len(segs) == 1 else ("mixed" if len(segs) > 1 else "n/a")
        ch = f"{m['solve_core_hours']:.1f}" if m.get("solve_core_hours") else "running"
        cells = f"{m['cells']:,}" if m['cells'] else 'meshing'
        cost.append(f"| {name} | {cells} | {ranks} | {it if it else 'n/a'} | {m['mesh_wall_s']} | "
                    f"{sw if sw else 'running'} | {per} | {ch} |")
    out.append("\n".join(cost))
    return "\n".join(out) + "\n"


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
        volume = json.loads((case / "case_provenance.json").read_text())["domain"]["volume_m3"]
        cells = mesh_cells(case)
        c.update(base_cell_m=bases[g], cells=cells, domain_volume_m3=volume,
                 h_celik_m=(volume / cells) ** (1.0 / 3.0), wall_s=wall_time(case),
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
    sp_case = a.cases / "self_propulsion"
    sp_grid = (json.loads((sp_case / "self_propulsion.json").read_text())["towed_case"].rsplit("vof_", 1)[-1]
               if (sp_case / "self_propulsion.json").is_file() else None)
    if (sp_case / "postProcessing" / "forces").is_dir() and sp_grid in results:
        record["self_propulsion"] = self_propulsion(sp_case, results[sp_grid], SP_WINDOW)
        record["self_propulsion"]["grid"] = sp_grid
        histories["self_propulsion"] = record["self_propulsion"].pop("history")
    # wake
    spiv = load_spiv(a.spiv)
    record["wake_efd"] = disk_wake(spiv[:, 0], spiv[:, 1], spiv[:, 2], mirror=False)
    for g in (*GRIDS, "double_body"):
        s = a.cases / (g if g == "double_body" else f"vof_{g}") / "wake_s4.npz"
        if s.is_file():
            w = np.load(s)
            record.setdefault("wake_cfd", {})[g] = disk_wake(w["y"], w["z"], w["u"], mirror=True)
    record["run_manifest"] = run_manifest(a.cases)
    jbc_plots.write_all(a.out, record, histories, spiv, a.cases)
    (a.out / "jbc_tables.md").write_text(tables(record))
    (a.out / "jbc_results.json").write_text(json.dumps(record, indent=1, default=float) + "\n")
    print(json.dumps({k: v for k, v in record.items() if k not in ("sources",)}, indent=1, default=float)[:6000])
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
