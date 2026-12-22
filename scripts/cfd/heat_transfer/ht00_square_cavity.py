"""HT-00: laminar natural convection in a differentially heated square cavity.

Reproduces the bench mark solution of de Vahl Davis (1983), Table V, at
Ra = 1e3, 1e4, 1e5 and 1e6 (Pr = 0.71) on three grids with OpenFOAM v2606
(buoyantBoussinesqSimpleFoam, steady, laminar, 2-D). Inputs and reference
values come from ``docs/domains/cfd/runs/ht-00-square-cavity/case.yaml``.

usage: ht00_square_cavity.py all    [--ra 1e3 ...] [--grid coarse ...] [--jobs 4] [--root DIR]
       ht00_square_cavity.py run    [same options]
       ht00_square_cavity.py reduce [--root DIR]

``run`` builds, meshes and solves each case; ``reduce`` reads the final fields
and writes results.json and results.md beside case.yaml. Raw fields stay in
``--root`` (default ~/ws/_runs/cfd/ht-00) and are not in git.

Post-processing works on the cell values of the final iteration only (C, V,
T, U). The single block is ordered x fastest, so the fields reshape to
(rows, columns) = (y, x):

* wall Nusselt number: one-sided second-order gradient from the wall value and
  the first two cell centres, integrated over the wall with the cell heights;
* u_max on x = L/2: mean of the two columns either side of the mid-line (the
  grading is symmetric, so they are equidistant), peak and position from a
  parabola through the largest cell value and its neighbours;
* v_max on y = L/2: the same with the two middle rows.
Velocities are scaled by alpha/L, positions by L.
"""

from __future__ import annotations

import argparse
import json
import math
import re
import signal
import subprocess
import time
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path

import numpy as np
import yaml

import htlib as ht

DOC = ht.RUNS_DOC / "ht-00-square-cavity"
SOLVER = "buoyantBoussinesqSimpleFoam"
WALLS = ("hot", "cold", "floor", "ceiling")
QUANTITIES = ("Nu_0", "u_max", "y_umax", "v_max", "x_vmax")


def load() -> dict:
    cfg = yaml.safe_load((DOC / "case.yaml").read_text(encoding="utf-8"))
    # YAML 1.1 reads 1.0e3 (no exponent sign) as text.
    cfg["rayleigh"] = [float(r) for r in cfg["rayleigh"]]
    cfg["residual_control"] = {k: float(v) for k, v in cfg["residual_control"].items()}
    cfg["beta"] = float(cfg["beta"])
    return cfg


def ra_key(ra: float) -> str:
    return f"1e{round(math.log10(ra))}"


def physics(cfg: dict, ra: float) -> dict:
    """Kinematic viscosity and diffusivity that give ``ra`` exactly."""
    g, beta, dt, length, pr = cfg["gravity"], cfg["beta"], cfg["delta_t_k"], cfg["length_m"], cfg["prandtl"]
    nu = math.sqrt(g * beta * dt * length**3 * pr / ra)
    return {"nu": nu, "alpha": nu / pr, "t_hot": cfg["t_ref_k"] + 0.5 * dt, "t_cold": cfg["t_ref_k"] - 0.5 * dt}


def both_ends(ratio: float) -> str:
    """blockMesh grading refined towards both ends; ratio is middle cell over end cell."""
    return f"((0.5 0.5 {ratio:.10g}) (0.5 0.5 {1 / ratio:.10g}))"


# ------------------------------------------------------------------ build ---
def build(case: Path, cfg: dict, ra: float, n: int) -> dict:
    """Write a complete case for one Rayleigh number and grid."""
    ph = physics(cfg, ra)
    length, d = cfg["length_m"], cfg["depth_m"]
    sysd, con, zero = case / "system", case / "constant", case / "0"
    g = both_ends(cfg["middle_to_wall_cell_ratio"])
    ht.write_dict(sysd / "blockMeshDict", {
        "scale": 1,
        "vertices": f"((0 0 0) ({length} 0 0) ({length} {length} 0) (0 {length} 0) "
                    f"(0 0 {d}) ({length} 0 {d}) ({length} {length} {d}) (0 {length} {d}))",
        "blocks": f"(hex (0 1 2 3 4 5 6 7) ({n} {n} 1) simpleGrading ({g} {g} 1))",
        "boundary": "(hot {type wall; faces ((0 4 7 3));} cold {type wall; faces ((1 2 6 5));} "
                    "floor {type wall; faces ((0 1 5 4));} ceiling {type wall; faces ((3 7 6 2));} "
                    "frontAndBack {type empty; faces ((0 3 2 1) (4 5 6 7));})"})

    def bf(values: dict[str, dict]) -> dict:
        return {**values, "frontAndBack": {"type": "empty"}}

    ht.write_field(zero / "T", "scalar", "[0 0 0 1 0 0 0]", f"uniform {cfg['t_ref_k']}", bf({
        "hot": {"type": "fixedValue", "value": f"uniform {ph['t_hot']}"},
        "cold": {"type": "fixedValue", "value": f"uniform {ph['t_cold']}"},
        "floor": {"type": "zeroGradient"}, "ceiling": {"type": "zeroGradient"}}))
    ht.write_field(zero / "U", "vector", "[0 1 -1 0 0 0 0]", "uniform (0 0 0)",
                   bf({w: {"type": "noSlip"} for w in WALLS}))
    ht.write_field(zero / "p_rgh", "scalar", "[0 2 -2 0 0 0 0]", "uniform 0",
                   bf({w: {"type": "fixedFluxPressure", "value": "uniform 0"} for w in WALLS}))
    ht.write_field(zero / "p", "scalar", "[0 2 -2 0 0 0 0]", "uniform 0",
                   bf({w: {"type": "calculated", "value": "uniform 0"} for w in WALLS}))
    ht.write_field(zero / "alphat", "scalar", "[0 2 -1 0 0 0 0]", "uniform 0",
                   bf({w: {"type": "calculated", "value": "uniform 0"} for w in WALLS}))

    ht.write_dict(con / "transportProperties", {
        "transportModel": "Newtonian", "nu": ph["nu"], "beta": cfg["beta"], "TRef": cfg["t_ref_k"],
        "Pr": cfg["prandtl"], "Prt": 0.85})
    ht.write_dict(con / "turbulenceProperties", {"simulationType": "laminar"})
    ht.write_dict(con / "g", {"dimensions": "[0 1 -2 0 0 0 0]", "value": f"(0 {-cfg['gravity']} 0)"},
                  "uniformDimensionedVectorField")

    end = cfg["max_iterations"]
    ht.write_dict(sysd / "controlDict", {
        "application": SOLVER, "startFrom": "startTime", "startTime": 0, "stopAt": "endTime",
        "endTime": end, "deltaT": 1, "writeControl": "timeStep", "writeInterval": end, "purgeWrite": 0,
        "writeFormat": "ascii", "writePrecision": 12, "timeFormat": "general", "runTimeModifiable": "false",
        "functions": {
            "cellCentres": {"type": "writeCellCentres", "libs": "(fieldFunctionObjects)", "writeControl": "writeTime"},
            "cellVolumes": {"type": "writeCellVolumes", "libs": "(fieldFunctionObjects)", "writeControl": "writeTime"},
        },
        # run_one sends this signal at the time limit: the solver writes the fields and stops.
        "OptimisationSwitches": {"stopAtWriteNowSignal": int(signal.SIGUSR1)}})
    ht.write_dict(sysd / "fvSchemes", {
        "ddtSchemes": {"default": "steadyState"}, "gradSchemes": {"default": "Gauss linear"},
        "divSchemes": {"default": "none", "div(phi,U)": "bounded Gauss linearUpwind grad(U)",
                       "div(phi,T)": "bounded Gauss linearUpwind grad(T)",
                       "div((nuEff*dev2(T(grad(U)))))": "Gauss linear"},
        "laplacianSchemes": {"default": "Gauss linear corrected"}, "interpolationSchemes": {"default": "linear"},
        "snGradSchemes": {"default": "corrected"}})
    relax, res = cfg["relaxation"], cfg["residual_control"]
    ht.write_dict(sysd / "fvSolution", {
        "solvers": {"p_rgh": {"solver": "GAMG", "smoother": "DIC", "tolerance": 1e-12, "relTol": 0.01},
                    '"(U|T)"': {"solver": "PBiCGStab", "preconditioner": "DILU", "tolerance": 1e-14, "relTol": 0.1}},
        "SIMPLE": {"momentumPredictor": "yes", "consistent": "yes", "nNonOrthogonalCorrectors": 0,
                   "pRefCell": 0, "pRefValue": 0, "residualControl": dict(res)},
        "relaxationFactors": {"fields": {"p_rgh": relax["p_rgh"]},
                              "equations": {"U": relax["U"], "T": relax["T"]}}})
    setup = {"ra": ra, "cells_per_side": n, "prandtl": cfg["prandtl"], **ph}
    (case / "case_setup.json").write_text(json.dumps(setup, indent=2) + "\n", encoding="utf-8")
    return setup


def case_dir(root: Path, ra: float, grid: str) -> Path:
    return root / f"ra{ra_key(ra)}_{grid}"


def run_one(root: Path, cfg: dict, env: dict, ra: float, grid: str) -> dict:
    case = case_dir(root, ra, grid)
    ht.fresh(case)
    n = cfg["grids"][grid]
    build(case, cfg, ra, n)
    ht.sh(case, env, "blockMesh", ["blockMesh"])
    ht.sh(case, env, "checkMesh", ["checkMesh"])
    start = time.monotonic()
    stopped = False
    with open(case / f"log.{SOLVER}", "w", encoding="utf-8") as log:
        proc = subprocess.Popen([SOLVER], cwd=case, env=env, stdout=log, stderr=subprocess.STDOUT)
        try:
            proc.wait(timeout=cfg["time_limit_s"])
        except subprocess.TimeoutExpired:
            stopped = True
            proc.send_signal(signal.SIGUSR1)
            proc.wait(timeout=300)
    seconds = time.monotonic() - start
    if proc.returncode and not stopped:
        raise RuntimeError(f"{SOLVER} failed in {case.name}")
    it = iterations(case / f"log.{SOLVER}")
    record = ht.manifest(case, env, SOLVER, 1, [1, 1, 1], seconds, it["iterations"], n * n)
    record |= it | {"stopped_at_time_limit": stopped, "mesh": ht.mesh_quality(case / "log.checkMesh")}
    (case / "manifest.json").write_text(json.dumps(record, indent=2) + "\n", encoding="utf-8")
    print(f"{case.name}: {it['iterations']} iterations, converged={it['converged']}, {seconds:.1f} s", flush=True)
    return record


def iterations(log: Path) -> dict:
    text = log.read_text(encoding="utf-8", errors="replace")
    m = re.search(r"SIMPLE solution converged in (\d+) iterations", text)
    last = re.findall(r"^Time = (\d+)", text, re.M)
    return {"converged": bool(m), "iterations": int(m.group(1)) if m else int(last[-1]) if last else 0,
            "final_residuals": ht.final_residuals(log)}


# ------------------------------------------------------------------- read ---
def read_internal(path: Path) -> np.ndarray:
    """internalField of an ASCII OpenFOAM field: (n,) for scalars, (n, 3) for vectors."""
    text = Path(path).read_text(encoding="utf-8", errors="replace")
    m = re.search(r"internalField\s+nonuniform\s+List<(scalar|vector)>\s*(\d+)\s*\(", text)
    if not m:
        raise ValueError(f"{path}: no nonuniform internalField")
    kind, count = m.group(1), int(m.group(2))
    body = text[m.end():]
    if kind == "scalar":
        values = np.array(body[:body.index(")")].split(), dtype=float)
    else:
        rows = re.findall(r"\(([^()]*)\)", body[:body.index("\n)")])
        values = np.array([r.split() for r in rows[:count]], dtype=float)
    if len(values) != count:
        raise ValueError(f"{path}: {len(values)} values, header says {count}")
    return values


def latest_time(case: Path) -> Path:
    times = [p for p in Path(case).iterdir() if p.is_dir() and re.fullmatch(r"\d+(\.\d+)?", p.name) and p.name != "0"]
    if not times:
        raise FileNotFoundError(f"{case}: no solution written")
    return max(times, key=lambda p: float(p.name))


def load_fields(tdir: Path, n: int) -> dict[str, np.ndarray]:
    """Cell fields of the final iteration as (rows, columns) = (y, x) arrays."""
    c, u = read_internal(tdir / "C"), read_internal(tdir / "U")
    out = {"x": c[:, 0], "y": c[:, 1], "V": read_internal(tdir / "V"), "T": read_internal(tdir / "T"),
           "u": u[:, 0], "v": u[:, 1]}
    out = {k: a.reshape(n, n) for k, a in out.items()}
    if not (np.all(np.diff(out["x"][0]) > 0) and np.all(np.diff(out["y"][:, 0]) > 0)):
        raise ValueError("cells are not ordered x fastest on a single block")
    return out


def wall_gradient(t_wall: float, d1: np.ndarray, t1: np.ndarray, d2: np.ndarray, t2: np.ndarray) -> np.ndarray:
    """dT/dd at the wall (d = distance from the wall) from a parabola through the wall and two cells."""
    return ((t1 - t_wall) * d2**2 - (t2 - t_wall) * d1**2) / (d1 * d2 * (d2 - d1))


def peak(pos: np.ndarray, val: np.ndarray, sign: float = 1.0) -> tuple[float, float]:
    """Largest value of ``sign * val`` and its position, from a parabola through the top three points."""
    s = sign * val
    i = int(np.clip(np.argmax(s), 1, len(s) - 2))
    a, b, c = np.polyfit(pos[i - 1:i + 2], s[i - 1:i + 2], 2)
    if a >= 0:
        return float(pos[i]), float(s[i])
    x = -b / (2 * a)
    return float(x), float(a * x * x + b * x + c)


def reduce_fields(f: dict[str, np.ndarray], length: float, delta_t: float, alpha: float,
                  t_hot: float, t_cold: float) -> dict:
    """The benchmark quantities from the cell fields of one run."""
    n = f["T"].shape[1]
    # Cell heights of the wall column: every cell there has the same width and depth,
    # so the heights are the volumes scaled to sum to L.
    dy = f["V"][:, 0] * length / f["V"][:, 0].sum()
    # Hot wall at x = 0: heat leaves the wall, dT/dx < 0.
    g_hot = wall_gradient(t_hot, f["x"][:, 0], f["T"][:, 0], f["x"][:, 1], f["T"][:, 1])
    nu_hot = -g_hot * length / delta_t
    d1, d2 = length - f["x"][:, -1], length - f["x"][:, -2]
    nu_cold = wall_gradient(t_cold, d1, f["T"][:, -1], d2, f["T"][:, -2]) * length / delta_t
    nu0, nu1 = float(np.sum(nu_hot * dy) / length), float(np.sum(nu_cold * dy) / length)
    scale = length / alpha
    m = n // 2
    u_mid = 0.5 * (f["u"][:, m - 1] + f["u"][:, m]) * scale
    v_mid = 0.5 * (f["v"][m - 1, :] + f["v"][m, :]) * scale
    y_u, u_max = peak(f["y"][:, m] / length, u_mid)
    x_v, v_max = peak(f["x"][m, :] / length, v_mid)
    i_max = int(np.argmax(nu_hot))
    return {"Nu_0": nu0, "Nu_cold": nu1, "heat_balance_pct": 100 * (nu0 - nu1) / nu0,
            "u_max": u_max, "y_umax": y_u, "v_max": v_max, "x_vmax": x_v,
            "Nu_local_max": float(nu_hot[i_max]), "y_Nu_local_max": float(f["y"][i_max, 0] / length),
            "first_cell_from_wall": float(f["x"][0, 0] / length)}


def reduce_case(case: Path, cfg: dict) -> dict:
    setup = json.loads((case / "case_setup.json").read_text(encoding="utf-8"))
    n = setup["cells_per_side"]
    out = reduce_fields(load_fields(latest_time(case), n), cfg["length_m"], cfg["delta_t_k"], setup["alpha"],
                        setup["t_hot"], setup["t_cold"])
    return {"cells_per_side": n, **out}


# ----------------------------------------------------------------- report ---
def pct(value: float, ref: float) -> float:
    return 100 * (value - ref) / ref


def compare(cfg: dict, results: dict) -> dict:
    """Fine-grid values against Table V, the grid uncertainty and the ASME V&V 20 test.

    Values: E = S - D (simulation minus reference), u_num from the three grids
    (``htlib.gci``: GCI with factor 1.25 and order capped at 2 when monotone,
    otherwise three times the spread), u_D the paper's own error estimate
    (Table VII), u_val = sqrt(u_num^2 + u_D^2). |E| <= u_val means the
    difference is within the combined uncertainty. Positions are compared in
    units of L; their u_D is the larger of the Table VII error times the value
    and half the last printed digit.
    """
    out = {}
    grids = list(cfg["grids"])
    for key, ref in cfg["reference"]["values"].items():
        runs = results.get(key, {})
        if set(grids) - set(runs):
            continue
        u_d = cfg["reference"]["stated_error_pct"][key]
        cells = [runs[g]["cells_per_side"] ** 2 for g in grids]
        row = {}
        for q in QUANTITIES:
            values = [runs[g][q] for g in grids]
            study = ht.gci(cells, values, dim=2, length=cfg["length_m"])
            fine = runs[grids[-1]][q]
            r = {"reference": ref[q], "fine": fine, "diff_fine_pct": pct(fine, ref[q]), "gci": study}
            if study.get("status") == "monotone":
                r["diff_extrapolated_pct"] = pct(study["extrapolated"], ref[q])
            if q.startswith(("x_", "y_")):
                r["diff_abs"] = fine - ref[q]
                r["u_num_abs"] = study["uncertainty_pct"] / 100 * abs(fine)
                dec = cfg["reference"]["position_decimals"][key]
                dec = dec[q] if isinstance(dec, dict) else dec
                r["u_ref_abs"] = max(u_d / 100 * ref[q], 0.5 * 10.0**-dec)
                r["u_val_abs"] = math.hypot(r["u_num_abs"], r["u_ref_abs"])
                r["within_u_val"] = abs(r["diff_abs"]) <= r["u_val_abs"]
            else:
                r["u_num_pct"] = study["uncertainty_pct"]
                r["u_ref_pct"] = u_d
                r["u_val_pct"] = math.hypot(r["u_num_pct"], u_d)
                r["within_u_val"] = abs(r["diff_fine_pct"]) <= r["u_val_pct"]
            row[q] = r
        nu = row["Nu_0"]
        row["Nu_bar"] = {"reference": ref["Nu_bar"], "fine": nu["fine"], "diff_fine_pct": pct(nu["fine"], ref["Nu_bar"]),
                         "u_val_pct": nu["u_val_pct"],
                         "within_u_val": abs(pct(nu["fine"], ref["Nu_bar"])) <= nu["u_val_pct"]}
        second = cfg.get("second_source", {}).get("Nu", {})
        if key in second:
            g = nu["gci"]
            row["Nu_second_source"] = {"reference": second[key], "fine": nu["fine"],
                                       "diff_fine_pct": pct(nu["fine"], second[key])}
            if g.get("status") == "monotone":
                row["Nu_second_source"]["diff_extrapolated_pct"] = pct(g["extrapolated"], second[key])
        out[key] = row
    return out


LABEL = {"Nu_0": "Nu_0, hot wall mean", "Nu_bar": "Nu_0 against Nu-bar", "u_max": "u_max on x = 0.5",
         "y_umax": "y of u_max", "v_max": "v_max on y = 0.5", "x_vmax": "x of v_max"}


def _gci_text(g: dict) -> str:
    if g.get("status") == "monotone":
        return f"monotone, p = {g['observed_order']:.2f}, GCI {g['gci_fine_pct']:.3f} %"
    if g.get("status") == "oscillatory":
        return f"oscillatory (p = {g['observed_order']:.2f} not used)"
    return "no order (differences change sign or vanish)"


def markdown(cfg: dict, results: dict, table: dict) -> str:
    grids = list(cfg["grids"])
    yes = {True: "yes", False: "**no**"}
    lines = ["# HT-00 results (generated by `ht00_square_cavity.py reduce`)", "",
             "| Ra | Quantity | de Vahl Davis (1983) | This work, fine grid | E | Three-grid result "
             "| u_num | u_D | u_val | abs(E) <= u_val |",
             "|---|---|---:|---:|---:|---|---:|---:|---:|---|"]
    for key, row in table.items():
        for q in ("Nu_0", "Nu_bar", "u_max", "y_umax", "v_max", "x_vmax"):
            r = row[q]
            if q == "Nu_bar":
                lines.append(f"| {key} | {LABEL[q]} | {r['reference']:g} | {r['fine']:.4f} | {r['diff_fine_pct']:+.2f} % "
                             f"| as above | | | {r['u_val_pct']:.3f} % | {yes[r['within_u_val']]} |")
            elif "diff_abs" in r:
                lines.append(f"| {key} | {LABEL[q]} | {r['reference']:g} | {r['fine']:.4f} | {r['diff_abs']:+.4f} "
                             f"| {_gci_text(r['gci'])} | {r['u_num_abs']:.4f} | {r['u_ref_abs']:.4f} "
                             f"| {r['u_val_abs']:.4f} | {yes[r['within_u_val']]} |")
            else:
                lines.append(f"| {key} | {LABEL[q]} | {r['reference']:g} | {r['fine']:.4f} | {r['diff_fine_pct']:+.2f} % "
                             f"| {_gci_text(r['gci'])} | {r['u_num_pct']:.3f} % | {r['u_ref_pct']:.1f} % "
                             f"| {r['u_val_pct']:.3f} % | {yes[r['within_u_val']]} |")
    lines += ["", "Table A. Fine grid (160 x 160) against Table V of the paper. E = this work minus reference, "
              "in % for values and in units of L for positions. u_num: three-grid numerical uncertainty "
              "(GCI, factor 1.25, order capped at 2; three times the spread when no order is observed). "
              "u_D: the paper's estimated error (Table VII); for positions the larger of that share of the value "
              "and half the last printed digit. u_val = sqrt(u_num^2 + u_D^2) (ASME V&V 20).", "",
              "| Ra | Hortmann et al. (1990) Nu | This work, fine grid | Difference | This work, extrapolated "
              "| Difference |", "|---|---:|---:|---:|---:|---:|"]
    for key, row in table.items():
        r = row.get("Nu_second_source")
        if r:
            ext = row["Nu_0"]["gci"].get("extrapolated")
            ext_txt = f"{ext:.4f} | {r['diff_extrapolated_pct']:+.2f} %" if "diff_extrapolated_pct" in r else "n/a | n/a"
            lines.append(f"| {key} | {r['reference']:g} | {r['fine']:.4f} | {r['diff_fine_pct']:+.2f} % | {ext_txt} |")
    lines += ["", "Table B. Mean Nusselt number against the second source (Hortmann et al. 1990, as tabulated "
              "by Gjesdal et al. 2003, Table 1).", "",
              "| Ra | Grid | Cells | Iterations | Converged | Solver wall time (s) | Nu_0 | Nu cold wall | "
              "Heat balance | u_max | y | v_max | x |",
              "|---|---|---:|---:|---|---:|---:|---:|---:|---:|---:|---:|---:|"]
    for key, runs in results.items():
        for g in grids:
            if g not in runs:
                continue
            r, m = runs[g], runs[g]["manifest"]
            lines.append(f"| {key} | {g} | {m['cells']} | {m['iterations']} | {m['converged']} | "
                         f"{m['solver_wall_s']:.1f} | {r['Nu_0']:.4f} | {r['Nu_cold']:.4f} | "
                         f"{r['heat_balance_pct']:+.3f} % | {r['u_max']:.3f} | {r['y_umax']:.4f} | "
                         f"{r['v_max']:.3f} | {r['x_vmax']:.4f} |")
    lines += ["", "Table C. Every run: one core per run, four runs at a time.", ""]
    return "\n".join(lines)


def collect(root: Path, cfg: dict) -> dict:
    results: dict = {}
    for ra in cfg["rayleigh"]:
        for grid in cfg["grids"]:
            case = case_dir(root, ra, grid)
            if not (case / "manifest.json").is_file():
                continue
            row = reduce_case(case, cfg)
            row["manifest"] = json.loads((case / "manifest.json").read_text(encoding="utf-8"))
            results.setdefault(ra_key(ra), {})[grid] = row
    return results


def reduce(root: Path, cfg: dict) -> dict:
    results = collect(root, cfg)
    table = compare(cfg, results)
    ht.write_json(DOC / "results.json", {"case": cfg["id"], "reference": cfg["reference"]["source"].strip(),
                                         "comparison": table, "runs": results})
    (DOC / "results.md").write_text(markdown(cfg, results, table), encoding="utf-8")
    return table


def main() -> None:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("action", choices=["run", "reduce", "all"])
    ap.add_argument("--ra", nargs="*", type=float)
    ap.add_argument("--grid", nargs="*")
    ap.add_argument("--jobs", type=int, default=4, help="cases solved at the same time, one core each")
    ap.add_argument("--root", type=Path, default=ht.DEFAULT_RUN_ROOT / "ht-00")
    a = ap.parse_args()
    cfg = load()
    if a.action in ("run", "all"):
        env = ht.foam_env()
        todo = [(ra, g) for ra in (a.ra or cfg["rayleigh"]) for g in (a.grid or cfg["grids"])]
        a.root.mkdir(parents=True, exist_ok=True)
        # Largest cases first so that the pool finishes together.
        todo.sort(key=lambda t: (-cfg["grids"][t[1]], -t[0]))
        with ThreadPoolExecutor(max_workers=max(1, min(a.jobs, ht.MAX_RANKS))) as pool:
            for job in [pool.submit(run_one, a.root, cfg, env, ra, g) for ra, g in todo]:
                job.result()
    if a.action in ("reduce", "all"):
        table = reduce(a.root, cfg)
        print(json.dumps({k: {q: [round(v[q]["diff_fine_pct"], 3), v[q]["within_u_val"]] for q in QUANTITIES}
                          for k, v in table.items()},
                         indent=1))


if __name__ == "__main__":
    main()
