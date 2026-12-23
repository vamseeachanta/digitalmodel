"""HT-00: laminar natural convection in a differentially heated square cavity.

Reproduces the bench mark solution of de Vahl Davis (1983), Table V, at
Ra = 1e3, 1e4, 1e5 and 1e6 (Pr = 0.71) on three grids with OpenFOAM v2606
(buoyantBoussinesqSimpleFoam, steady, laminar, 2-D). Inputs and reference
values come from ``docs/domains/cfd/runs/ht-00-square-cavity/case.yaml``.

usage: ht00_square_cavity.py all    [--ra 1e3 ...] [--grid coarse ...] [--jobs 4] [--root DIR] [--out DIR]
       ht00_square_cavity.py run    [--ra 1e3 ...] [--grid coarse ...] [--jobs 4] [--root DIR]
       ht00_square_cavity.py reduce [--root DIR] [--out DIR]
       ht00_square_cavity.py recompare [--out DIR]

``run`` builds, meshes and solves each case (only the Ra and grids of
case.yaml, each once); ``reduce`` reads the final fields and writes
results.json and results.md beside case.yaml; ``recompare`` rebuilds the
comparison and tables from the runs already stored in results.json. Raw fields stay in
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
import os
import re
import signal
import subprocess
import sys
import tempfile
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
# Significant digits written to results.json. The 12 stored runs were written with 6.
DIGITS = 12
# The record beside case.yaml holds every one of these Rayleigh numbers on three grids, whatever
# case.yaml selects; anything less is written only to an explicit --out folder.
RECORD_RA = ("1e3", "1e4", "1e5", "1e6")


def stop_signal() -> int:
    """OpenFOAM's stop-and-write signal. SIGUSR1 is 10 on Linux; native Windows has no SIGUSR1.

    Looked up at each call, so the fallback is the value actually used where SIGUSR1 is absent.
    """
    return int(getattr(signal, "SIGUSR1", 10))


def load() -> dict:
    cfg = yaml.safe_load((DOC / "case.yaml").read_text(encoding="utf-8"))
    # YAML 1.1 reads 1.0e3 (no exponent sign) as text.
    cfg["rayleigh"] = [float(r) for r in cfg["rayleigh"]]
    cfg["residual_control"] = {k: float(v) for k, v in cfg["residual_control"].items()}
    cfg["beta"] = float(cfg["beta"])
    return cfg


def ra_key(ra: float) -> str:
    """``1e5`` for 1e5. Only exact powers of ten have a key, so two Rayleigh numbers never share a case."""
    if not ra > 0:
        raise ValueError(f"Ra = {ra}: not a positive number")
    exp = round(math.log10(ra))
    if not math.isclose(ra, 10.0**exp, rel_tol=1e-12):
        raise ValueError(f"Ra = {ra:g} is not a power of ten; HT-00 runs only Ra = 1e3, 1e4, 1e5 and 1e6")
    return f"1e{exp}"


def plan_jobs(cfg: dict, ras: list[float] | None, grids: list[str] | None) -> list[tuple[float, str]]:
    """The (Ra, grid) jobs to run, checked against case.yaml before any case directory is touched."""
    # An omitted selector (None) means the full sweep; a selector given without values is an error,
    # so that ``--ra --grid fine`` does not silently run every Rayleigh number.
    for name, given in (("--ra", ras), ("--grid", grids)):
        if given is not None and not list(given):
            raise ValueError(f"{name} was given without a value; omit it to run every value of case.yaml")
    ras = list(cfg["rayleigh"] if ras is None else ras)
    grids = list(cfg["grids"] if grids is None else grids)
    bad_ra = [r for r in ras if not any(math.isclose(r, c, rel_tol=1e-12) for c in cfg["rayleigh"])]
    bad_grid = [g for g in grids if g not in cfg["grids"]]
    if bad_ra or bad_grid:
        raise ValueError(f"not in case.yaml: Ra {bad_ra}, grids {bad_grid}; "
                         f"allowed Ra {cfg['rayleigh']}, grids {list(cfg['grids'])}")
    for g in grids:
        size(cfg, g)  # a float, odd or non-positive size stops the run before any target is touched
    jobs = [(ra, g) for ra in ras for g in grids]
    names = [f"{ra_key(ra)}_{g}" for ra, g in jobs]
    if len(set(names)) != len(names):
        raise ValueError(f"duplicate jobs: {sorted({n for n in names if names.count(n) > 1})}")
    return jobs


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
        "OptimisationSwitches": {"stopAtWriteNowSignal": stop_signal()}})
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


def check_target(case: Path, ra: float, n: int) -> None:
    """Refuse to replace ``case`` unless it is absent or a case of the same Ra and grid written by this script."""
    if not case.exists():
        return
    setup_file = case / "case_setup.json"
    if not setup_file.is_file():
        raise ValueError(f"{case} exists and was not written by this script")
    try:
        setup = json.loads(setup_file.read_text(encoding="utf-8"))
        same = math.isclose(float(setup["ra"]), ra, rel_tol=1e-9) and whole(setup["cells_per_side"]) == n
    except (ValueError, KeyError, TypeError) as exc:
        raise ValueError(f"{case}: unreadable case_setup.json ({exc}); not replaced") from exc
    if not same:
        raise ValueError(f"{case} holds Ra = {setup['ra']:g} on {setup['cells_per_side']} cells per side, "
                         f"not Ra = {ra:g} on {n}; not replaced")


def whole(n) -> int:
    """A cell count as saved: an integer, never a float truncated to one (160.5 is not 160)."""
    if isinstance(n, bool) or not isinstance(n, int):
        raise TypeError(f"cells per side {n!r} is not an integer")
    return n


MIN_CELLS = 4  # even, and three samples for the peak fit


def size(cfg: dict, grid: str) -> int:
    """Cells per side of ``grid`` in case.yaml: a positive, even integer.

    Even, because the centreline velocities average the two cell rows either side of the mid-plane;
    on an odd grid both lie on one side of it. 160.0 is refused although 160 == 160.0.
    At least ``MIN_CELLS``, because ``peak`` fits a parabola through three samples.
    """
    n = cfg["grids"][grid]
    if isinstance(n, bool) or not isinstance(n, int) or n <= 0 or n % 2:
        raise ValueError(f"grid {grid}: {n!r} cells per side; case.yaml needs a positive even integer")
    if n < MIN_CELLS:
        raise ValueError(f"grid {grid}: {n} cells per side; HT-00 needs at least {MIN_CELLS}")
    return n


def check_targets(root: Path, cfg: dict, jobs: list[tuple[float, str]]) -> None:
    """Every target directory, checked before any job starts, so a mismatch stops the whole run untouched."""
    for ra, grid in jobs:
        check_target(case_dir(root, ra, grid), ra, size(cfg, grid))


def run_one(root: Path, cfg: dict, env: dict, ra: float, grid: str) -> dict:
    case = case_dir(root, ra, grid)
    n = size(cfg, grid)
    check_target(case, ra, n)  # again here, right before the only deletion
    ht.fresh(case)
    build(case, cfg, ra, n)
    ht.sh(case, env, "blockMesh", ["blockMesh"])
    ht.sh(case, env, "checkMesh", ["checkMesh"])
    start = time.monotonic()
    with open(case / f"log.{SOLVER}", "w", encoding="utf-8") as log:
        proc = subprocess.Popen([SOLVER], cwd=case, env=env, stdout=log, stderr=subprocess.STDOUT)
        ended = wait_with_deadline(proc, cfg["time_limit_s"], cfg["stop_grace_s"])
    seconds = time.monotonic() - start
    if ended["exit_code"] and not ended["stopped_at_time_limit"]:
        raise RuntimeError(f"{SOLVER} failed in {case.name} (exit code {ended['exit_code']})")
    it = iterations(case / f"log.{SOLVER}")
    record = ht.manifest(case, env, SOLVER, 1, [1, 1, 1], seconds, it["iterations"], n * n)
    record |= it | ended | {"mesh": ht.mesh_quality(case / "log.checkMesh")}
    (case / "manifest.json").write_text(json.dumps(record, indent=2) + "\n", encoding="utf-8")
    print(f"{case.name}: {it['iterations']} iterations, converged={it['converged']}, {seconds:.1f} s", flush=True)
    return record


def wait_with_deadline(proc: subprocess.Popen, limit_s: float, grace_s: float) -> dict:
    """Wait for ``proc``; at ``limit_s`` ask it to write and stop, at ``limit_s + grace_s`` kill it.

    The process never outlives ``limit_s + grace_s`` (plus the time the kernel takes to reap it).
    """
    stopped = killed = False
    try:
        proc.wait(timeout=limit_s)
    except subprocess.TimeoutExpired:
        stopped = True
        proc.send_signal(stop_signal())
        try:
            proc.wait(timeout=grace_s)
        except subprocess.TimeoutExpired:
            killed = True
            proc.kill()
            proc.wait()
    return {"stopped_at_time_limit": stopped, "killed_after_grace": killed, "exit_code": proc.returncode}


def usable(manifest: dict) -> bool:
    """A run that may enter the comparison: converged, not stopped or killed, clean exit, mesh OK.

    Runs written before ``exit_code`` was recorded had exit code 0: ``run_one`` raised on a nonzero
    exit of a run that was not stopped, so no manifest was written for it.
    """
    return (manifest.get("converged") is True and not manifest.get("stopped_at_time_limit", True)
            and not manifest.get("killed_after_grace", False) and manifest.get("exit_code", 0) == 0
            and manifest.get("mesh", {}).get("mesh_ok") is True)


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
    if len(s) < 3:
        raise ValueError(f"{len(s)} samples: a parabola needs at least 3")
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
    if n % 2:
        raise ValueError(f"{n} cells per side: no cell face on the mid-planes; HT-00 needs an even count")
    if n < MIN_CELLS:
        raise ValueError(f"{n} cells per side: the peak fit needs three samples; HT-00 needs at least {MIN_CELLS}")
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


def reduce_case(case: Path, cfg: dict, ra: float | None = None, cells: int | None = None) -> dict:
    setup = json.loads((case / "case_setup.json").read_text(encoding="utf-8"))
    n = whole(setup["cells_per_side"])
    if ra is not None and not math.isclose(setup["ra"], ra, rel_tol=1e-9):
        raise ValueError(f"{case.name}: saved Ra = {setup['ra']:g}, expected {ra:g}")
    if cells is not None and n != cells:
        raise ValueError(f"{case.name}: saved {n} cells per side, expected {cells}")
    out = reduce_fields(load_fields(latest_time(case), n), cfg["length_m"], cfg["delta_t_k"], setup["alpha"],
                        setup["t_hot"], setup["t_cold"])
    # The saved Ra travels with the run, so a run stored under the wrong key is caught later (check_runs).
    return {"ra": float(setup["ra"]), "cells_per_side": n, **out}


# ----------------------------------------------------------------- report ---
def pct(value: float, ref: float) -> float:
    return 100 * (value - ref) / ref


def compare(cfg: dict, results: dict) -> dict:
    """Fine-grid values against Table V, the grid uncertainty and this project's verification criterion.

    Both sides are numerical solutions, so this is a verification check, not an
    ASME V&V 20 validation (which compares with an experiment and estimates model
    error). Values: E = S - D (simulation minus reference); u_num from the three
    grids (``htlib.gci``: GCI with factor 1.25 and order capped at 2 when
    monotone with a positive order, otherwise three times the spread); u_D the paper's estimated
    error (Table VII), used as a bound, not as a statistical standard
    uncertainty; allowance = sqrt(u_num^2 + u_D^2). The criterion is
    |E| <= allowance. Positions are compared in units of L; their u_D is the
    larger of the Table VII percentage of the value and half the last printed
    digit, the rounding bound of a value printed to that many decimals.

    A Rayleigh number enters only when all three grids are present and every
    one is ``usable``: a failed, stopped, unconverged or bad-mesh run removes it.
    With fewer than three distinct grid sizes in case.yaml no decision is made at all
    (``three_grids``); the runs still appear in Table C.
    """
    out = {}
    if not three_grids(cfg):
        return out
    grids = by_size(cfg)
    for key, ref in cfg["reference"]["values"].items():
        runs = results.get(key, {})
        if set(grids) - set(runs) or not all(usable(runs[g]["manifest"]) for g in grids):
            continue
        check_runs(cfg, key, runs)
        u_d = cfg["reference"]["stated_error_pct"][key]
        cells = [runs[g]["cells_per_side"] ** 2 for g in grids]
        row = {}
        for q in QUANTITIES:
            values = [runs[g][q] for g in grids]
            study = ht.gci(cells, values, dim=2, length=cfg["length_m"])
            fine = study["values_fine_to_coarse"][0]
            r = {"reference": ref[q], "fine": fine, "diff_fine_pct": pct(fine, ref[q]), "gci": study}
            if study.get("status") == "monotone":
                r["diff_extrapolated_pct"] = pct(study["extrapolated"], ref[q])
            if q.startswith(("x_", "y_")):
                r["diff_abs"] = fine - ref[q]
                r["u_num_abs"] = study["uncertainty_pct"] / 100 * abs(fine)
                dec = cfg["reference"]["position_decimals"][key]
                dec = dec[q] if isinstance(dec, dict) else dec
                r["u_ref_abs"] = max(u_d / 100 * ref[q], 0.5 * 10.0**-dec)
                r["allowance_abs"] = math.hypot(r["u_num_abs"], r["u_ref_abs"])
                r["within_criterion"] = abs(r["diff_abs"]) <= r["allowance_abs"]
            else:
                r["u_num_pct"] = study["uncertainty_pct"]
                r["u_ref_pct"] = u_d
                r["allowance_pct"] = math.hypot(r["u_num_pct"], u_d)
                r["within_criterion"] = abs(r["diff_fine_pct"]) <= r["allowance_pct"]
            row[q] = r
        nu = row["Nu_0"]
        row["Nu_bar"] = {"reference": ref["Nu_bar"], "fine": nu["fine"], "diff_fine_pct": pct(nu["fine"], ref["Nu_bar"]),
                         "allowance_pct": nu["allowance_pct"],
                         "within_criterion": abs(pct(nu["fine"], ref["Nu_bar"])) <= nu["allowance_pct"]}
        second = cfg.get("second_source", {}).get("Nu", {})
        if key in second:
            g = nu["gci"]
            row["Nu_second_source"] = {"reference": second[key], "fine": nu["fine"],
                                       "diff_fine_pct": pct(nu["fine"], second[key])}
            if g.get("status") == "monotone":
                row["Nu_second_source"]["diff_extrapolated_pct"] = pct(g["extrapolated"], second[key])
        out[key] = row
    return out


def by_size(cfg: dict) -> list[str]:
    """Grid names from coarse to fine by cells per side; the YAML key order carries no meaning."""
    return sorted(cfg["grids"], key=cfg["grids"].get)


def three_grids(cfg: dict) -> bool:
    """case.yaml names exactly three grids of distinct, positive, even integer sizes (``size``).

    With two, GCI has no order and ``htlib.gci`` falls back to three times the spread of two values,
    which would be reported under the three-grid heading; with one, the spread is zero.
    """
    try:
        sizes = [size(cfg, g) for g in cfg["grids"]]
    except ValueError:
        return False
    return len(set(sizes)) == len(sizes) == 3


def check_runs(cfg: dict, key: str, runs: dict) -> None:
    """Each run is the case its place says: saved Ra, cells per side and manifest cell count.

    Without the sizes, a medium run stored as fine gives sizes 40, 80, 80; the GCI step finds no order,
    falls back to three times the spread and certifies two grids as three. Without the Ra, two runs
    of the same size swapped between Rayleigh numbers pass the size check. The Ra is the one saved
    with the case (``reduce_case``), never taken from the key; a run without it is refused.
    """
    for grid, n in cfg["grids"].items():
        run = runs[grid]
        ra = run.get("ra")
        if not isinstance(ra, (int, float)) or not math.isclose(ra, float(key), rel_tol=1e-9):
            raise ValueError(f"Ra {key} {grid}: the run's saved Ra is {ra!r}")
        got = (run.get("cells_per_side"), run["manifest"].get("cells"))
        if got != (n, n * n):
            raise ValueError(f"Ra {key} {grid}: cells per side and cell count {got}, case.yaml needs {(n, n * n)}")


LABEL = {"Nu_0": "Nu_0, hot wall mean", "Nu_bar": "Nu_0 against Nu-bar", "u_max": "u_max on x = 0.5",
         "y_umax": "y of u_max", "v_max": "v_max on y = 0.5", "x_vmax": "x of v_max"}


def _gci_text(g: dict) -> str:
    if g.get("status") == "monotone":
        return f"monotone, p = {g['observed_order']:.2f}, GCI {g['gci_fine_pct']:.3f} %"
    if g.get("status") == "oscillatory":
        return f"oscillatory (p = {g['observed_order']:.2f} not used)"
    return "observed order not positive (the increments grow or vanish); u_num = 3 x spread"


def markdown(cfg: dict, results: dict, table: dict) -> str:
    grids = by_size(cfg)
    yes = {True: "yes", False: "**no**"}
    lines = ["# HT-00 results (generated by `ht00_square_cavity.py reduce` or `recompare`)", "",
             "| Ra | Quantity | de Vahl Davis (1983) | This work, fine grid | E | Three-grid result "
             "| u_num | u_D | Allowance | abs(E) <= allowance |",
             "|---|---|---:|---:|---:|---|---:|---:|---:|---|"]
    for key, row in table.items():
        for q in ("Nu_0", "Nu_bar", "u_max", "y_umax", "v_max", "x_vmax"):
            r = row[q]
            if q == "Nu_bar":
                lines.append(f"| {key} | {LABEL[q]} | {r['reference']:g} | {r['fine']:.6g} | {r['diff_fine_pct']:+.2f} % "
                             f"| as above | | | {r['allowance_pct']:.3f} % | {yes[r['within_criterion']]} |")
            elif "diff_abs" in r:
                lines.append(f"| {key} | {LABEL[q]} | {r['reference']:g} | {r['fine']:.6g} | {r['diff_abs']:+.4f} "
                             f"| {_gci_text(r['gci'])} | {r['u_num_abs']:.4f} | {r['u_ref_abs']:.4f} "
                             f"| {r['allowance_abs']:.4f} | {yes[r['within_criterion']]} |")
            else:
                lines.append(f"| {key} | {LABEL[q]} | {r['reference']:g} | {r['fine']:.6g} | {r['diff_fine_pct']:+.2f} % "
                             f"| {_gci_text(r['gci'])} | {r['u_num_pct']:.3f} % | {r['u_ref_pct']:.1f} % "
                             f"| {r['allowance_pct']:.3f} % | {yes[r['within_criterion']]} |")
    if not three_grids(cfg):
        sizes = ", ".join(str(cfg["grids"][g]) for g in grids) or "none"
        lines.append(f"| | no comparison: case.yaml lists grid sizes {sizes}; three distinct sizes are needed "
                     "| | | | | | | | |")
    n = cfg["grids"][grids[-1]] if grids else 0
    lines += ["", f"Table A. Fine grid ({n} x {n}) against Table V of the paper. E = this work minus reference, "
              "in % for values and in units of L for positions. u_num: three-grid numerical uncertainty "
              "(GCI, factor 1.25, order capped at 2; three times the spread when no order is observed). "
              "u_D: the paper's estimated error (Table VII); for positions the larger of that share of the value "
              "and half the last printed digit (the rounding bound of the printed value). "
              "Allowance = sqrt(u_num^2 + u_D^2), a project verification criterion: both sides are numerical "
              "solutions, so this is not an ASME V&V 20 validation, and u_D is the paper's error bound, "
              "not a statistical uncertainty. Only converged runs that were not stopped enter.", "",
              "| Ra | Hortmann et al. (1990) Nu | This work, fine grid | Difference | This work, extrapolated "
              "| Difference |", "|---|---:|---:|---:|---:|---:|"]
    for key, row in table.items():
        r = row.get("Nu_second_source")
        if r:
            ext = row["Nu_0"]["gci"].get("extrapolated")
            ext_txt = f"{ext:.4f} | {r['diff_extrapolated_pct']:+.2f} %" if "diff_extrapolated_pct" in r else "n/a | n/a"
            lines.append(f"| {key} | {r['reference']:g} | {r['fine']:.6g} | {r['diff_fine_pct']:+.2f} % | {ext_txt} |")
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
    lines += ["", "Table C. Every run: one solver process per run (ranks in each manifest). Solver wall time is "
              "per run; it does not give the elapsed time of the sweep.", ""]
    return "\n".join(lines)


def collect(root: Path, cfg: dict) -> dict:
    results: dict = {}
    for ra in cfg["rayleigh"]:
        for grid in cfg["grids"]:
            case = case_dir(root, ra, grid)
            if not (case / "manifest.json").is_file():
                continue
            try:
                row = reduce_case(case, cfg, ra, cfg["grids"][grid])
            except FileNotFoundError as exc:  # killed before it wrote a solution: a missing result
                print(f"{case.name}: no result ({exc})", file=sys.stderr)
                continue
            row["manifest"] = json.loads((case / "manifest.json").read_text(encoding="utf-8"))
            results.setdefault(ra_key(ra), {})[grid] = row
    return results


def reduce(root: Path, cfg: dict, out: Path | None = None) -> dict:
    """Reduce the runs under ``root`` and write the reports to ``out`` (default: the record beside case.yaml).

    Nothing is written when no run is found. Anything less than the full record (``record_gaps``)
    is written only to an explicitly chosen ``out``, never over the record.
    """
    results = collect(root, cfg)
    if not results:
        raise FileNotFoundError(f"{root}: no HT-00 run with a manifest and a solution; nothing written")
    table = compare(cfg, results)
    write(cfg, results, table, out)
    return table


def is_record(out: Path | None) -> bool:
    """True when ``out`` is omitted or names the record folder, by any path."""
    return out is None or Path(out).resolve() == DOC.resolve()


def record_gaps(cfg: dict, results: dict) -> list[str]:
    """Why ``results`` cannot replace the record: it needs Ra 1e3, 1e4, 1e5 and 1e6 (``RECORD_RA``),
    each on three distinct grid sizes, and nothing else. Checked against the fixed set, not against
    the Rayleigh numbers case.yaml happens to list, so a shortened list cannot drop a run from the record.
    """
    gaps = []
    if not three_grids(cfg):
        gaps.append(f"case.yaml grids {cfg['grids']} are not three distinct even sizes")
    missing = [f"{k}_{g}" for k in RECORD_RA for g in cfg["grids"] if g not in results.get(k, {})]
    if missing or not cfg["grids"]:
        gaps.append(f"runs missing: {missing or 'all'}")
    extra = sorted(set(results) - set(RECORD_RA))
    if extra:
        gaps.append(f"Rayleigh numbers outside the record: {extra}")
    return gaps


def write(cfg: dict, results: dict, table: dict, out: Path | None = None) -> None:
    """Each report goes to a fresh file in ``out`` that then replaces the entry.

    Writing in place would follow a hard link or symlink in ``out`` to the record and overwrite it;
    replacing the entry leaves whatever file it pointed to untouched.
    """
    gaps = record_gaps(cfg, results) if is_record(out) else []
    if gaps:
        raise ValueError("; ".join(gaps) + "; the record is not overwritten. "
                         "Pass --out DIR (not the record folder) to write this partial report elsewhere.")
    out = DOC if out is None else Path(out)
    out.mkdir(parents=True, exist_ok=True)
    doc = {"case": cfg["id"], "reference": cfg["reference"]["source"].strip(), "comparison": table, "runs": results}
    texts = {"results.json": json.dumps(ht.tidy(doc, DIGITS), indent=2) + "\n",
             "results.md": markdown(cfg, results, table)}
    for name, text in texts.items():
        fd, tmp = tempfile.mkstemp(prefix=f".{name}.", dir=out)
        try:
            with os.fdopen(fd, "w", encoding="utf-8") as fh:
                fh.write(text)
            os.chmod(tmp, 0o644)
            os.replace(tmp, out / name)
        except BaseException:
            Path(tmp).unlink(missing_ok=True)
            raise


def recompare(cfg: dict, out: Path | None = None) -> dict:
    """Comparison and tables again from the runs stored in results.json (no raw fields needed).

    Writes to ``out`` when given, otherwise over the record.
    """
    results = json.loads((DOC / "results.json").read_text(encoding="utf-8"))["runs"]
    table = compare(cfg, results)
    write(cfg, results, table, out)
    return table


def main() -> None:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("action", choices=["run", "reduce", "all", "recompare"])
    ap.add_argument("--ra", nargs="*", type=float)
    ap.add_argument("--grid", nargs="*")
    ap.add_argument("--jobs", type=int, default=4, help="cases solved at the same time, one core each")
    ap.add_argument("--root", type=Path, default=ht.DEFAULT_RUN_ROOT / "ht-00")
    ap.add_argument("--out", type=Path, help="reduce, all, recompare: write the reports here instead of over the "
                                              "record (needed when runs are missing)")
    a = ap.parse_args()
    if a.action == "run" and a.out is not None:
        ap.error("--out applies to reduce, all and recompare; run writes no report")
    cfg = load()
    if a.action in ("run", "all"):
        todo = plan_jobs(cfg, a.ra, a.grid)  # rejects unknown, duplicate or empty selections
        check_targets(a.root, cfg, todo)  # rejects any target holding another case, before any clean-up
        env = ht.foam_env()
        a.root.mkdir(parents=True, exist_ok=True)
        # Largest cases first so that the pool finishes together.
        todo.sort(key=lambda t: (-cfg["grids"][t[1]], -t[0]))
        with ThreadPoolExecutor(max_workers=max(1, min(a.jobs, ht.MAX_RANKS))) as pool:
            for job in [pool.submit(run_one, a.root, cfg, env, ra, g) for ra, g in todo]:
                job.result()
    if a.action in ("reduce", "all", "recompare"):
        table = recompare(cfg, a.out) if a.action == "recompare" else reduce(a.root, cfg, a.out)
        print(json.dumps({k: {q: [round(v[q]["diff_fine_pct"], 3), v[q]["within_criterion"]] for q in QUANTITIES}
                          for k, v in table.items()},
                         indent=1))


if __name__ == "__main__":
    main()
