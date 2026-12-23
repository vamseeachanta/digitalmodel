"""HT-00c: natural convection from vertical parallel plates and a plate-fin heat sink.

Third rung of the closed-enclosure validation ladder. Inputs come from
``docs/domains/cfd/runs/ht-00c-parallel-plates/case.yaml``.

Part A (``plates``): a 2-D half channel between isothermal vertical plates in
still air, buoyantBoussinesqSimpleFoam, laminar, steady, for channel Rayleigh
numbers Ra* = Ra_b b/L from 2 to 5000 on three grids, against Elenbaas (1942)
and Bar-Cohen and Rohsenow (1984); the optimum spacing follows from the
largest Nu_b / sqrt(Ra*).

Part B (``sink``): a unit cell of a plate-fin heat sink (half an aluminium fin
and half a gap) on an isothermal base, chtMultiRegionSimpleFoam with
conduction in the fin, at five fin spacings and on three grids at one spacing.

usage: ht00c_parallel_plates.py all                       # both parts, then reduce
       ht00c_parallel_plates.py plates [--ra 2 50] [--grid fine] [--jobs 6]
       ht00c_parallel_plates.py sink [--spacing 7.5] [--grid fine] [--jobs 2]
       ht00c_parallel_plates.py reduce
       ht00c_parallel_plates.py report                    # comparisons again from results.json

Raw fields stay in ``--root`` (default ~/ws/_runs/cfd/ht-00c) and are not in git;
``reduce`` writes results.json and results.md beside case.yaml. ``report`` rebuilds the
comparisons and results.md from the runs already stored in results.json.

``sink --spacing S`` runs exactly the named spacings (on ``--grid``, default the sweep grid);
the grid-study runs are added only when no spacing is named.
A filter with no value is an error; a value with more than six significant digits, or a
pair named twice, is refused (case folders are named with ``:g``). A case folder is deleted
for a rebuild only if its case_setup.json names the same case. ``reduce`` writes the
canonical record only when every run of case.yaml is present: none present, nothing is
written; some missing, the output goes to ``<root>/results.partial.json`` and ``.md``.

Post-processing (Part A) reads the final cell fields (C, V, T) of the single
block, ordered x fastest, so they reshape to (rows, columns) = (y, x) with the
plate in the last column. The plate heat flux is a one-sided second-order
gradient through the wall value and the first two cell centres, integrated
over the plate with the cell heights. The heat carried out of the top opening
(surfaceFieldValue, sum of phi (T - T_ambient)) is a second, independent
measure. Part B reads the wallHeatFlux and surfaceFieldValue function objects.
"""

from __future__ import annotations

import argparse
import json
import math
import re
import shutil
import signal
import subprocess
import sys
import time
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path

import numpy as np
import yaml

import htlib as ht

DOC = ht.RUNS_DOC / "ht-00c-parallel-plates"
sys.path.insert(0, str(ht.RUNS_DOC / "common"))
PLATE_SOLVER = "buoyantBoussinesqSimpleFoam"
SINK_SOLVER = "chtMultiRegionSimpleFoam"
R_GAS = 8314.462618
# Grid names in refinement order. Tables and the "fine" value use these names, not the YAML key order.
GRID_ORDER = ("coarse", "medium", "fine")


def load() -> dict:
    cfg = yaml.safe_load((DOC / "case.yaml").read_text(encoding="utf-8"))

    def floats(d):  # YAML 1.1 reads 1.0e-7 (no exponent sign) as text
        return {k: floats(v) if isinstance(v, dict) else (float(v) if isinstance(v, str) and re.fullmatch(
            r"[-+]?\d[\d.]*e[-+]?\d+", v) else v) for k, v in d.items()}

    return floats(cfg)


def grid_names(grids) -> list[str]:
    """coarse, medium, fine by name, whatever order the YAML mapping has."""
    if set(grids) != set(GRID_ORDER) or len(grids) != len(GRID_ORDER):
        raise ValueError(f"grids must be exactly {list(GRID_ORDER)}, got {list(grids)}")
    return list(GRID_ORDER)


def check_refinement(cells: list[int], what: str) -> None:
    """The run named fine must have the most cells; ht.gci sorts by cell count, the tables by name."""
    if not cells[0] < cells[1] < cells[2]:
        raise ValueError(f"{what}: cells {cells} do not increase from coarse to fine")


# ------------------------------------------------------------ correlations ---
def elenbaas(ra: float) -> float:
    """Elenbaas (1942): Nu_b = Ra*/24 (1 - exp(-35/Ra*))^(3/4)."""
    return ra / 24.0 * (1.0 - math.exp(-35.0 / ra)) ** 0.75


def bar_cohen_rohsenow(ra: float) -> float:
    """Bar-Cohen and Rohsenow (1984), symmetric isothermal plates."""
    return (576.0 / ra**2 + 2.873 / math.sqrt(ra)) ** -0.5


def optimum(nu_of_ra, t_over_p14: float = 0.0) -> dict:
    """Ra* that gives the largest heat per unit array width.

    Heat per plate pitch per unit L and dT is Nu_b k / b * 2 / (b + t); with
    b = (Ra*/P)^(1/4) the factor to maximise is Nu_b / (x (x + t P^(1/4))),
    x = Ra*^(1/4). ``t_over_p14`` is t P^(1/4) (0 for thin plates).
    """
    xs = np.exp(np.linspace(math.log(1.0), math.log(1e4), 40001))
    score = np.array([nu_of_ra(x) for x in xs]) / (xs**0.25 * (xs**0.25 + t_over_p14))
    i = int(np.argmax(score))
    return {"ra_star": float(xs[i]), "b_p14": float(xs[i] ** 0.25), "nu": float(nu_of_ra(xs[i]))}


def pct(value: float, ref: float) -> float:
    return 100.0 * (value - ref) / ref


# ================================================================= PART A ===
def plate_physics(p: dict, ra: float) -> dict:
    """nu and alpha that give the channel Rayleigh number ``ra`` exactly."""
    b, length, dt = p["spacing_m"], p["height_m"], p["delta_t_k"]
    nu = math.sqrt(p["gravity"] * p["beta"] * dt * b**4 * p["prandtl"] / (ra * length))
    return {"nu": nu, "alpha": nu / p["prandtl"], "t_wall": p["t_ambient_k"] + dt, "t_amb": p["t_ambient_k"]}


def ra_key(ra: float) -> str:
    return f"{ra:g}"


def build_plates(case: Path, p: dict, ra: float, grid: str) -> dict:
    ph = plate_physics(p, ra)
    nx, ny = p["grids"][grid]
    half, length, d = p["spacing_m"] / 2, p["height_m"], p["depth_m"]
    sysd, con, zero = case / "system", case / "constant", case / "0"
    entry = p["entry_length_m"]
    ne = entry_cells(ny)
    re_ = entry_grading(length, ny, p["inlet_cell_ratio_y"], entry, ne)
    ht.write_dict(sysd / "blockMeshDict", {
        "scale": 1,
        "vertices": f"((0 {-entry} 0) ({half} {-entry} 0) ({half} 0 0) (0 0 0) ({half} {length} 0) (0 {length} 0) "
                    f"(0 {-entry} {d}) ({half} {-entry} {d}) ({half} 0 {d}) (0 0 {d}) ({half} {length} {d}) "
                    f"(0 {length} {d}))",
        "blocks": f"(hex (0 1 2 3 6 7 8 9) ({nx} {ne} 1) simpleGrading ({p['wall_cell_ratio_x']} {re_:.10g} 1) "
                  f"hex (3 2 4 5 9 8 10 11) ({nx} {ny} 1) "
                  f"simpleGrading ({p['wall_cell_ratio_x']} {p['inlet_cell_ratio_y']} 1))",
        "boundary": "(centre {type symmetryPlane; faces ((0 6 9 3) (3 9 11 5));} "
                    "entrySide {type symmetryPlane; faces ((1 2 8 7));} plate {type wall; faces ((2 4 10 8));} "
                    "inlet {type patch; faces ((0 1 7 6));} outlet {type patch; faces ((5 11 10 4));} "
                    "frontAndBack {type empty; faces ((0 3 2 1) (3 5 4 2) (6 7 8 9) (9 8 10 11));})"})

    def bf(values: dict) -> dict:
        return {"centre": {"type": "symmetryPlane"}, "entrySide": {"type": "symmetryPlane"},
                "frontAndBack": {"type": "empty"}, **values}

    opening = {"type": "totalPressure", "p0": "uniform 0", "value": "uniform 0"}
    t_open = {"type": "inletOutlet", "inletValue": f"uniform {ph['t_amb']}", "value": f"uniform {ph['t_amb']}"}
    u_open = {"type": "pressureInletOutletVelocity", "value": "uniform (0 0 0)"}
    ht.write_field(zero / "T", "scalar", "[0 0 0 1 0 0 0]", f"uniform {ph['t_amb']}", bf({
        "plate": {"type": "fixedValue", "value": f"uniform {ph['t_wall']}"}, "inlet": t_open, "outlet": t_open}))
    ht.write_field(zero / "U", "vector", "[0 1 -1 0 0 0 0]", "uniform (0 0 0)",
                   bf({"plate": {"type": "noSlip"}, "inlet": u_open, "outlet": u_open}))
    ht.write_field(zero / "p_rgh", "scalar", "[0 2 -2 0 0 0 0]", "uniform 0", bf({
        "plate": {"type": "fixedFluxPressure", "value": "uniform 0"}, "inlet": opening, "outlet": opening}))
    calc = {"type": "calculated", "value": "uniform 0"}
    for name, dims in (("p", "[0 2 -2 0 0 0 0]"), ("alphat", "[0 2 -1 0 0 0 0]")):
        ht.write_field(zero / name, "scalar", dims, "uniform 0", bf({"plate": calc, "inlet": calc, "outlet": calc}))

    ht.write_dict(con / "transportProperties", {
        "transportModel": "Newtonian", "nu": ph["nu"], "beta": p["beta"], "TRef": ph["t_amb"],
        "Pr": p["prandtl"], "Prt": 0.85})
    ht.write_dict(con / "turbulenceProperties", {"simulationType": "laminar"})
    ht.write_dict(con / "g", {"dimensions": "[0 1 -2 0 0 0 0]", "value": f"(0 {-p['gravity']} 0)"},
                  "uniformDimensionedVectorField")
    # Reference height at the outlet: p = p_rgh there for any local density. totalPressure on p_rgh
    # gives p_rgh = p0 = 0 on outflow faces and -|U|^2/2 on inflow faces, so inflow faces sit below the
    # ambient hydrostatic profile by the dynamic head.
    ht.write_dict(con / "hRef", {"dimensions": "[0 1 0 0 0 0 0]", "value": length},
                  "uniformDimensionedScalarField")

    end = int(p["max_iterations"])
    every = {"writeControl": "timeStep", "writeInterval": 50}
    ht.write_dict(sysd / "controlDict", {
        "application": PLATE_SOLVER, "startFrom": "startTime", "startTime": 0, "stopAt": "endTime",
        "endTime": end, "deltaT": 1, "writeControl": "timeStep", "writeInterval": end, "purgeWrite": 0,
        "writeFormat": "ascii", "writePrecision": 12, "timeFormat": "general", "runTimeModifiable": "false",
        "functions": {
            "cellCentres": {"type": "writeCellCentres", "libs": "(fieldFunctionObjects)", "writeControl": "writeTime"},
            "cellVolumes": {"type": "writeCellVolumes", "libs": "(fieldFunctionObjects)", "writeControl": "writeTime"},
            "outletHeat": {"type": "surfaceFieldValue", "libs": "(fieldFunctionObjects)", "regionType": "patch",
                           "name": "outlet", "operation": "weightedSum", "weightField": "phi", "fields": "(T)",
                           "writeFields": "false", **every},
            "outletFlow": {"type": "surfaceFieldValue", "libs": "(fieldFunctionObjects)", "regionType": "patch",
                           "name": "outlet", "operation": "sum", "fields": "(phi)", "writeFields": "false", **every},
        },
        "OptimisationSwitches": {"stopAtWriteNowSignal": int(signal.SIGUSR1)}})
    ht.write_dict(sysd / "fvSchemes", {
        "ddtSchemes": {"default": "steadyState"}, "gradSchemes": {"default": "Gauss linear"},
        "divSchemes": {"default": "none", "div(phi,U)": "bounded Gauss linearUpwind grad(U)",
                       "div(phi,T)": "bounded Gauss linearUpwind grad(T)",
                       "div((nuEff*dev2(T(grad(U)))))": "Gauss linear"},
        "laplacianSchemes": {"default": "Gauss linear corrected"}, "interpolationSchemes": {"default": "linear"},
        "snGradSchemes": {"default": "corrected"}})
    relax, res = p["relaxation"], p["residual_control"]
    ht.write_dict(sysd / "fvSolution", {
        "solvers": {"p_rgh": {"solver": "GAMG", "smoother": "DIC", "tolerance": 1e-13, "relTol": 0.01},
                    '"(U|T)"': {"solver": "PBiCGStab", "preconditioner": "DILU", "tolerance": 1e-15, "relTol": 0.1}},
        "SIMPLE": {"momentumPredictor": "yes", "consistent": "yes", "nNonOrthogonalCorrectors": 0,
                   "residualControl": dict(res)},
        "relaxationFactors": {"fields": {"p_rgh": relax["p_rgh"]},
                              "equations": {"U": relax["U"], "T": relax["T"]}}})
    setup = {"part": "plates", "ra_star": ra, "grid": grid, "nx": nx, "ny": ny, "n_entry": ne,
             "cells": nx * (ny + ne), "entry_length_m": entry, "spacing_m": p["spacing_m"],
             "height_m": length, "depth_m": d, "delta_t_k": p["delta_t_k"], "prandtl": p["prandtl"], **ph}
    (case / "case_setup.json").write_text(json.dumps(setup, indent=2) + "\n", encoding="utf-8")
    return setup


def entry_cells(ny: int) -> int:
    return max(4, ny // 4)


def geometric_first(length: float, n: int, ratio: float) -> float:
    """First cell of ``n`` cells over ``length`` with last/first cell = ``ratio``."""
    if abs(ratio - 1) < 1e-12:
        return length / n
    k = ratio ** (1.0 / (n - 1))
    return length * (k - 1) / (k**n - 1)


def entry_grading(length: float, ny: int, ratio: float, entry: float, ne: int) -> float:
    """last/first ratio of the entry block whose last cell equals the first plate cell."""
    target = geometric_first(length, ny, ratio)
    lo, hi = 1e-4, 1.0
    for _ in range(200):          # the last cell grows as the ratio falls towards 1
        mid = math.sqrt(lo * hi)
        last = geometric_first(entry, ne, mid) * mid
        lo, hi = (mid, hi) if last < target else (lo, mid)
    return math.sqrt(lo * hi)


def plate_case(root: Path, ra: float, grid: str) -> Path:
    return root / "plates" / f"ra{ra_key(ra)}_{grid}"


def fresh_case(case: Path, identity: dict) -> None:
    """``ht.fresh`` only after the saved case_setup.json names the same case as the job.

    Two jobs whose case names round to the same folder (``:g`` keeps six significant
    digits) would otherwise delete each other's results.
    """
    setup = case / "case_setup.json"
    if setup.is_file():
        saved = json.loads(setup.read_text(encoding="utf-8"))
        wrong = {k: saved.get(k) for k, v in identity.items() if saved.get(k) != v}
        if wrong:
            raise RuntimeError(f"{case} holds another case ({wrong}, job {identity}); not deleted")
    ht.fresh(case)


def run_plate(root: Path, p: dict, env: dict, ra: float, grid: str) -> dict:
    case = plate_case(root, ra, grid)
    fresh_case(case, {"part": "plates", "ra_star": ra, "grid": grid})
    setup = build_plates(case, p, ra, grid)
    ht.sh(case, env, "blockMesh", ["blockMesh"])
    ht.sh(case, env, "checkMesh", ["checkMesh"])
    seconds, stopped = timed_solve(case, env, [PLATE_SOLVER], PLATE_SOLVER, p["time_limit_s"])
    it = iterations(case / f"log.{PLATE_SOLVER}")
    record = ht.manifest(case, env, PLATE_SOLVER, 1, [1, 1, 1], seconds, max(it["iterations"], 1), setup["cells"])
    record |= it | {"stopped_at_time_limit": stopped, "mesh": ht.mesh_quality(case / "log.checkMesh")}
    (case / "manifest.json").write_text(json.dumps(record, indent=2) + "\n", encoding="utf-8")
    print(f"plates {case.name}: {it['iterations']} it, converged={it['converged']}, {seconds:.1f} s", flush=True)
    return record


def timed_solve(case: Path, env: dict, cmd: list[str], solver: str, limit: float) -> tuple[float, bool]:
    """Run the solver; at ``limit`` seconds send the write-and-stop signal."""
    start, stopped = time.monotonic(), False
    with open(case / f"log.{solver}", "w", encoding="utf-8") as log:
        proc = subprocess.Popen(cmd, cwd=case, env=env, stdout=log, stderr=subprocess.STDOUT)
        try:
            proc.wait(timeout=limit)
        except subprocess.TimeoutExpired:
            stopped = True
            proc.send_signal(signal.SIGUSR1)
            proc.wait(timeout=300)
    if proc.returncode and not stopped:
        tail = (case / f"log.{solver}").read_text(errors="replace")[-2000:]
        raise RuntimeError(f"{solver} failed in {case.name}\n{tail}")
    return time.monotonic() - start, stopped


def iterations(log: Path) -> dict:
    text = log.read_text(encoding="utf-8", errors="replace")
    m = re.search(r"SIMPLE solution converged in (\d+) iterations", text)
    last = re.findall(r"^Time = (\d+)", text, re.M)
    return {"converged": bool(m), "iterations": int(m.group(1)) if m else int(last[-1]) if last else 0,
            "final_residuals": ht.final_residuals(log)}


# ----------------------------------------------------------- Part A read ---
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
    times = [q for q in Path(case).iterdir() if q.is_dir() and re.fullmatch(r"\d+(\.\d+)?", q.name) and q.name != "0"]
    if not times:
        raise FileNotFoundError(f"{case}: no solution written")
    return max(times, key=lambda q: float(q.name))


def wall_gradient(t_wall, d1, t1, d2, t2):
    """dT/dd at the wall (d = distance from the wall) from a parabola through the wall and two cells."""
    return ((t1 - t_wall) * d2**2 - (t2 - t_wall) * d1**2) / (d1 * d2 * (d2 - d1))


def last_value(path: Path) -> float:
    rows = ht.read_table(path)
    return rows[-1][-1]


def plate_fields(tdir: Path, nx: int, ny: int) -> dict[str, np.ndarray]:
    """Cells of the plate block (the second block, after the entry block) as (y, x) arrays."""
    c = read_internal(tdir / "C")
    out = {"x": c[:, 0], "y": c[:, 1], "V": read_internal(tdir / "V"), "T": read_internal(tdir / "T")}
    out = {k: a[-nx * ny:].reshape(ny, nx) for k, a in out.items()}
    if not (np.all(np.diff(out["x"][0]) > 0) and np.all(np.diff(out["y"][:, 0]) > 0)):
        raise ValueError("cells are not ordered x fastest on a single block")
    return out


def reduce_plate_fields(f: dict, setup: dict) -> dict:
    """Mean plate Nusselt number Nu_b = q b / (k dT) and the local one along the plate."""
    b, length, dt = setup["spacing_m"], setup["height_m"], setup["delta_t_k"]
    half = b / 2
    dy = f["V"][:, -1] * length / f["V"][:, -1].sum()
    grad = wall_gradient(setup["t_wall"], half - f["x"][:, -1], f["T"][:, -1], half - f["x"][:, -2], f["T"][:, -2])
    nu_local = -grad * b / dt
    nu = float(np.sum(nu_local * dy) / length)
    # mixed-mean outlet temperature from the top row, flow-weighted is in the function object
    return {"Nu_b": nu, "Nu_local_inlet": float(nu_local[0]), "Nu_local_outlet": float(nu_local[-1]),
            "T_centre_outlet_rise": float((f["T"][-1, 0] - setup["t_amb"]) / dt)}


def reduce_plate_case(case: Path) -> dict:
    setup = json.loads((case / "case_setup.json").read_text(encoding="utf-8"))
    out = reduce_plate_fields(plate_fields(latest_time(case), setup["nx"], setup["ny"]), setup)
    pp = case / "postProcessing"
    heat = sorted(pp.glob("outletHeat/*/surfaceFieldValue.dat"), key=lambda q: float(q.parent.name))
    flow = sorted(pp.glob("outletFlow/*/surfaceFieldValue.dat"), key=lambda q: float(q.parent.name))
    if heat and flow:
        sum_phi_t, sum_phi = last_value(heat[-1]), last_value(flow[-1])
        # convected heat per unit depth over k dT: sum phi (T - T_amb) / (alpha d dT); per plate length -> Nu_b
        carried = (sum_phi_t - setup["t_amb"] * sum_phi) / (setup["alpha"] * setup["depth_m"] * setup["delta_t_k"])
        out["Nu_b_outlet"] = carried * setup["spacing_m"] / setup["height_m"]
        out["heat_balance_pct"] = pct(out["Nu_b_outlet"], out["Nu_b"])
        # flow rate through the half channel over alpha (per unit depth): a Peclet number
        out["flow_over_alpha"] = sum_phi / (setup["alpha"] * setup["depth_m"])
    return {"ra_star": setup["ra_star"], "grid": setup["grid"], "cells": setup["cells"], **out,
            "plate_inputs": {q: setup[q] for q in PLATE_INPUTS if q in setup}}


# ================================================================= PART B ===
SINK_REGIONS = ("air", "fin")


def sink_case(root: Path, spacing_mm: float, grid: str) -> Path:
    return root / "sink" / f"s{spacing_mm:g}mm_{grid}"


def sink_lattice(k: dict, spacing: float, grid: str):
    """Blocks of the unit cell: x = fin half thickness | half gap, y = entry | fin, z = fin | front gap."""
    import ofcase as of

    f = k["grids"][grid]
    n = {key: max(2, round(v * f)) for key, v in k["base_cells"].items()}
    t2, s2 = k["fin_thickness_m"] / 2, spacing / 2
    length, h, front = k["fin_height_flow_m"], k["fin_length_m"], k["front_gap_m"]
    entry = k["entry_length_m"]
    ne = max(3, n["flow"] // 4)
    flow_ratio = 3.0
    re_ = entry_grading(length, n["flow"], flow_ratio, entry, ne)
    planes = ([0.0, t2, t2 + s2], [-entry, 0.0, length], [0.0, h, h + front])
    cells = ([(n["fin"], 1), (n["gap"], 0.25)],
             [(ne, round(re_, 6)), (n["flow"], flow_ratio)],
             [(n["length"], of.two_sided(3)), (n["front"], 4)])

    def zone(i, j, kk):
        return "fin" if (i == 0 and j == 1 and kk == 0) else "air"

    def patch(i, j, kk, side):
        fin = zone(i, j, kk) == "fin"
        if side == "-x":
            return "symFin"
        if side == "+x":
            return "symGap"
        if side == "-y":
            return "inlet"
        if side == "+y":
            return "finTop" if fin else "outlet"
        if side == "-z":
            return ("base" if fin else "baseAir") if j == 1 else "entryBase"
        return "front"

    types = {"symFin": "symmetryPlane", "symGap": "symmetryPlane", "entryBase": "symmetryPlane",
             "base": "wall", "baseAir": "wall", "finTop": "wall"}
    return of.Lattice(planes, cells, zone, patch, types), n | {"entry": ne}


def sink_air_props(k: dict, t_film: float) -> dict:
    a = k["air"]
    rho = k["p_ambient_pa"] * a["molar_mass"] / (R_GAS * t_film)
    nu, alpha = a["mu"] / rho, a["k"] / (rho * a["cp"])
    return {"rho": rho, "nu": nu, "alpha": alpha, "beta": 1.0 / t_film, "k": a["k"]}


def build_sink(case: Path, k: dict, spacing_mm: float, grid: str, ranks: int) -> dict:
    import ofcase as of

    spacing = spacing_mm / 1000.0
    lat, n = sink_lattice(k, spacing, grid)
    lat.write(case / "system/blockMeshDict")
    con, zero, sysd = case / "constant", case / "0.orig", case / "system"
    t_amb, t_b, p0 = k["t_ambient_k"], k["t_base_k"], k["p_ambient_pa"]
    a, fin = k["air"], k["fin"]
    ht.write_dict(con / "regionProperties", {"regions": "(fluid (air) solid (fin))"})
    ht.write_dict(con / "air/thermophysicalProperties", {
        "thermoType": {"type": "heRhoThermo", "mixture": "pureMixture", "transport": "const", "thermo": "hConst",
                       "equationOfState": "incompressiblePerfectGas", "specie": "specie",
                       "energy": "sensibleEnthalpy"},
        "mixture": {"specie": {"molWeight": a["molar_mass"]}, "equationOfState": {"pRef": p0},
                    "thermodynamics": {"Cp": a["cp"], "Hf": 0},
                    "transport": {"mu": a["mu"], "Pr": a["mu"] * a["cp"] / a["k"]}}})
    ht.write_dict(con / "fin/thermophysicalProperties", {
        "thermoType": {"type": "heSolidThermo", "mixture": "pureMixture", "transport": "constIso",
                       "thermo": "hConst", "equationOfState": "rhoConst", "specie": "specie",
                       "energy": "sensibleEnthalpy"},
        "mixture": {"specie": {"molWeight": 27}, "transport": {"kappa": fin["k"]},
                    "thermodynamics": {"Hf": 0, "Cp": fin["cp"]}, "equationOfState": {"rho": fin["rho"]}}})
    ht.write_dict(con / "air/turbulenceProperties", {"simulationType": "laminar"})
    gvec = f"(0 {-k['gravity']} 0)"
    for d in (con, con / "air", con / "fin"):
        ht.write_dict(d / "g", {"dimensions": "[0 1 -2 0 0 0 0]", "value": gvec}, "uniformDimensionedVectorField")
    ht.write_dict(con / "air/hRef", {"dimensions": "[0 1 0 0 0 0 0]", "value": k["fin_height_flow_m"]},
                  "uniformDimensionedScalarField")
    for r in SINK_REGIONS:
        ht.write_dict(con / r / "radiationProperties", {"radiation": "off", "radiationModel": "none"})

    sym = {"type": "symmetryPlane"}
    syms = {"symFin": sym, "symGap": sym, "entryBase": sym}
    opens = '"(inlet|outlet|front)"'
    walls = '"(baseAir|air_to_fin)"'

    def coupled(kind, value):
        return {"type": of.COUPLED, "Tnbr": "T", "kappaMethod": kind, "value": f"uniform {value}"}

    ht.write_field(zero / "air/U", "vector", "[0 1 -1 0 0 0 0]", "uniform (0 0 0)", {
        **syms, opens: {"type": "pressureInletOutletVelocity", "value": "uniform (0 0 0)"},
        walls: {"type": "noSlip"}})
    ht.write_field(zero / "air/p_rgh", "scalar", "[1 -1 -2 0 0 0 0]", f"uniform {p0}", {
        **syms, opens: {"type": "totalPressure", "p0": f"uniform {p0}", "value": f"uniform {p0}"},
        walls: {"type": "fixedFluxPressure", "value": f"uniform {p0}"}})
    calc_p = {"type": "calculated", "value": f"uniform {p0}"}
    ht.write_field(zero / "air/p", "scalar", "[1 -1 -2 0 0 0 0]", f"uniform {p0}", {**syms, opens: calc_p,
                                                                                     walls: calc_p})
    ht.write_field(zero / "air/T", "scalar", "[0 0 0 1 0 0 0]", f"uniform {t_amb}", {
        **syms, opens: {"type": "inletOutlet", "inletValue": f"uniform {t_amb}", "value": f"uniform {t_amb}"},
        "baseAir": {"type": "fixedValue", "value": f"uniform {t_b}"},
        "air_to_fin": coupled("fluidThermo", t_b)})
    calc0 = {"type": "calculated", "value": "uniform 0"}
    for name, dims in (("alphat", "[1 -1 -1 0 0 0 0]"), ("nut", "[0 2 -1 0 0 0 0]")):
        ht.write_field(zero / f"air/{name}", "scalar", dims, "uniform 0", {**syms, opens: calc0, walls: calc0})
    ht.write_field(zero / "fin/T", "scalar", "[0 0 0 1 0 0 0]", f"uniform {t_b}", {
        "symFin": sym, "base": {"type": "fixedValue", "value": f"uniform {t_b}"},
        "finTop": {"type": "zeroGradient"}, "fin_to_air": coupled("solidThermo", t_b)})
    ht.write_field(zero / "fin/p", "scalar", "[1 -1 -2 0 0 0 0]", f"uniform {p0}",
                   {"symFin": sym, '"(base|finTop|fin_to_air)"': calc_p})

    sch = {"ddtSchemes": {"default": "steadyState"}, "gradSchemes": {"default": "Gauss linear"},
           "divSchemes": {"default": "none", "div(phi,U)": "bounded Gauss linearUpwind grad(U)",
                          "div(phi,h)": "bounded Gauss linearUpwind grad(h)", "div(phi,K)": "bounded Gauss linear",
                          "div(((rho*nuEff)*dev2(T(grad(U)))))": "Gauss linear"},
           "laplacianSchemes": {"default": "Gauss linear corrected"}, "interpolationSchemes": {"default": "linear"},
           "snGradSchemes": {"default": "corrected"}}
    for r in ("", *SINK_REGIONS):
        ht.write_dict(sysd / r / "fvSchemes", sch)
    relax = k["relaxation"]
    ht.write_dict(sysd / "fvSolution", {"SIMPLE": {}})
    ht.write_dict(sysd / "air/fvSolution", {
        "solvers": {"rho": {"solver": "PCG", "preconditioner": "DIC", "tolerance": 1e-9, "relTol": 0},
                    "p_rgh": {"solver": "GAMG", "smoother": "DIC", "tolerance": 1e-7, "relTol": 0.01,
                              "maxIter": 100},
                    '"(U|h)"': {"solver": "PBiCGStab", "preconditioner": "DILU", "tolerance": 1e-12, "relTol": 0.05}},
        "SIMPLE": {"momentumPredictor": "yes", "nNonOrthogonalCorrectors": 0},
        "relaxationFactors": {"fields": {"p_rgh": relax["p_rgh"], "rho": 1},
                              "equations": {"U": relax["U"], "h": relax["h"]}}})
    ht.write_dict(sysd / "fin/fvSolution", {
        "solvers": {"h": {"solver": "PCG", "preconditioner": "DIC", "tolerance": 1e-12, "relTol": 0.01}},
        "SIMPLE": {"nNonOrthogonalCorrectors": 0}, "relaxationFactors": {"equations": {"h": 1}}})
    for r in ("", *SINK_REGIONS):
        ht.write_dict(sysd / r / "decomposeParDict", {
            "numberOfSubdomains": ranks, "method": "hierarchical", "coeffs": {"n": f"(1 {ranks} 1)", "order": "xyz"}})

    every = {"writeControl": "timeStep", "writeInterval": 20}

    def sfv(region, patch, op, fields, **extra):
        return {"type": "surfaceFieldValue", "libs": "(fieldFunctionObjects)", "region": region,
                "regionType": "patch", "name": patch, "operation": op, "fields": f"({fields})",
                "writeFields": "false", **extra, **every}

    fn = {"qAir": {"type": "wallHeatFlux", "libs": "(fieldFunctionObjects)", "region": "air",
                   "writeFields": "false", **every},
          "finT": sfv("fin", "fin_to_air", "areaAverage", "T"),
          "finTmin": sfv("fin", "fin_to_air", "min", "T"),
          "finArea": sfv("fin", "fin_to_air", "areaIntegrate", "T"),
          "residuals": {"type": "solverInfo", "libs": "(utilityFunctionObjects)", "region": "air",
                        "fields": "(U p_rgh h)", **every}}
    for o in ("inlet", "outlet", "front"):
        fn[f"{o}Heat"] = sfv("air", o, "weightedSum", "T", weightField="phi")
        fn[f"{o}Flow"] = sfv("air", o, "sum", "phi")
    end = int(k["iterations"])
    ht.write_dict(sysd / "controlDict", {
        "application": SINK_SOLVER, "startFrom": "startTime", "startTime": 0, "stopAt": "endTime", "endTime": end,
        "deltaT": 1, "writeControl": "timeStep", "writeInterval": end, "purgeWrite": 0, "writeFormat": "binary",
        "writePrecision": 10, "runTimeModifiable": "false", "functions": fn,
        "OptimisationSwitches": {"stopAtWriteNowSignal": int(signal.SIGUSR1)}})
    setup = {"part": "sink", "spacing_mm": spacing_mm, "grid": grid, "cells_by_block": n,
             "cells_expected": lat.counts(), "ranks": ranks,
             **{key: k[key] for key in ("fin_height_flow_m", "fin_length_m", "fin_thickness_m", "front_gap_m",
                                        "entry_length_m", "t_ambient_k", "t_base_k", "p_ambient_pa", "gravity")},
             "air": a, "fin": fin}
    (case / "case_setup.json").write_text(json.dumps(setup, indent=2) + "\n", encoding="utf-8")
    return setup


def run_sink(root: Path, k: dict, env: dict, spacing_mm: float, grid: str) -> dict:
    case = sink_case(root, spacing_mm, grid)
    fresh_case(case, {"part": "sink", "spacing_mm": spacing_mm, "grid": grid})
    ranks = int(k["ranks"])
    build_sink(case, k, spacing_mm, grid, ranks)
    ht.sh(case, env, "blockMesh", ["blockMesh"])
    ht.sh(case, env, "splitMeshRegions", ["splitMeshRegions", "-cellZones", "-overwrite"])
    shutil.rmtree(case / "0", ignore_errors=True)            # splitMeshRegions leaves cellToRegion here
    shutil.copytree(case / "0.orig", case / "0")
    quality = {}
    for r in SINK_REGIONS:
        ht.sh(case, env, f"checkMesh.{r}", ["checkMesh", "-region", r, "-constant"])
        quality[r] = ht.mesh_quality(case / f"log.checkMesh.{r}")
    ht.sh(case, env, "decomposePar", ["decomposePar", "-allRegions", "-force"])
    cmd = ["mpirun", "--bind-to", "none", "-np", str(ranks), SINK_SOLVER, "-parallel"]
    seconds, stopped = timed_solve(case, env, cmd, SINK_SOLVER, k["time_limit_s"])
    text = (case / f"log.{SINK_SOLVER}").read_text(errors="replace")
    steps = len(re.findall(r"^Time = ", text, re.M))
    cells = sum(ht.mesh_cells(case / f"log.checkMesh.{r}") for r in SINK_REGIONS)
    record = ht.manifest(case, env, SINK_SOLVER, ranks, [1, ranks, 1], seconds, max(steps, 1), cells)
    record |= {"stopped_at_time_limit": stopped, "iterations_required": int(k["iterations"]), "mesh": quality,
               "cells_by_region": {r: ht.mesh_cells(case / f"log.checkMesh.{r}") for r in SINK_REGIONS}}
    (case / "manifest.json").write_text(json.dumps(record, indent=2) + "\n", encoding="utf-8")
    print(f"sink {case.name}: {steps} it, {cells} cells, {seconds:.1f} s", flush=True)
    return record


# ----------------------------------------------------------- Part B read ---
def fo_history(case: Path, name: str, filename: str = "surfaceFieldValue.dat", region: str = "") -> list[list[float]]:
    base = case / "postProcessing" / region / name if region else case / "postProcessing" / name
    files = sorted(base.glob(f"*/{filename}"), key=lambda q: float(q.parent.name))
    if not files:
        raise FileNotFoundError(f"{case.name}: no {name}/{filename}")
    rows: list[list[float]] = []
    for f in files:
        rows += ht.read_table(f)
    return rows


def wall_heat_history(case: Path) -> dict[str, list[tuple[float, float]]]:
    """Patch -> [(iteration, integral heat flow in W)] from the wallHeatFlux function object of the air."""
    out: dict[str, list[tuple[float, float]]] = {}
    for f in sorted((case / "postProcessing").glob("air/qAir/*/wallHeatFlux.dat"), key=lambda q: float(q.parent.name)):
        for line in f.read_text(encoding="utf-8").splitlines():
            if line.strip() and not line.startswith("#"):
                t, patch, *rest = line.split()
                out.setdefault(patch, []).append((float(t), float(rest[2])))
    return out


def reduce_sink_case(case: Path) -> dict:
    """Heat of the fin and the bare base, fin temperature and efficiency, Nu_b and Ra* of the gap."""
    s = json.loads((case / "case_setup.json").read_text(encoding="utf-8"))
    if "gravity" not in s:
        raise ValueError(f"{case.name}: case_setup.json does not record the gravity the solver used")
    gravity = float(s["gravity"])
    t_amb, t_b = s["t_ambient_k"], s["t_base_k"]
    spacing = s["spacing_mm"] / 1000.0
    length, t = s["fin_height_flow_m"], s["fin_thickness_m"]
    q = wall_heat_history(case)
    # wallHeatFlux in a fluid region is positive from the wall into the fluid; the sign check keeps
    # the heat positive whatever the convention of the build.
    sign = -1.0 if q["air_to_fin"][-1][1] < 0 else 1.0
    window = 200
    fin_set = ht.settled([(it, sign * v) for it, v in q["air_to_fin"]], window)
    base_set = ht.settled([(it, sign * v) for it, v in q["baseAir"]], window)
    q_fin, q_base = fin_set["mean"], base_set["mean"]
    t_fin = fo_history(case, "finT", region="fin")[-1][-1]
    area = fo_history(case, "finArea", region="fin")[-1][-1] / t_fin       # areaIntegrate(T) / mean T
    t_fin_min = fo_history(case, "finTmin", region="fin")[-1][-1]
    cp = s["air"]["cp"]
    carried, net_flow = 0.0, {}
    for o in ("inlet", "outlet", "front"):
        sum_phi_t = fo_history(case, f"{o}Heat", region="air")[-1][-1]
        sum_phi = fo_history(case, f"{o}Flow", region="air")[-1][-1]
        net_flow[o] = sum_phi
        carried += cp * (sum_phi_t - t_amb * sum_phi)
    # net mass flow per opening (kg/s, negative = into the cell); inflow share of the open front
    inflow = {o: -v for o, v in net_flow.items() if v < 0}
    width = (t + spacing) / 2
    d_fin, d_base = t_fin - t_amb, t_b - t_amb

    def gap_numbers(dt):
        pr = sink_air_props({"air": s["air"], "p_ambient_pa": s["p_ambient_pa"]}, t_amb + dt / 2)
        ra = gravity * pr["beta"] * dt * spacing**4 / (pr["nu"] * pr["alpha"] * length)
        return ra, pr

    ra_fin, pr = gap_numbers(d_fin)
    ra_base, _ = gap_numbers(d_base)
    nu_fin = q_fin / area * spacing / (pr["k"] * d_fin)
    return {"spacing_mm": s["spacing_mm"], "grid": s["grid"], "gravity": gravity,
            "net_flow_kg_s": net_flow,
            "front_inflow_pct": 100 * inflow.get("front", 0.0) / sum(inflow.values()) if inflow else None,
            "Q_fin_W": q_fin, "Q_base_W": q_base, "Q_total_W": q_fin + q_base,
            "Q_carried_W": carried, "heat_balance_pct": pct(carried, q_fin + q_base),
            "drift_pct": max(fin_set["drift_pct"], base_set["drift_pct"]),
            "fin_area_m2": area, "T_fin_mean_K": t_fin, "T_fin_min_K": t_fin_min,
            "fin_efficiency": d_fin / d_base, "Ra_star_fin": ra_fin, "Ra_star_base": ra_base,
            "Nu_b_fin": nu_fin,
            "q_per_width_W_m": (q_fin + q_base) / width, "q_fins_per_width_W_m": q_fin / width,
            "unit_width_m": width, "reference_inputs": {q: s[q] for q in REFERENCE_INPUTS}}


# ================================================================= report ===
def parabola_peak(x: list[float], y: list[float]) -> tuple[float, float] | None:
    """Peak of a parabola through the largest value and its two neighbours, or None at an end."""
    i = int(np.argmax(y))
    if i == 0 or i == len(y) - 1:
        return None
    a, b, c = np.polyfit(x[i - 1:i + 2], y[i - 1:i + 2], 2)
    if a >= 0:
        return None
    xm = -b / (2 * a)
    return float(xm), float(a * xm * xm + b * xm + c)


def plate_complete(run: dict) -> bool:
    """A plate run counts only if it met its residual targets before the time-limit stop."""
    m = run.get("manifest", {})
    return bool(m.get("converged")) and not m.get("stopped_at_time_limit", False)


def sink_target(run: dict, k: dict) -> int:
    """Iterations a sink run must reach: the larger of its own recorded target and case.yaml's.

    Runs solved before ``iterations_required`` was recorded (the seven stored runs) were solved
    with endTime = sink.iterations = 4000 of case.yaml; for them the study requirement applies.
    """
    return max(int(k["iterations"]), int(run.get("manifest", {}).get("iterations_required", 0)))


def sink_complete(run: dict, k: dict) -> bool:
    """A sink run counts only if it reached its iteration target without the time-limit stop."""
    m = run.get("manifest", {})
    return int(m.get("iterations", 0)) >= sink_target(run, k) and not m.get("stopped_at_time_limit", False)


def screen(nu: float, u_num_pct: float, ref: float, u_d_pct: float) -> dict:
    """Project screen of one fine-grid value against one correlation value.

    Not an ASME V&V 20 validation result: V&V 20 gives an error interval E +/- u_val for
    simulated experimental conditions, and the experimental and input uncertainties are not
    quantified here. Both terms are expressed relative to the correlation value before they
    are combined: u_num (GCI, relative to the simulation) is scaled by nu / ref, and u_D is the
    assumed correlation uncertainty.
    """
    u_num_ref = u_num_pct * abs(nu / ref)
    band = math.hypot(u_num_ref, u_d_pct)
    diff = pct(nu, ref)
    return {"diff_pct": diff, "u_num_ref_pct": u_num_ref, "band_pct": band, "inside": abs(diff) <= band}


# Physical inputs of a plate run besides Ra*: geometry (aspect ratio L/b = 10, entry 3 b), Prandtl
# number and wall temperature difference. Every run of a grid study and of the sweep must have
# case.yaml's values; only Ra* (through nu) and the mesh vary.
PLATE_INPUTS = ("spacing_m", "height_m", "entry_length_m", "depth_m", "delta_t_k", "prandtl")
# The 42 stored plate runs were reduced before plate_inputs was recorded; they were solved with the
# plates block of case.yaml at commit dbf0afe82 (unchanged since), as the stored Ra* 50 coarse
# case_setup.json (tests/cfd/fixtures) records.
LEGACY_PLATE_INPUTS = {"spacing_m": 0.01, "height_m": 0.1, "entry_length_m": 0.03, "depth_m": 0.001,
                       "delta_t_k": 10.0, "prandtl": 0.71}


def check_member(name: str, run: dict, key: str, grid: str, value: str) -> None:
    """A run filed under (key, grid) must be that run: a misplaced record is refused, not regrouped."""
    if run.get("grid") != grid or value != key:
        raise ValueError(f"{name}: the run is {value} {run.get('grid')}; it does not belong under this key")


def check_plate_inputs(cfg: dict, runs: dict) -> None:
    """Each plate run sits under its own Ra* and grid and solves the plate case of case.yaml."""
    p = cfg["plates"]
    for key, by_grid in runs.items():
        for grid, r in by_grid.items():
            name = f"plates Ra* {key} {grid}"
            check_member(name, r, key, grid, ra_key(float(r["ra_star"])))
            saved = r.get("plate_inputs", LEGACY_PLATE_INPUTS)
            wrong = [q for q in PLATE_INPUTS if q not in saved or saved[q] != p[q]]
            if wrong:
                raise ValueError(f"{name}: run inputs {wrong} differ from case.yaml")


def compare_plates(cfg: dict, runs: dict) -> dict:
    """Fine-grid Nu_b against both correlations, GCI from three grids, project screen, optimum.

    A row with any incomplete run (not converged, or stopped at the time limit) keeps its values
    as a diagnostic but gets no grid study, no screen verdict, and suppresses the fitted optimum.
    A run filed under another Ra* or grid, or solved with other plate inputs, is refused.
    """
    p = cfg["plates"]
    check_plate_inputs(cfg, runs)
    grids = grid_names(p["grids"])
    u_d = cfg["correlations"]["assumed_correlation_uncertainty_pct"]
    rows = {}
    for key, by_grid in runs.items():
        if set(grids) - set(by_grid):
            continue
        check_refinement([by_grid[g]["cells"] for g in grids], f"plates Ra* {key}")
        ra = by_grid[grids[-1]]["ra_star"]
        values = [by_grid[g]["Nu_b"] for g in grids]
        fine = values[-1]
        el, bcr = elenbaas(ra), bar_cohen_rohsenow(ra)
        incomplete = [g for g in grids if not plate_complete(by_grid[g])]
        row = {"ra_star": ra, "Nu_fine": fine, "Nu_by_grid": dict(zip(grids, values)),
               "complete": not incomplete, "incomplete_grids": incomplete,
               "elenbaas": el, "diff_elenbaas_pct": pct(fine, el),
               "bar_cohen_rohsenow": bcr, "diff_bcr_pct": pct(fine, bcr),
               "heat_balance_pct": by_grid[grids[-1]].get("heat_balance_pct")}
        if not incomplete:
            study = ht.gci([by_grid[g]["cells"] for g in grids], values, dim=2, length=p["height_m"])
            se, sb = screen(fine, study["uncertainty_pct"], el, u_d), screen(fine, study["uncertainty_pct"], bcr, u_d)
            row |= {"gci": study, "u_num_pct": study["uncertainty_pct"],
                    "screen_band_elenbaas_pct": se["band_pct"], "screen_band_bcr_pct": sb["band_pct"],
                    "inside_screen_elenbaas": se["inside"], "inside_screen_bcr": sb["inside"]}
            if study.get("status") == "monotone":
                row["Nu_extrapolated"] = study["extrapolated"]
        rows[key] = row
    # the optimum fit and the interpolation below need neighbours in increasing Ra*, whatever the
    # order the runs were reduced or listed in
    rows = dict(sorted(rows.items(), key=lambda kv: kv[1]["ra_star"]))
    out = {"rows": rows}
    refs = {"bar_cohen_rohsenow": optimum(bar_cohen_rohsenow), "elenbaas": optimum(elenbaas)}
    opt: dict = {"correlations": refs}
    bad = [k for k, r in rows.items() if not r["complete"]]
    if bad:
        opt["suppressed"] = f"incomplete runs at Ra* {', '.join(bad)}"
    elif len(rows) >= 3:
        ras = [r["ra_star"] for r in rows.values()]
        score = [r["Nu_fine"] / math.sqrt(r["ra_star"]) for r in rows.values()]
        pk = parabola_peak([math.log(x) for x in ras], score)
        if pk:
            ra_opt = math.exp(pk[0])
            opt["cfd"] = {"ra_star": ra_opt, "b_p14": ra_opt**0.25, "nu": pk[1] * math.sqrt(ra_opt)}
            opt["diff_b_opt_pct"] = {k: pct(ra_opt**0.25, v["b_p14"]) for k, v in refs.items()}
            opt["diff_b_opt_paper_2_714_pct"] = pct(ra_opt**0.25, 2.714)
            opt["diff_nu_opt_pct"] = {k: pct(opt["cfd"]["nu"], v["nu"]) for k, v in refs.items()}
            # heat per unit width of this work's curve at each correlation optimum, against its own peak;
            # None (unavailable) where that optimum lies outside the sampled Ra* range
            lx = [math.log(x) for x in ras]
            opt["heat_at_reference_optimum_pct"] = {
                k: pct(float(np.interp(math.log(v["ra_star"]), lx, score)), pk[1])
                if lx[0] <= math.log(v["ra_star"]) <= lx[-1] else None for k, v in refs.items()}
    if rows:
        out["optimum"] = opt
    return out


def sink_reference(cfg: dict, spacing_mm: float, gravity: float | None = None) -> dict:
    """Correlation heat per unit width for an isothermal fin (efficiency 1) at the base temperature.

    ``gravity`` is the value the run used (default: case.yaml).
    """
    k = cfg["sink"]
    g = k["gravity"] if gravity is None else gravity
    s, t = spacing_mm / 1000.0, k["fin_thickness_m"]
    dt = k["t_base_k"] - k["t_ambient_k"]
    pr = sink_air_props(k, k["t_ambient_k"] + dt / 2)
    big_p = g * pr["beta"] * dt / (pr["nu"] * pr["alpha"] * k["fin_height_flow_m"])
    ra = big_p * s**4
    area = k["fin_height_flow_m"] * k["fin_length_m"]
    out = {"P_per_m4": big_p, "Ra_star_base_reference": ra}
    for name, fn in (("elenbaas", elenbaas), ("bar_cohen_rohsenow", bar_cohen_rohsenow)):
        out[f"q_fins_per_width_{name}"] = fn(ra) * pr["k"] / s * dt * area / ((t + s) / 2)
    return out


# Inputs of the seven runs reduced before reference_inputs was recorded: the sink block of case.yaml
# they were solved with (commit dbf0afe82, unchanged since). Fixed here so that an edit of the live
# YAML cannot be mistaken for the case those runs solved.
LEGACY_SINK_INPUTS = {"fin_height_flow_m": 0.05, "fin_length_m": 0.02, "fin_thickness_m": 0.001,
                      "t_ambient_k": 300.0, "t_base_k": 310.0, "p_ambient_pa": 1.0e5, "gravity": 9.81,
                      "air": {"molar_mass": 28.96, "cp": 1007.0, "mu": 1.846e-5, "k": 0.0263},
                      "front_gap_m": 0.01, "entry_length_m": 0.015, "fin": {"k": 200.0, "rho": 2700.0, "cp": 900.0}}
# Every physical input a sink run is solved with: the references use the first eight; the fin
# material, front gap and entry length change the solution, so a run that differs in any of them
# is a different case and cannot enter the sweep or the grid study.
REFERENCE_INPUTS = ("fin_height_flow_m", "fin_length_m", "fin_thickness_m", "t_ambient_k", "t_base_k",
                    "p_ambient_pa", "gravity", "air", "front_gap_m", "entry_length_m", "fin")


def check_sink_inputs(cfg: dict, runs: dict) -> None:
    """Every stored run must describe the physical case the references are computed for.

    The references (Ra*, correlation heat, optimum spacing) come from case.yaml. A run is
    compared only if (1) its gravity equals case.yaml's; (2) all its saved physical inputs
    (REFERENCE_INPUTS, including fin material, front gap and entry length) equal case.yaml's, so
    the runs of one grid study or sweep solve one case (runs without them are held to LEGACY_SINK_INPUTS, the inputs they were solved
    with); and (3) its own base Ra*, wetted fin area and unit width,
    computed from the setup it was solved with, equal the values case.yaml gives. Check (3)
    covers the runs reduced before the inputs were recorded; the stored values have six
    significant digits, hence the 1e-5 relative tolerance.
    """
    k = cfg["sink"]
    g = float(k["gravity"])
    t, length, h = k["fin_thickness_m"], k["fin_height_flow_m"], k["fin_length_m"]
    for key, by_grid in runs.items():
        for grid, r in by_grid.items():
            name = f"sink s = {key} mm {grid}"
            check_member(name, r, key, grid, f"{float(r['spacing_mm']):g}")
            if "gravity" not in r:
                raise ValueError(f"{name}: run does not record its gravity")
            if not math.isclose(float(r["gravity"]), g, rel_tol=1e-9):
                raise ValueError(f"{name}: run gravity {r['gravity']} differs from case.yaml {g}")
            saved = r.get("reference_inputs", LEGACY_SINK_INPUTS)
            wrong = [q for q in REFERENCE_INPUTS if q not in saved or saved[q] != k[q]]
            if wrong:
                raise ValueError(f"{name}: run inputs {wrong} differ from case.yaml")
            spacing = r["spacing_mm"] / 1000.0
            expect = {"Ra_star_base": sink_reference(cfg, r["spacing_mm"], g)["Ra_star_base_reference"],
                      "fin_area_m2": length * h + t / 2 * (length + h), "unit_width_m": (t + spacing) / 2}
            off = {q: (r[q], v) for q, v in expect.items() if q in r and not math.isclose(r[q], v, rel_tol=1e-5)}
            if off:
                raise ValueError(f"{name}: run (stored, case.yaml) {off} differ; not the case of case.yaml")


def compare_sink(cfg: dict, runs: dict) -> dict:
    k = cfg["sink"]
    check_sink_inputs(cfg, runs)
    sweep_grid, grids = k["sweep_grid"], grid_names(k["grids"])
    t = k["fin_thickness_m"]
    u_d = cfg["correlations"]["assumed_correlation_uncertainty_pct"]
    sweep = {}
    for key, by_grid in sorted(runs.items(), key=lambda kv: float(kv[0])):
        if sweep_grid not in by_grid:
            continue
        run = by_grid[sweep_grid]
        ref = sink_reference(cfg, run["spacing_mm"], run["gravity"])
        r = {**ref, **run, "complete": sink_complete(run, k)}
        r |= {"elenbaas": elenbaas(r["Ra_star_fin"]), "bar_cohen_rohsenow": bar_cohen_rohsenow(r["Ra_star_fin"])}
        r["diff_elenbaas_pct"] = pct(r["Nu_b_fin"], r["elenbaas"])
        r["diff_bcr_pct"] = pct(r["Nu_b_fin"], r["bar_cohen_rohsenow"])
        r["diff_q_fins_bcr_pct"] = pct(r["q_fins_per_width_W_m"], ref["q_fins_per_width_bar_cohen_rohsenow"])
        sweep[key] = r
    out: dict = {"sweep": sweep}
    if sweep:
        big_p = next(iter(sweep.values()))["P_per_m4"]
        p14 = big_p**0.25
        refs = {"bar_cohen_rohsenow_thin": 2.714 / p14 * 1000,
                "bar_cohen_rohsenow_with_t": optimum(bar_cohen_rohsenow, t * p14)["b_p14"] / p14 * 1000,
                "elenbaas_with_t": optimum(elenbaas, t * p14)["b_p14"] / p14 * 1000}
        opt: dict = {"reference_mm": refs}
        bad = [key for key, v in sweep.items() if not v["complete"]]
        if bad:
            opt["suppressed"] = f"incomplete runs at s = {', '.join(bad)} mm"
        else:
            xs = [math.log(v["spacing_mm"]) for v in sweep.values()]
            for label, field in (("cfd_total", "q_per_width_W_m"), ("cfd_fins", "q_fins_per_width_W_m")):
                pk = parabola_peak(xs, [v[field] for v in sweep.values()])
                if pk:
                    opt[label] = {"spacing_mm": math.exp(pk[0]), "q_per_width_W_m": pk[1],
                                  "diff_pct": {n: pct(math.exp(pk[0]), v) for n, v in refs.items()}}
        out["optimum"] = opt
    study_key = f"{k['study_spacing_mm']:g}"
    by_grid = runs.get(study_key, {})
    if not set(grids) - set(by_grid):
        incomplete = [x for x in grids if not sink_complete(by_grid[x], k)]
        if incomplete:
            out["grid_study"] = {"spacing_mm": k["study_spacing_mm"], "by_grid": by_grid,
                                 "suppressed": f"incomplete runs on the {', '.join(incomplete)} grid"}
            return out
        check_refinement([by_grid[x]["cells"] for x in grids], f"sink s = {study_key} mm")
        g = {}
        for q in ("Nu_b_fin", "Q_total_W", "fin_efficiency"):
            g[q] = ht.gci([by_grid[x]["cells"] for x in grids], [by_grid[x][q] for x in grids], dim=3,
                          length=k["fin_height_flow_m"])
        fine = by_grid[grids[-1]]
        nu, u_num = fine["Nu_b_fin"], g["Nu_b_fin"]["uncertainty_pct"]
        el, bcr = elenbaas(fine["Ra_star_fin"]), bar_cohen_rohsenow(fine["Ra_star_fin"])
        se, sb = screen(nu, u_num, el, u_d), screen(nu, u_num, bcr, u_d)
        out["grid_study"] = {"spacing_mm": k["study_spacing_mm"], "by_grid": by_grid, "gci": g,
                             "Nu_fine": nu, "Ra_star_fin": fine["Ra_star_fin"],
                             "elenbaas": el, "bar_cohen_rohsenow": bcr,
                             "diff_elenbaas_pct": se["diff_pct"], "diff_bcr_pct": sb["diff_pct"],
                             "screen_band_elenbaas_pct": se["band_pct"], "screen_band_bcr_pct": sb["band_pct"],
                             "inside_screen_elenbaas": se["inside"], "inside_screen_bcr": sb["inside"]}
    return out


def collect(root: Path, cfg: dict) -> tuple[dict, dict]:
    plates: dict = {}
    for ra in cfg["plates"]["rayleigh_star"]:
        for grid in cfg["plates"]["grids"]:
            case = plate_case(root, ra, grid)
            if (case / "manifest.json").is_file():
                row = reduce_plate_case(case)
                row["manifest"] = json.loads((case / "manifest.json").read_text(encoding="utf-8"))
                plates.setdefault(ra_key(ra), {})[grid] = row
    sink: dict = {}
    for case in sorted((root / "sink").glob("s*mm_*")) if (root / "sink").is_dir() else []:
        if (case / "manifest.json").is_file():
            row = reduce_sink_case(case)
            # One folder per (spacing, grid): a copy such as s7.5mm_coarse.old would otherwise
            # replace the run of the same key, or stand in for a missing one.
            home = sink_case(root, row["spacing_mm"], row["grid"])
            if case != home:
                raise ValueError(f"{case.name}: holds the s = {row['spacing_mm']:g} mm {row['grid']} run "
                                 f"but is not the case folder {home.name}; move it out of {root / 'sink'}")
            row["manifest"] = json.loads((case / "manifest.json").read_text(encoding="utf-8"))
            row["cells"] = row["manifest"]["cells"]
            sink.setdefault(f"{row['spacing_mm']:g}", {})[row["grid"]] = row
    return plates, sink


def _gci_text(g: dict) -> str:
    if g.get("status") == "monotone":
        return f"p = {g['observed_order']:.2f}, GCI {g['uncertainty_pct']:.2f} %"
    if g.get("status") == "oscillatory":
        return f"oscillatory, 3 x spread {g['uncertainty_pct']:.2f} %"
    return f"no order, 3 x spread {g['uncertainty_pct']:.2f} %"


def markdown(cfg: dict, plates: dict, sink: dict, cp: dict, cs: dict) -> str:
    yes = {True: "yes", False: "**no**"}
    grids = grid_names(cfg["plates"]["grids"])
    sink_grids = grid_names(cfg["sink"]["grids"])
    u_d = cfg["correlations"]["assumed_correlation_uncertainty_pct"]
    lines = ["# HT-00c results (generated by `ht00c_parallel_plates.py reduce`)", "",
             "| Ra* | Nu_b coarse | medium | fine | Grid study | Elenbaas (1942) | Diff. | Bar-Cohen and "
             "Rohsenow (1984) | Diff. | Screen band (E / BCR) | Inside project screen (E / BCR) | "
             "Heat balance, fine |",
             "|---:|---:|---:|---:|---|---:|---:|---:|---:|---|---|---:|"]
    for key, r in cp["rows"].items():
        n = r["Nu_by_grid"]
        hb = r["heat_balance_pct"]
        if r["complete"]:
            study = _gci_text(r["gci"])
            band = f"{r['screen_band_elenbaas_pct']:.2f} / {r['screen_band_bcr_pct']:.2f} %"
            verdict = f"{yes[r['inside_screen_elenbaas']]} / {yes[r['inside_screen_bcr']]}"
        else:
            study = f"**incomplete run ({', '.join(r['incomplete_grids'])}): diagnostic only**"
            band, verdict = "", "none (incomplete)"
        lines.append(f"| {key} | {n[grids[0]]:.4f} | {n[grids[1]]:.4f} | {n[grids[2]]:.4f} | {study} "
                     f"| {r['elenbaas']:.4f} | {r['diff_elenbaas_pct']:+.1f} % | {r['bar_cohen_rohsenow']:.4f} "
                     f"| {r['diff_bcr_pct']:+.1f} % | {band} | {verdict} "
                     f"| {'' if hb is None else f'{hb:+.2f} %'} |")
    lines += ["", "Table A. Isothermal plates, mean Nusselt number of one plate face on three grids. Diff. = fine "
              "grid minus correlation, over the correlation. Project screen (a project comparison, not an ASME "
              "V&V 20 validation result): |Diff.| against sqrt(u_num^2 + u_D^2), both relative to the correlation "
              "value; u_num is the fine-grid GCI scaled by Nu_fine / Nu_correlation, and u_D = "
              f"{u_d:g} % is an assumed correlation uncertainty. V&V 20 gives an error interval for simulated "
              "experimental conditions; experimental and input uncertainties are not quantified here. A row with "
              "a run that did not converge or was stopped at the time limit has no grid study and no verdict. "
              "Heat balance: heat carried out of the top opening against the plate heat.", ""]
    opt = cp.get("optimum", {})
    if "suppressed" in opt:
        lines += [f"Table B. Optimum spacing of thin isothermal plates: not fitted ({opt['suppressed']}).", ""]
    if "cfd" in opt:
        c, refs = opt["cfd"], opt["correlations"]

        def at_ref(name):
            v = opt["heat_at_reference_optimum_pct"][name]
            return "unavailable (outside sampled Ra*)" if v is None else f"{100 + v:.1f} %"

        lines += ["| Quantity | This work (fine grid) | Bar-Cohen and Rohsenow | Diff. | From Elenbaas | Diff. |",
                  "|---|---:|---:|---:|---:|---:|",
                  f"| b_opt P^(1/4) | {c['b_p14']:.3f} | {refs['bar_cohen_rohsenow']['b_p14']:.3f} "
                  f"| {opt['diff_b_opt_pct']['bar_cohen_rohsenow']:+.1f} % | {refs['elenbaas']['b_p14']:.3f} "
                  f"| {opt['diff_b_opt_pct']['elenbaas']:+.1f} % |",
                  f"| Nu_b at b_opt | {c['nu']:.3f} | {refs['bar_cohen_rohsenow']['nu']:.3f} "
                  f"| {opt['diff_nu_opt_pct']['bar_cohen_rohsenow']:+.1f} % | {refs['elenbaas']['nu']:.3f} "
                  f"| {opt['diff_nu_opt_pct']['elenbaas']:+.1f} % |",
                  f"| Heat per unit width at that b_opt, this work's curve | 100 % (peak) | "
                  f"{at_ref('bar_cohen_rohsenow')} | | {at_ref('elenbaas')} | |", "",
                  "Table B. Optimum spacing of thin isothermal plates: the largest heat per unit array width, "
                  "i.e. the peak of Nu_b / sqrt(Ra*). This work: parabola in ln Ra* through the largest fine-grid "
                  "value and its neighbours. Bar-Cohen and Rohsenow give 2.714 and 1.31 (this work against 2.714: "
                  f"{opt['diff_b_opt_paper_2_714_pct']:+.1f} %). Last row: this work's "
                  "heat per unit width at each correlation's optimum, linear in ln Ra* between fine-grid points.", ""]
    if cs.get("sweep"):
        lines += ["| s (mm) | Ra* (fin dT) | Nu_b, fin | Elenbaas | Diff. | BCR | Diff. | Fin efficiency | "
                  "q fins (W/m) | q fins BCR, eta = 1 (W/m) | Diff. | q fins + base (W/m) | Heat balance | Drift |",
                  "|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|"]
        for key, r in cs["sweep"].items():
            mark = "" if r["complete"] else " (incomplete, diagnostic)"
            lines.append(f"| {key}{mark} | {r['Ra_star_fin']:.1f} | {r['Nu_b_fin']:.4f} | {r['elenbaas']:.4f} "
                         f"| {r['diff_elenbaas_pct']:+.1f} % | {r['bar_cohen_rohsenow']:.4f} | {r['diff_bcr_pct']:+.1f} % "
                         f"| {r['fin_efficiency']:.4f} | {r['q_fins_per_width_W_m']:.3f} "
                         f"| {r['q_fins_per_width_bar_cohen_rohsenow']:.3f} | {r['diff_q_fins_bcr_pct']:+.1f} % "
                         f"| {r['q_per_width_W_m']:.3f} | {r['heat_balance_pct']:+.2f} % | {r['drift_pct']:.3f} % |")
        lines += ["", f"Table C. Plate-fin heat sink, {cfg['sink']['sweep_grid']} grid: Nu_b of the fin face "
                  "(heat over wetted fin area, fin mean temperature) against the correlations at the Ra* of the "
                  "fin mean temperature; heat per unit sink width against Bar-Cohen and Rohsenow for an isothermal "
                  "fin at the base temperature. Heat balance: heat convected out of the openings against the wall "
                  "heat. Drift: change of the wall heat between the last two 200-iteration windows.", ""]
        o = cs.get("optimum", {})
        if "suppressed" in o:
            lines += [f"Heat-sink optimum fin spacing not fitted ({o['suppressed']}).", ""]
        refs = o.get("reference_mm", {})
        lines += ["| Optimum spacing | s_opt (mm) | Diff. to BCR thin (2.714 P^-1/4) | Diff. to BCR with t | "
                  "Diff. to Elenbaas with t |", "|---|---:|---:|---:|---:|"]
        for label in ("cfd_total", "cfd_fins"):
            if label in o:
                d = o[label]["diff_pct"]
                lines.append(f"| This work, {'fins and base' if label == 'cfd_total' else 'fins only'} "
                             f"| {o[label]['spacing_mm']:.2f} | {d['bar_cohen_rohsenow_thin']:+.1f} % "
                             f"| {d['bar_cohen_rohsenow_with_t']:+.1f} % | {d['elenbaas_with_t']:+.1f} % |")
        if refs:
            lines.append(f"| Reference values | BCR thin {refs['bar_cohen_rohsenow_thin']:.2f}, BCR with t "
                         f"{refs['bar_cohen_rohsenow_with_t']:.2f}, Elenbaas with t {refs['elenbaas_with_t']:.2f} "
                         "| | | |")
        lines += ["", "Table D. Heat-sink optimum fin spacing: parabola in ln s through the largest heat per unit "
                  "width and its neighbours, against the correlation optima at the base temperature difference "
                  "(with t: the fin thickness counted in the pitch).", ""]
    gs = cs.get("grid_study")
    if gs and "suppressed" in gs:
        lines += [f"Table E. Heat-sink grid study at s = {gs['spacing_mm']:g} mm: not evaluated "
                  f"({gs['suppressed']}).", ""]
    elif gs:
        lines += ["| Quantity | " + " | ".join(sink_grids) + " | Grid study |",
                  "|---|" + "---:|" * len(sink_grids) + "---|"]
        for q, fmt in (("Nu_b_fin", ".4f"), ("Q_total_W", ".5f"), ("fin_efficiency", ".4f")):
            vals = " | ".join(f"{gs['by_grid'][g][q]:{fmt}}" for g in sink_grids)
            lines.append(f"| {q} | {vals} | {_gci_text(gs['gci'][q])} |")
        cells = " | ".join(str(gs["by_grid"][g]["cells"]) for g in sink_grids)
        lines.append(f"| cells | {cells} | |")
        lines += ["", f"Table E. Heat-sink grid study at s = {gs['spacing_mm']:g} mm. Fine grid Nu_b "
                  f"{gs['Nu_fine']:.4f} at Ra* {gs['Ra_star_fin']:.1f}: Elenbaas {gs['elenbaas']:.4f} "
                  f"({gs['diff_elenbaas_pct']:+.1f} %), Bar-Cohen and Rohsenow {gs['bar_cohen_rohsenow']:.4f} "
                  f"({gs['diff_bcr_pct']:+.1f} %); project screen band {gs['screen_band_elenbaas_pct']:.2f} / "
                  f"{gs['screen_band_bcr_pct']:.2f} % (relative to each correlation), inside: "
                  f"{yes[gs['inside_screen_elenbaas']]} / {yes[gs['inside_screen_bcr']]}.", ""]
    lines += ["| Run | Grid | Cells | Ranks | Iterations | Status | Solver wall time (s) |",
              "|---|---|---:|---:|---:|---|---:|"]
    for key, by_grid in plates.items():
        for g, r in by_grid.items():
            m = r["manifest"]
            status = ("converged" if plate_complete(r) else "**incomplete**: "
                      + ("stopped at time limit" if m.get("stopped_at_time_limit") else "not converged"))
            lines.append(f"| plates Ra* {key} | {g} | {m['cells']} | 1 | {m['iterations']} "
                         f"| {status} | {m['solver_wall_s']:.1f} |")
    for key, by_grid in sorted(sink.items(), key=lambda kv: float(kv[0])):
        for g, r in by_grid.items():
            m = r["manifest"]
            need = sink_target(r, cfg["sink"])
            status = (f"{m['iterations']} of {need} iterations" if sink_complete(r, cfg["sink"]) else
                      f"**incomplete**: {m['iterations']} of {need} iterations "
                      f"({100 * m['iterations'] / need:.1f} % of target)"
                      + (", stopped at time limit" if m.get("stopped_at_time_limit") else ""))
            lines.append(f"| sink s = {key} mm | {g} | {m['cells']} | {m['ranks']} | {m['iterations']} "
                         f"| {status} | {m['solver_wall_s']:.1f} |")
    lines += ["", "Table F. Every run and its solver wall time (CPU model in each manifest of results.json). "
              "Incomplete runs stay listed as diagnostics; they get no verdict, grid study or fitted optimum.", ""]
    return "\n".join(lines)


def expected_runs(cfg: dict) -> tuple[set, set]:
    """(Ra* key, grid) and (spacing key, grid) of every run the canonical record holds."""
    p, k = cfg["plates"], cfg["sink"]
    plates = {(ra_key(ra), g) for ra in p["rayleigh_star"] for g in p["grids"]}
    sink = {(f"{s:g}", k["sweep_grid"]) for s in k["spacings_mm"]}
    sink |= {(f"{k['study_spacing_mm']:g}", g) for g in k["grids"]}
    return plates, sink


def reduce(root: Path, cfg: dict) -> tuple[dict, dict]:
    """results.json and results.md from the raw runs under ``root``.

    The canonical record beside case.yaml is replaced only when ``root`` holds every run of
    case.yaml. No runs at all: nothing is written. Some runs: the reduction goes to
    ``root/results.partial.json`` and ``.md`` and the canonical record is left as it is.
    """
    plates, sink = collect(root, cfg)
    want_p, want_s = expected_runs(cfg)
    have_p = {(key, g) for key, by_grid in plates.items() for g in by_grid}
    have_s = {(key, g) for key, by_grid in sink.items() for g in by_grid}
    if not have_p and not have_s:
        raise SystemExit(f"no runs under {root}: nothing reduced, {DOC / 'results.json'} left as it is")
    cp, cs = compare_plates(cfg, plates), compare_sink(cfg, sink)
    missing = sorted(want_p - have_p) + sorted(want_s - have_s)
    if missing:
        write_results(cfg, plates, sink, cp, cs, root, "results.partial")
        print(f"{len(missing)} of {len(want_p) + len(want_s)} runs missing under {root} (first: {missing[:3]}); "
              f"partial reduction written to {root / 'results.partial.json'}, canonical record left as it is",
              file=sys.stderr)
    else:
        write_results(cfg, plates, sink, cp, cs)
    return cp, cs


def case_values(values: list[float], what: str) -> None:
    """Each value must name its own case folder: ``:g`` keeps six significant digits."""
    for v in values:
        if float(f"{v:g}") != v:
            raise SystemExit(f"{what} {v!r} has more digits than its case folder name {v:g}; "
                             "it would share (and delete) that case")


def unique_jobs(todo: list[tuple[float, str]], what: str) -> list[tuple[float, str]]:
    names = [(f"{v:g}", g) for v, g in todo]
    dup = sorted({n for n in names if names.count(n) > 1})
    if dup:
        raise SystemExit(f"{what}: the same case is asked for twice: {dup}")
    return todo


def plate_jobs(p: dict, ras: list[float] | None, grids: list[str] | None) -> list[tuple[float, str]]:
    """(Ra*, grid) pairs to run: exactly the named ones, all of case.yaml when no filter is given."""
    if ras is not None and not ras or grids is not None and not grids:
        raise SystemExit("an empty --ra or --grid filter names no case")
    ras = p["rayleigh_star"] if ras is None else ras
    case_values(ras, "Ra*")         # named or from case.yaml
    unknown = sorted(set(grids or []) - set(p["grids"]))
    if unknown:
        raise SystemExit(f"unknown plate grid(s): {unknown}")
    todo = [(ra, g) for ra in ras for g in (grids or p["grids"])]
    todo.sort(key=lambda t: (-p["grids"][t[1]][0], t[0]))       # fine and slow (low Ra*) first
    return unique_jobs(todo, "plates")


def sink_jobs(k: dict, spacings: list[float] | None, grids: list[str] | None) -> list[tuple[float, str]]:
    """(spacing, grid) pairs to run.

    Explicit ``--spacing`` runs exactly those spacings on the given grids (sweep grid by default);
    the grid-study runs at ``study_spacing_mm`` are added only to the default sweep, so a filtered
    call never rebuilds (and erases) a case it did not name.
    """
    if spacings is not None and not spacings or grids is not None and not grids:
        raise SystemExit("an empty --spacing or --grid filter names no case")
    unknown = sorted(set(grids or []) - set(k["grids"]))
    if unknown:
        raise SystemExit(f"unknown sink grid(s): {unknown}")
    if spacings:
        todo = [(s, g) for s in spacings for g in (grids or [k["sweep_grid"]])]
    else:
        todo = [(s, k["sweep_grid"]) for s in k["spacings_mm"]]
        todo += [(k["study_spacing_mm"], g) for g in k["grids"] if g != k["sweep_grid"]]
        if grids:
            todo = [t for t in todo if t[1] in grids]
    case_values([s for s, _ in todo], "spacing")
    return unique_jobs(sorted(todo, key=lambda t: -k["grids"][t[1]]), "sink")


def report(cfg: dict) -> tuple[dict, dict]:
    """Comparisons and results.md again from the runs stored in results.json (no raw fields needed)."""
    stored = json.loads((DOC / "results.json").read_text(encoding="utf-8"))
    plates, sink = stored["plates"]["runs"], stored["sink"]["runs"]
    cp, cs = compare_plates(cfg, plates), compare_sink(cfg, sink)
    write_results(cfg, plates, sink, cp, cs)
    return cp, cs


def write_results(cfg: dict, plates: dict, sink: dict, cp: dict, cs: dict, out: Path | None = None,
                  stem: str = "results") -> None:
    out = DOC if out is None else out      # read at call time, so a redirected DOC is honoured
    # ten significant digits so that a replay from the stored runs reproduces the displayed digits
    def tidy(v):
        if isinstance(v, float):
            return float(f"{v:.10g}")
        if isinstance(v, dict):
            return {k: tidy(x) for k, x in v.items()}
        return [tidy(x) for x in v] if isinstance(v, (list, tuple)) else v

    data = {"case": cfg["id"], "plates": {"comparison": cp, "runs": plates}, "sink": {"comparison": cs, "runs": sink}}
    (out / f"{stem}.json").write_text(json.dumps(tidy(data), indent=2) + "\n", encoding="utf-8")
    (out / f"{stem}.md").write_text(markdown(cfg, plates, sink, cp, cs), encoding="utf-8")


def run_pool(jobs: list, workers: int) -> None:
    with ThreadPoolExecutor(max_workers=max(1, workers)) as pool:
        for job in [pool.submit(*j) for j in jobs]:
            job.result()


def main() -> None:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("action", choices=["plates", "sink", "reduce", "report", "all"])
    # nargs="+": a filter given with no value (an empty shell list) is an error, not "everything"
    ap.add_argument("--ra", nargs="+", type=float, help="Part A channel Rayleigh numbers (default: case.yaml)")
    ap.add_argument("--spacing", nargs="+", type=float, help="Part B fin spacings in mm (default: case.yaml)")
    ap.add_argument("--grid", nargs="+")
    ap.add_argument("--jobs", type=int, default=6, help="Part A cases at a time (one core each)")
    ap.add_argument("--sink-jobs", type=int, default=2, help="Part B cases at a time (sink.ranks cores each)")
    ap.add_argument("--root", type=Path, default=ht.DEFAULT_RUN_ROOT / "ht-00c")
    a = ap.parse_args()
    # a filter the action does not use is an error, not ignored: "sink --ra 5 --grid fine" queued the
    # 7.5 mm fine grid-study case, whose folder the rebuild then deletes
    uses = {"plates": {"ra", "grid"}, "sink": {"spacing", "grid"}, "all": {"ra", "spacing", "grid"}}
    misplaced = [f"--{f}" for f in ("ra", "spacing", "grid")
                 if getattr(a, f) is not None and f not in uses.get(a.action, set())]
    if misplaced:
        ap.error(f"{', '.join(misplaced)} does not apply to '{a.action}'")
    cfg = load()
    a.root.mkdir(parents=True, exist_ok=True)
    p, k = cfg["plates"], cfg["sink"]
    # every job list is checked before any case is deleted or solved
    plate_todo = plate_jobs(p, a.ra, a.grid) if a.action in ("plates", "all") else []
    sink_todo = sink_jobs(k, a.spacing, a.grid) if a.action in ("sink", "all") else []
    if a.action in ("plates", "sink", "all"):
        env = ht.foam_env()
    if plate_todo:
        run_pool([(run_plate, a.root, p, env, ra, g) for ra, g in plate_todo], min(a.jobs, ht.MAX_RANKS))
    if sink_todo:
        workers = max(1, min(a.sink_jobs, ht.MAX_RANKS // int(k["ranks"])))
        run_pool([(run_sink, a.root, k, env, s, g) for s, g in sink_todo], workers)
    if a.action in ("reduce", "all", "report"):
        cp, cs = reduce(a.root, cfg) if a.action != "report" else report(cfg)
        print(json.dumps({"plates": {k: [round(v["diff_elenbaas_pct"], 2), round(v["diff_bcr_pct"], 2)]
                                     for k, v in cp["rows"].items()},
                          "plate_optimum": cp.get("optimum", {}).get("cfd"),
                          "sink_optimum": cs.get("optimum")}, indent=1, default=float))


if __name__ == "__main__":
    main()
