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

Raw fields stay in ``--root`` (default ~/ws/_runs/cfd/ht-00c) and are not in git;
``reduce`` writes results.json and results.md beside case.yaml.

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


def load() -> dict:
    cfg = yaml.safe_load((DOC / "case.yaml").read_text(encoding="utf-8"))

    def floats(d):  # YAML 1.1 reads 1.0e-7 (no exponent sign) as text
        return {k: floats(v) if isinstance(v, dict) else (float(v) if isinstance(v, str) and re.fullmatch(
            r"[-+]?\d[\d.]*e[-+]?\d+", v) else v) for k, v in d.items()}

    return floats(cfg)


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
    # Reference height at the outlet: p = p_rgh there for any local density, so the top opening
    # sees the ambient pressure; the inlet takes in ambient air, for which p_rgh is uniform.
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


def run_plate(root: Path, p: dict, env: dict, ra: float, grid: str) -> dict:
    case = plate_case(root, ra, grid)
    ht.fresh(case)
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
    return {"ra_star": setup["ra_star"], "grid": setup["grid"], "cells": setup["cells"], **out}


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
                                        "entry_length_m", "t_ambient_k", "t_base_k", "p_ambient_pa")},
             "air": a, "fin": fin}
    (case / "case_setup.json").write_text(json.dumps(setup, indent=2) + "\n", encoding="utf-8")
    return setup


def run_sink(root: Path, k: dict, env: dict, spacing_mm: float, grid: str) -> dict:
    case = sink_case(root, spacing_mm, grid)
    ht.fresh(case)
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
    record |= {"stopped_at_time_limit": stopped, "mesh": quality,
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
    carried = 0.0
    for o in ("inlet", "outlet", "front"):
        sum_phi_t = fo_history(case, f"{o}Heat", region="air")[-1][-1]
        sum_phi = fo_history(case, f"{o}Flow", region="air")[-1][-1]
        carried += cp * (sum_phi_t - t_amb * sum_phi)
    width = (t + spacing) / 2
    d_fin, d_base = t_fin - t_amb, t_b - t_amb

    def gap_numbers(dt):
        pr = sink_air_props({"air": s["air"], "p_ambient_pa": s["p_ambient_pa"]}, t_amb + dt / 2)
        ra = 9.81 * pr["beta"] * dt * spacing**4 / (pr["nu"] * pr["alpha"] * length)
        return ra, pr

    ra_fin, pr = gap_numbers(d_fin)
    ra_base, _ = gap_numbers(d_base)
    nu_fin = q_fin / area * spacing / (pr["k"] * d_fin)
    return {"spacing_mm": s["spacing_mm"], "grid": s["grid"],
            "Q_fin_W": q_fin, "Q_base_W": q_base, "Q_total_W": q_fin + q_base,
            "Q_carried_W": carried, "heat_balance_pct": pct(carried, q_fin + q_base),
            "drift_pct": max(fin_set["drift_pct"], base_set["drift_pct"]),
            "fin_area_m2": area, "T_fin_mean_K": t_fin, "T_fin_min_K": t_fin_min,
            "fin_efficiency": d_fin / d_base, "Ra_star_fin": ra_fin, "Ra_star_base": ra_base,
            "Nu_b_fin": nu_fin,
            "q_per_width_W_m": (q_fin + q_base) / width, "q_fins_per_width_W_m": q_fin / width,
            "unit_width_m": width}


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


def compare_plates(cfg: dict, runs: dict) -> dict:
    """Fine-grid Nu_b against both correlations, GCI from three grids, ASME V&V 20 test, optimum."""
    p = cfg["plates"]
    grids = list(p["grids"])
    u_d = cfg["correlations"]["assumed_correlation_uncertainty_pct"]
    rows = {}
    for key, by_grid in runs.items():
        if set(grids) - set(by_grid):
            continue
        ra = by_grid[grids[-1]]["ra_star"]
        values = [by_grid[g]["Nu_b"] for g in grids]
        study = ht.gci([by_grid[g]["cells"] for g in grids], values, dim=2, length=p["height_m"])
        fine = values[-1]
        el, bcr = elenbaas(ra), bar_cohen_rohsenow(ra)
        u_val = math.hypot(study["uncertainty_pct"], u_d)
        rows[key] = {"ra_star": ra, "Nu_fine": fine, "Nu_by_grid": dict(zip(grids, values)), "gci": study,
                     "elenbaas": el, "diff_elenbaas_pct": pct(fine, el),
                     "bar_cohen_rohsenow": bcr, "diff_bcr_pct": pct(fine, bcr),
                     "u_num_pct": study["uncertainty_pct"], "u_val_pct": u_val,
                     "within_u_val_elenbaas": abs(pct(fine, el)) <= u_val,
                     "within_u_val_bcr": abs(pct(fine, bcr)) <= u_val,
                     "heat_balance_pct": by_grid[grids[-1]].get("heat_balance_pct")}
        if study.get("status") == "monotone":
            rows[key]["Nu_extrapolated"] = study["extrapolated"]
    out = {"rows": rows}
    if len(rows) >= 3:
        ras = [r["ra_star"] for r in rows.values()]
        score = [r["Nu_fine"] / math.sqrt(r["ra_star"]) for r in rows.values()]
        pk = parabola_peak([math.log(x) for x in ras], score)
        refs = {"bar_cohen_rohsenow": optimum(bar_cohen_rohsenow), "elenbaas": optimum(elenbaas)}
        opt = {"correlations": refs}
        if pk:
            ra_opt = math.exp(pk[0])
            opt["cfd"] = {"ra_star": ra_opt, "b_p14": ra_opt**0.25, "nu": pk[1] * math.sqrt(ra_opt)}
            opt["diff_b_opt_pct"] = {k: pct(ra_opt**0.25, v["b_p14"]) for k, v in refs.items()}
            opt["diff_nu_opt_pct"] = {k: pct(opt["cfd"]["nu"], v["nu"]) for k, v in refs.items()}
            # heat per unit width of this work's curve at each correlation optimum, against its own peak
            lx = [math.log(x) for x in ras]
            opt["heat_at_reference_optimum_pct"] = {
                k: pct(float(np.interp(math.log(v["ra_star"]), lx, score)), pk[1]) for k, v in refs.items()}
        out["optimum"] = opt
    return out


def sink_reference(cfg: dict, spacing_mm: float) -> dict:
    """Correlation heat per unit width for an isothermal fin (efficiency 1) at the base temperature."""
    k = cfg["sink"]
    s, t = spacing_mm / 1000.0, k["fin_thickness_m"]
    dt = k["t_base_k"] - k["t_ambient_k"]
    pr = sink_air_props(k, k["t_ambient_k"] + dt / 2)
    big_p = k["gravity"] * pr["beta"] * dt / (pr["nu"] * pr["alpha"] * k["fin_height_flow_m"])
    ra = big_p * s**4
    area = k["fin_height_flow_m"] * k["fin_length_m"]
    out = {"P_per_m4": big_p, "Ra_star_base": ra}
    for name, fn in (("elenbaas", elenbaas), ("bar_cohen_rohsenow", bar_cohen_rohsenow)):
        out[f"q_fins_per_width_{name}"] = fn(ra) * pr["k"] / s * dt * area / ((t + s) / 2)
    return out


def compare_sink(cfg: dict, runs: dict) -> dict:
    k = cfg["sink"]
    sweep_grid, grids = k["sweep_grid"], list(k["grids"])
    t = k["fin_thickness_m"]
    sweep = {}
    for key, by_grid in sorted(runs.items(), key=lambda kv: float(kv[0])):
        if sweep_grid not in by_grid:
            continue
        r = dict(by_grid[sweep_grid])
        ref = sink_reference(cfg, r["spacing_mm"])
        r |= {"elenbaas": elenbaas(r["Ra_star_fin"]), "bar_cohen_rohsenow": bar_cohen_rohsenow(r["Ra_star_fin"]),
              **ref}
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
        g = {}
        for q in ("Nu_b_fin", "Q_total_W", "fin_efficiency"):
            g[q] = ht.gci([by_grid[x]["cells"] for x in grids], [by_grid[x][q] for x in grids], dim=3,
                          length=k["fin_height_flow_m"])
        fine = by_grid[grids[-1]]
        u_d = cfg["correlations"]["assumed_correlation_uncertainty_pct"]
        el, bcr = elenbaas(fine["Ra_star_fin"]), bar_cohen_rohsenow(fine["Ra_star_fin"])
        u_val = math.hypot(g["Nu_b_fin"]["uncertainty_pct"], u_d)
        out["grid_study"] = {"spacing_mm": k["study_spacing_mm"], "by_grid": by_grid, "gci": g,
                             "Nu_fine": fine["Nu_b_fin"], "Ra_star_fin": fine["Ra_star_fin"],
                             "elenbaas": el, "bar_cohen_rohsenow": bcr,
                             "diff_elenbaas_pct": pct(fine["Nu_b_fin"], el), "diff_bcr_pct": pct(fine["Nu_b_fin"], bcr),
                             "u_val_pct": u_val, "within_u_val_elenbaas": abs(pct(fine["Nu_b_fin"], el)) <= u_val,
                             "within_u_val_bcr": abs(pct(fine["Nu_b_fin"], bcr)) <= u_val}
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
    grids = list(cfg["plates"]["grids"])
    u_d = cfg["correlations"]["assumed_correlation_uncertainty_pct"]
    lines = ["# HT-00c results (generated by `ht00c_parallel_plates.py reduce`)", "",
             "| Ra* | Nu_b coarse | medium | fine | Grid study | Elenbaas (1942) | Diff. | Bar-Cohen and "
             "Rohsenow (1984) | Diff. | u_val | Within u_val (E / BCR) | Heat balance, fine |",
             "|---:|---:|---:|---:|---|---:|---:|---:|---:|---:|---|---:|"]
    for key, r in cp["rows"].items():
        n = r["Nu_by_grid"]
        hb = r["heat_balance_pct"]
        lines.append(f"| {key} | {n[grids[0]]:.4f} | {n[grids[1]]:.4f} | {n[grids[2]]:.4f} | {_gci_text(r['gci'])} "
                     f"| {r['elenbaas']:.4f} | {r['diff_elenbaas_pct']:+.1f} % | {r['bar_cohen_rohsenow']:.4f} "
                     f"| {r['diff_bcr_pct']:+.1f} % | {r['u_val_pct']:.1f} % "
                     f"| {yes[r['within_u_val_elenbaas']]} / {yes[r['within_u_val_bcr']]} "
                     f"| {'' if hb is None else f'{hb:+.2f} %'} |")
    lines += ["", "Table A. Isothermal plates, mean Nusselt number of one plate face on three grids. Diff. = fine "
              "grid minus correlation. u_val = sqrt(u_num^2 + u_D^2) (ASME V&V 20) with u_num from the grid "
              f"study and u_D = {u_d:g} %, an assumed correlation uncertainty. Heat balance: heat carried out of the "
              "top opening against the plate heat.", ""]
    opt = cp.get("optimum", {})
    if "cfd" in opt:
        c, refs = opt["cfd"], opt["correlations"]
        lines += ["| Quantity | This work (fine grid) | Bar-Cohen and Rohsenow | Diff. | From Elenbaas | Diff. |",
                  "|---|---:|---:|---:|---:|---:|",
                  f"| b_opt P^(1/4) | {c['b_p14']:.3f} | {refs['bar_cohen_rohsenow']['b_p14']:.3f} "
                  f"| {opt['diff_b_opt_pct']['bar_cohen_rohsenow']:+.1f} % | {refs['elenbaas']['b_p14']:.3f} "
                  f"| {opt['diff_b_opt_pct']['elenbaas']:+.1f} % |",
                  f"| Nu_b at b_opt | {c['nu']:.3f} | {refs['bar_cohen_rohsenow']['nu']:.3f} "
                  f"| {opt['diff_nu_opt_pct']['bar_cohen_rohsenow']:+.1f} % | {refs['elenbaas']['nu']:.3f} "
                  f"| {opt['diff_nu_opt_pct']['elenbaas']:+.1f} % |",
                  f"| Heat per unit width at that b_opt, this work's curve | 100 % (peak) | "
                  f"{100 + opt['heat_at_reference_optimum_pct']['bar_cohen_rohsenow']:.1f} % | | "
                  f"{100 + opt['heat_at_reference_optimum_pct']['elenbaas']:.1f} % | |", "",
                  "Table B. Optimum spacing of thin isothermal plates: the largest heat per unit array width, "
                  "i.e. the peak of Nu_b / sqrt(Ra*). This work: parabola in ln Ra* through the largest fine-grid "
                  "value and its neighbours. Bar-Cohen and Rohsenow give 2.714 and 1.31. Last row: this work's "
                  "heat per unit width at each correlation's optimum, linear in ln Ra* between fine-grid points.", ""]
    if cs.get("sweep"):
        lines += ["| s (mm) | Ra* (fin dT) | Nu_b, fin | Elenbaas | Diff. | BCR | Diff. | Fin efficiency | "
                  "q fins (W/m) | q fins BCR, eta = 1 (W/m) | Diff. | q fins + base (W/m) | Heat balance | Drift |",
                  "|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|"]
        for key, r in cs["sweep"].items():
            lines.append(f"| {key} | {r['Ra_star_fin']:.1f} | {r['Nu_b_fin']:.4f} | {r['elenbaas']:.4f} "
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
    if gs:
        lines += ["| Quantity | " + " | ".join(cfg["sink"]["grids"]) + " | Grid study |",
                  "|---|" + "---:|" * len(cfg["sink"]["grids"]) + "---|"]
        for q, fmt in (("Nu_b_fin", ".4f"), ("Q_total_W", ".5f"), ("fin_efficiency", ".5f")):
            vals = " | ".join(f"{gs['by_grid'][g][q]:{fmt}}" for g in cfg["sink"]["grids"])
            lines.append(f"| {q} | {vals} | {_gci_text(gs['gci'][q])} |")
        cells = " | ".join(str(gs["by_grid"][g]["cells"]) for g in cfg["sink"]["grids"])
        lines.append(f"| cells | {cells} | |")
        lines += ["", f"Table E. Heat-sink grid study at s = {gs['spacing_mm']:g} mm. Fine grid Nu_b "
                  f"{gs['Nu_fine']:.4f} at Ra* {gs['Ra_star_fin']:.1f}: Elenbaas {gs['elenbaas']:.4f} "
                  f"({gs['diff_elenbaas_pct']:+.1f} %), Bar-Cohen and Rohsenow {gs['bar_cohen_rohsenow']:.4f} "
                  f"({gs['diff_bcr_pct']:+.1f} %); u_val {gs['u_val_pct']:.1f} %, within: "
                  f"{yes[gs['within_u_val_elenbaas']]} / {yes[gs['within_u_val_bcr']]}.", ""]
    lines += ["| Run | Grid | Cells | Ranks | Iterations | Converged / stopped | Solver wall time (s) |",
              "|---|---|---:|---:|---:|---|---:|"]
    for key, by_grid in plates.items():
        for g, r in by_grid.items():
            m = r["manifest"]
            lines.append(f"| plates Ra* {key} | {g} | {m['cells']} | 1 | {m['iterations']} "
                         f"| {m['converged']} / {m['stopped_at_time_limit']} | {m['solver_wall_s']:.1f} |")
    for key, by_grid in sorted(sink.items(), key=lambda kv: float(kv[0])):
        for g, r in by_grid.items():
            m = r["manifest"]
            lines.append(f"| sink s = {key} mm | {g} | {m['cells']} | {m['ranks']} | {m['iterations']} "
                         f"| fixed count / {m['stopped_at_time_limit']} | {m['solver_wall_s']:.1f} |")
    lines += ["", "Table F. Every run and its solver wall time (CPU model in each manifest of results.json).", ""]
    return "\n".join(lines)


def reduce(root: Path, cfg: dict) -> tuple[dict, dict]:
    plates, sink = collect(root, cfg)
    cp, cs = compare_plates(cfg, plates), compare_sink(cfg, sink)
    ht.write_json(DOC / "results.json", {"case": cfg["id"], "plates": {"comparison": cp, "runs": plates},
                                         "sink": {"comparison": cs, "runs": sink}})
    (DOC / "results.md").write_text(markdown(cfg, plates, sink, cp, cs), encoding="utf-8")
    return cp, cs


def run_pool(jobs: list, workers: int) -> None:
    with ThreadPoolExecutor(max_workers=max(1, workers)) as pool:
        for job in [pool.submit(*j) for j in jobs]:
            job.result()


def main() -> None:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("action", choices=["plates", "sink", "reduce", "all"])
    ap.add_argument("--ra", nargs="*", type=float, help="Part A channel Rayleigh numbers (default: case.yaml)")
    ap.add_argument("--spacing", nargs="*", type=float, help="Part B fin spacings in mm (default: case.yaml)")
    ap.add_argument("--grid", nargs="*")
    ap.add_argument("--jobs", type=int, default=6, help="Part A cases at a time (one core each)")
    ap.add_argument("--sink-jobs", type=int, default=2, help="Part B cases at a time (sink.ranks cores each)")
    ap.add_argument("--root", type=Path, default=ht.DEFAULT_RUN_ROOT / "ht-00c")
    a = ap.parse_args()
    cfg = load()
    a.root.mkdir(parents=True, exist_ok=True)
    if a.action in ("plates", "sink", "all"):
        env = ht.foam_env()
    if a.action in ("plates", "all"):
        p = cfg["plates"]
        todo = [(ra, g) for ra in (a.ra or p["rayleigh_star"]) for g in (a.grid or p["grids"])]
        todo.sort(key=lambda t: (-p["grids"][t[1]][0], t[0]))       # fine and slow (low Ra*) first
        run_pool([(run_plate, a.root, p, env, ra, g) for ra, g in todo], min(a.jobs, ht.MAX_RANKS))
    if a.action in ("sink", "all"):
        k = cfg["sink"]
        todo = [(s, k["sweep_grid"]) for s in (a.spacing or k["spacings_mm"])]
        todo += [(k["study_spacing_mm"], g) for g in k["grids"] if g != k["sweep_grid"]]
        if a.grid:
            todo = [t for t in todo if t[1] in a.grid]
        todo.sort(key=lambda t: -k["grids"][t[1]])
        workers = max(1, min(a.sink_jobs, ht.MAX_RANKS // int(k["ranks"])))
        run_pool([(run_sink, a.root, k, env, s, g) for s, g in todo], workers)
    if a.action in ("reduce", "all"):
        cp, cs = reduce(a.root, cfg)
        print(json.dumps({"plates": {k: [round(v["diff_elenbaas_pct"], 2), round(v["diff_bcr_pct"], 2)]
                                     for k, v in cp["rows"].items()},
                          "plate_optimum": cp.get("optimum", {}).get("cfd"),
                          "sink_optimum": cs.get("optimum")}, indent=1, default=float))


if __name__ == "__main__":
    main()
