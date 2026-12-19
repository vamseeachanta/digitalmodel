"""VS-01: two-dimensional laminar flow past a circular cylinder at Re = 100 (OpenFOAM v2606).

Non-dimensional set-up: diameter 1, free stream 1, viscosity 0.01, one cell of
unit depth, so the force coefficients use Aref = 1 and lRef = 1.

- Mesh: an O-grid of four blocks from the cylinder to a square of half side 2,
  and eight rectangular blocks out to the far field (inlet 20 D upstream,
  outlet 50 D downstream, slip sides 20 D either side: blockage 2.5 %).
- Grids refine by 1.5 in each direction, and the time step with them, so a
  grid triplet refines space and time together. Gradings are fixed from the
  coarse grid so that every cell is split the same way.
- Solver: pimpleFoam, laminar, second order in space (linearUpwind for
  convection) and time (backward).
- Start: potential flow round the cylinder plus a weak vortex behind it, so
  that the symmetric wake breaks into shedding within a few periods.
- Output: force coefficients every step; velocity, pressure and vorticity only
  at the end. ``--wide`` doubles the upstream and lateral extent (blockage
  1.25 %) to measure the domain effect.

    python make_case.py <case dir> --grid medium [--wide] [--np 4] [--run]
"""

from __future__ import annotations

import argparse
import json
import math
import re
import sys
import time
from pathlib import Path

import numpy as np

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "common"))
import ofcase as of  # noqa: E402

D, U_INF, RE = 1.0, 1.0, 100.0
NU = U_INF * D / RE
A = 2.0                                  # half side of the square round the O-grid
DOMAIN = {"standard": (20.0, 50.0, 20.0), "wide": (40.0, 50.0, 40.0)}   # upstream, downstream, half height
GRIDS = {"coarse": 1.0, "medium": 1.5, "fine": 2.25}
BASE = dict(q=32, r=32, up=24, down=160, side=24)                       # coarse cell counts
DT_COARSE = 0.012
END = 220.0
G_RADIAL = 12.0                          # last/first cell in the O-grid, outward
P_TOL = 1e-6                             # absolute; a coarse run at 1e-7 with one non-orthogonal
                                         # corrector differs by under 0.1 % (README, Section 4)


def geometric_ratio(length, n, h_small):
    """Last/first cell ratio of ``n`` cells over ``length`` whose small end cell is ``h_small``."""
    if n * h_small >= length:
        return 1.0
    lo, hi = 1.0 + 1e-12, 2.0
    for _ in range(200):
        q = 0.5 * (lo + hi)
        if h_small * (q**n - 1) / (q - 1) > length:
            hi = q
        else:
            lo = q
    return q ** (n - 1)


def counts(grid):
    s = GRIDS[grid]
    return {k: int(round(v * s)) for k, v in BASE.items()}


def gradings(domain):
    """Outer gradings fixed on the coarse grid: the cell next to the square matches the O-grid spacing."""
    up, down, half = DOMAIN[domain]
    h = 2 * A / BASE["q"]
    n_up, n_side = BASE["up"], BASE["side"]
    if domain == "wide":                  # extra cells for the extra length, same cell next to the square
        n_up, n_side = 36, 36
    return {"up": geometric_ratio(up - A, n_up, h), "down": geometric_ratio(50.0 - A, BASE["down"], h),
            "side": geometric_ratio(half - A, n_side, h), "n_up": n_up, "n_side": n_side}


def block_mesh(path, grid, domain):
    n, g = counts(grid), gradings(domain)
    s = GRIDS[grid]
    n_up, n_side = int(round(g["n_up"] * s)), int(round(g["n_side"] * s))
    up, down, half = DOMAIN[domain]
    ang = [math.radians(t) for t in (-135, -45, 45, 135)]
    verts = [(0.5 * D * math.cos(t), 0.5 * D * math.sin(t)) for t in ang]           # 0-3 cylinder
    xs, ys = (-up, -A, A, down), (-half, -A, A, half)
    lat = {}
    for j, y in enumerate(ys):
        for i, x in enumerate(xs):
            lat[i, j] = len(verts)
            verts.append((x, y))
    sq = [lat[1, 1], lat[2, 1], lat[2, 2], lat[1, 2]]                               # square corners, same order
    blocks, edges = [], []
    for k in range(4):                    # O-grid: radial along local x1, round along x2
        a, b = k, (k + 1) % 4
        blocks.append(((a, sq[a], sq[b], b), n["r"], n["q"], G_RADIAL, 1))
        t = ang[a] + math.pi / 4
        edges.append((a, b, 0.5 * D * math.cos(t), 0.5 * D * math.sin(t)))
    nx = (n_up, n["q"], n["down"])
    ny = (n_side, n["q"], n_side)
    gx = (1 / g["up"], 1, g["down"])
    gy = (1 / g["side"], 1, g["side"])
    for j in range(3):
        for i in range(3):
            if (i, j) != (1, 1):
                blocks.append(((lat[i, j], lat[i + 1, j], lat[i + 1, j + 1], lat[i, j + 1]), nx[i], ny[j], gx[i], gy[j]))
    patches = {
        "inlet": ("patch", [(lat[0, j + 1], lat[0, j]) for j in range(3)]),
        "outlet": ("patch", [(lat[3, j], lat[3, j + 1]) for j in range(3)]),
        "sides": ("patch", [(lat[i, 0], lat[i + 1, 0]) for i in range(3)] + [(lat[i + 1, 3], lat[i, 3]) for i in range(3)]),
        "cylinder": ("wall", [((k + 1) % 4, k) for k in range(4)]),
    }
    nv = len(verts)
    v = "\n".join(f"    ({x:.10g} {y:.10g} {z})" for z in (0, 1) for x, y in verts)
    b = "\n".join(f"    hex ({' '.join(map(str, q))} {' '.join(str(i + nv) for i in q)}) ({n1} {n2} 1) "
                  f"simpleGrading ({g1:.10g} {g2:.10g} 1)" for q, n1, n2, g1, g2 in blocks)
    e = "\n".join(f"    arc {p + o} {c + o} ({x:.10g} {y:.10g} {z})" for p, c, x, y in edges for o, z in ((0, 0), (nv, 1)))
    out = []
    for name, (typ, segs) in patches.items():
        f = " ".join(f"({p} {c} {c + nv} {p + nv})" for p, c in segs)
        out.append(f"    {name}\n    {{\n        type {typ};\n        faces ({f});\n    }}")
    ends = " ".join(f"({' '.join(map(str, q[::-1]))})" for q, *_ in blocks) + " " + \
        " ".join(f"({' '.join(str(i + nv) for i in q)})" for q, *_ in blocks)
    out.append(f"    frontAndBack\n    {{\n        type empty;\n        faces ({ends});\n    }}")
    of.write(path, f"scale 1;\nvertices\n(\n{v}\n);\nblocks\n(\n{b}\n);\nedges\n(\n{e}\n);\nboundary\n(\n"
             + "\n".join(out) + "\n);\n")
    cells = 4 * n["r"] * n["q"] + sum(nx[i] * ny[j] for i in range(3) for j in range(3) if (i, j) != (1, 1))
    first = 1.5 * (G_RADIAL ** (1 / (n["r"] - 1)) - 1) / (G_RADIAL ** (n["r"] / (n["r"] - 1)) - 1)
    return {"cells_expected": cells, "cells_round_cylinder": 4 * n["q"], "first_cell_on_side_axis": first,
            "outer_gradings": {k: round(v, 4) for k, v in g.items() if not k.startswith("n_")}}


def initial_velocity(c, vortex=(2.0, 0.3, 0.5, 0.5)):
    """Potential flow round the cylinder plus a Lamb-Oseen vortex (x, y, circulation, core radius)."""
    x, y = c[:, 0], c[:, 1]
    r2 = np.maximum(x * x + y * y, 0.25 * D * D)
    a2 = 0.25 * D * D
    u = U_INF * (1 - a2 * (x * x - y * y) / r2**2)
    v = -U_INF * 2 * a2 * x * y / r2**2
    x0, y0, gam, rc = vortex
    dx, dy = x - x0, y - y0
    q2 = np.maximum(dx * dx + dy * dy, 1e-12)
    w = gam / (2 * math.pi * q2) * (1 - np.exp(-q2 / rc**2))
    return np.column_stack([u - w * dy, v + w * dx, np.zeros_like(u)])


def write_case(case, grid, domain, np_, end=END):
    case = Path(case)
    s = GRIDS[grid]
    dt = DT_COARSE / s
    info = block_mesh(case / "system" / "blockMeshDict", grid, domain)
    empty = {"type": "empty"}
    of.field(case / "0" / "U", "[0 1 -1 0 0 0 0]", f"uniform ({U_INF} 0 0)", {
        "inlet": {"type": "fixedValue", "value": f"uniform ({U_INF} 0 0)"},
        "outlet": {"type": "inletOutlet", "inletValue": "uniform (0 0 0)", "value": f"uniform ({U_INF} 0 0)"},
        "sides": {"type": "slip"}, "cylinder": {"type": "noSlip"}, "frontAndBack": empty}, "volVectorField")
    of.field(case / "0" / "p", "[0 2 -2 0 0 0 0]", "uniform 0", {
        "inlet": {"type": "zeroGradient"}, "outlet": {"type": "fixedValue", "value": "uniform 0"},
        "sides": {"type": "slip"}, "cylinder": {"type": "zeroGradient"}, "frontAndBack": empty})
    of.write(case / "constant" / "transportProperties", {"transportModel": "Newtonian", "nu": NU})
    of.write(case / "constant" / "turbulenceProperties", {"simulationType": "laminar"})
    of.write(case / "system" / "controlDict", {
        "application": "pimpleFoam", "startFrom": "startTime", "startTime": 0, "stopAt": "endTime",
        "endTime": end, "deltaT": f"{dt:.10g}", "writeControl": "runTime", "writeInterval": end,
        "purgeWrite": 0, "writeFormat": "binary", "writePrecision": 10, "writeCompression": "off",
        "timeFormat": "general", "timePrecision": 10, "runTimeModifiable": "false",
        "functions": {
            "forceCoeffs1": {"type": "forceCoeffs", "libs": "(forces)", "writeControl": "timeStep",
                             "writeInterval": 1, "patches": "(cylinder)", "rho": "rhoInf", "rhoInf": 1.0,
                             "CofR": "(0 0 0)", "liftDir": "(0 1 0)", "dragDir": "(1 0 0)",
                             "pitchAxis": "(0 0 1)", "magUInf": U_INF, "lRef": D, "Aref": D * 1.0},
            "vorticity1": {"type": "vorticity", "libs": "(fieldFunctionObjects)", "writeControl": "writeTime"},
        }})
    of.write(case / "system" / "fvSchemes", {
        "ddtSchemes": {"default": "backward"},
        "gradSchemes": {"default": "Gauss linear"},
        "divSchemes": {"default": "none", "div(phi,U)": "Gauss linearUpwind grad(U)",
                       "div((nuEff*dev2(T(grad(U)))))": "Gauss linear"},
        "laplacianSchemes": {"default": "Gauss linear corrected"},
        "interpolationSchemes": {"default": "linear"},
        "snGradSchemes": {"default": "corrected"}})
    of.write(case / "system" / "fvSolution", {
        "solvers": {
            "p": {"solver": "GAMG", "smoother": "GaussSeidel", "tolerance": P_TOL, "relTol": 0.01},
            "pFinal": {"$p": "", "relTol": 0},
            "U": {"solver": "smoothSolver", "smoother": "symGaussSeidel", "tolerance": 1e-9, "relTol": 0},
            "UFinal": {"$U": "", "relTol": 0}},
        "PIMPLE": {"momentumPredictor": "yes", "nOuterCorrectors": 1, "nCorrectors": 2,
                   "nNonOrthogonalCorrectors": 0}})
    if np_ > 1:
        split = {2: (2, 1, 1), 4: (4, 1, 1), 6: (6, 1, 1), 8: (8, 1, 1)}.get(np_, (np_, 1, 1))
        of.write(case / "system" / "decomposeParDict",
                 {"numberOfSubdomains": np_, "method": "hierarchical", "coeffs": {"n": split, "order": "xyz"}})
    setup = {"case": "VS-01 laminar cylinder Re 100", "grid": grid, "domain": domain, "Re": RE, "D": D,
             "U": U_INF, "nu": NU, "dt": dt, "end_time": end, "upstream_downstream_half_height": DOMAIN[domain],
             "blockage": D / (2 * DOMAIN[domain][2]), "counts": counts(grid), **info,
             "schemes": "backward; Gauss linearUpwind grad(U); Gauss linear corrected",
             "pimple": "nOuterCorrectors 1, nCorrectors 2, nNonOrthogonalCorrectors 0",
             "p_tolerance": P_TOL,
             "start": "potential flow + Lamb-Oseen vortex at (2, 0.3), circulation 0.5, core 0.5"}
    (case / "case_setup.json").write_text(json.dumps(setup, indent=1) + "\n", encoding="utf-8")
    return setup


def set_initial_velocity(case):
    of.foam("postProcess -func writeCellCentres -time 0", case, "log.centres")
    c = of._internal(case / "0" / "C")
    u = initial_velocity(c)
    rows = "\n".join("(%.9g %.9g 0)" % (a, b) for a, b, _ in u)
    f = case / "0" / "U"
    txt = f.read_text(encoding="utf-8")
    f.write_text(re.sub(r"internalField\s+uniform[^;]*;",
                        lambda _: f"internalField nonuniform List<vector>\n{len(u)}\n(\n{rows}\n)\n;", txt, count=1),
                 encoding="utf-8")
    for n in ("C", "Cx", "Cy", "Cz"):
        (case / "0" / n).unlink(missing_ok=True)


def run(case, np_):
    case = Path(case)
    wall = {"blockMesh": of.foam("blockMesh", case, "log.blockMesh")}
    of.foam("checkMesh -constant", case, "log.checkMesh")
    txt = (case / "log.checkMesh").read_text(encoding="utf-8")
    cells = int(re.search(r"^\s*cells:\s+(\d+)", txt, re.M).group(1))
    mesh = {"cells": cells, "mesh_ok": "Mesh OK" in txt,
            "max_non_orthogonality": float(re.search(r"Max:\s+([\d.eE+-]+)\s+average", txt).group(1)),
            "max_skewness": float(re.search(r"Max skewness = ([\d.eE+-]+)", txt).group(1)),
            "max_aspect_ratio": float(re.search(r"Max aspect ratio = ([\d.eE+-]+)", txt).group(1))}
    set_initial_velocity(case)
    if np_ > 1:
        wall["decomposePar"] = of.foam("decomposePar -force", case, "log.decomposePar")
    # Ranks yield while they wait: on a shared machine busy-waiting ranks starve each other.
    solver = (f"mpirun --bind-to none --mca mpi_yield_when_idle 1 -np {np_} pimpleFoam -parallel"
              if np_ > 1 else "pimpleFoam")
    wall["solver"] = of.foam(solver, case, "log.solver", check=False)
    log = (case / "log.solver").read_text(encoding="utf-8", errors="replace")
    steps = len(re.findall(r"^Time = ", log, re.M))
    co = [float(x) for x in re.findall(r"^Courant Number mean: \S+ max: (\S+)", log, re.M)]
    finished = bool(re.search(r"^End", log, re.M)) and "FOAM FATAL" not in log
    if finished and np_ > 1:
        wall["reconstructPar"] = of.foam("reconstructPar -latestTime", case, "log.reconstructPar")
    if finished:
        of.foam("postProcess -func writeCellCentres -latestTime", case, "log.centres.final")
    manifest = {
        "solver": "pimpleFoam", "openfoam_build": re.search(r"^Build\s*:\s*(.*)$", log, re.M).group(1).strip(),
        "cpu": next((x.split(":", 1)[1].strip() for x in Path("/proc/cpuinfo").read_text(encoding="utf-8").splitlines()
                     if x.lower().startswith(("model name", "cpu part"))), "unknown"),
        "ranks": np_, "partition": "hierarchical" if np_ > 1 else "none (serial)",
        "partition_md5": of.partition_md5(case, [""]) if np_ > 1 else None,
        **mesh, "steps": steps, "max_courant": max(co) if co else None, "finished": finished,
        "wall_s": {k: round(v, 1) for k, v in wall.items()},
        "us_per_cell_step": round(1e6 * wall["solver"] / max(steps, 1) / cells, 3),
        "machine_state": "shared with other work during the run; rates are upper bounds",
        "date": time.strftime("%Y-%m-%d"),
    }
    (case / "manifest.json").write_text(json.dumps(manifest, indent=2) + "\n", encoding="utf-8")
    return manifest


def main():
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("case")
    ap.add_argument("--grid", choices=GRIDS, default="medium")
    ap.add_argument("--wide", action="store_true")
    ap.add_argument("--np", type=int, default=1)
    ap.add_argument("--end", type=float, default=END)
    ap.add_argument("--run", action="store_true")
    a = ap.parse_args()
    case = Path(a.case)
    if case.exists() and any(case.iterdir()):
        raise SystemExit(f"{case} is not empty")
    setup = write_case(case, a.grid, "wide" if a.wide else "standard", a.np, a.end)
    print(json.dumps({k: setup[k] for k in ("grid", "domain", "dt", "cells_expected", "first_cell_on_side_axis")}))
    if a.run:
        print(json.dumps(run(case, a.np), indent=1))


if __name__ == "__main__":
    main()
