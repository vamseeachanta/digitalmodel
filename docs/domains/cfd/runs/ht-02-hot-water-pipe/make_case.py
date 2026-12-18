"""HT-02: hot-water copper pipe in air, conjugate, free or forced convection.

Geometry and operating point follow the open cases of Zenodo 7635861 (CC BY 4.0):
outer diameter 44.2 mm, bore 30.94 mm, water at 5 m/s, air at 300 K.

- free: water at 315 K, still air, gravity on; marched in time to a steady plume.
- forced: water at 330 K, air at 0.0489 m/s upward, no gravity; the wake sheds
  vortices and the result is a time average.

The solver is chtMultiRegionFoam. ``--steady`` writes a chtMultiRegionSimpleFoam
case instead; it diverged for free convection in the open air box.

The air flow is two-dimensional, so the grid has one cell along the pipe.
"""

from __future__ import annotations

import argparse
import json
import math
import sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "common"))
import ofcase as of  # noqa: E402

RO, RI, LX = 0.0221, 0.01547, 0.08
A = 0.10                              # half side of the square round the O-grid
YB, ZLO, ZHI = 0.775, -0.663, 1.2     # air box
REGIONS = ["air", "water", "copper"]
GRIDS = {"coarse": 2, "medium": 3, "fine": 4.5}   # refinement 1.5 between grids
T_INF, U_AIR, U_WATER = 300.0, 0.0489, 5.0
T_WATER = {"free": 315.0, "forced": 330.0}


def cells(grid):
    s = GRIDS[grid]
    n = {k: round(v * s) for k, v in dict(arc=16, ring=16, side=10, below=8, above=24, wall=2, bore=4).items()}
    return n


def _mesh(path, blocks, verts, edges, patches):
    """One-cell-thick blockMesh from a 2-D (y, z) description, extruded along x."""
    nv = len(verts)
    v = "\n".join(f"    ({x} {y:.10g} {z:.10g})" for x in (0, LX) for y, z in verts)
    b = "\n".join(f"    hex ({' '.join(str(i) for i in q)} {' '.join(str(i + nv) for i in q)}) "
                  f"({n1} {n2} 1) simpleGrading ({g1} {g2} 1)" for q, n1, n2, g1, g2 in blocks)
    e = "\n".join(f"    arc {a + o} {c + o} ({x} {y:.10g} {z:.10g})"
                  for a, c, y, z in edges for o, x in ((0, 0), (nv, LX)))
    p = []
    for name, (typ, extra, segs) in patches.items():
        if segs == "ends0" or segs == "ends1" or segs == "ends":
            lo = [f"({' '.join(str(i) for i in q)})" for q, *_ in blocks]
            hi = [f"({' '.join(str(i + nv) for i in q)})" for q, *_ in blocks]
            f = {"ends0": lo, "ends1": hi, "ends": lo + hi}[segs]
        else:
            f = [f"({a} {c} {c + nv} {a + nv})" for a, c in segs]
        p.append(f"    {name}\n    {{\n        type {typ};\n{extra}        faces ({' '.join(f)});\n    }}")
    of.write(path, f"scale 1;\nvertices\n(\n{v}\n);\nblocks\n(\n{b}\n);\nedges\n(\n{e}\n);\nboundary\n(\n"
             + "\n".join(p) + "\n);\n")


def _mapped(region, patch):
    return (f"        sampleMode nearestPatchFace;\n        sampleRegion {region};\n"
            f"        samplePatch {patch};\n        offsetMode uniform;\n        offset (0 0 0);\n")


def _ring(r0, r1, v0):
    """Vertices (two circles at 45 deg) and arc edges of an O-ring; ids from v0."""
    c = [math.radians(a) for a in (-135, -45, 45, 135)]
    verts = [(r * math.cos(t), r * math.sin(t)) for r in (r0, r1) for t in c]
    edges = []
    for j, r in enumerate((r0, r1)):
        for i in range(4):
            t = c[i] + math.pi / 4
            edges.append((v0 + 4 * j + i, v0 + 4 * j + (i + 1) % 4, r * math.cos(t), r * math.sin(t)))
    return verts, edges


def air_mesh(path, n):
    ys, zs = (-YB, -A, A, YB), (ZLO, -A, A, ZHI)
    verts = [(y, z) for z in zs for y in ys]
    ring, edges = _ring(RO, RO, 16)
    verts += ring[:4]
    edges = edges[:4]
    ny, nz = (n["side"], n["arc"], n["side"]), (n["below"], n["arc"], n["above"])
    size = 2 * A / n["arc"]

    def grade(length, m):              # last/first so that the first cell is ``size``
        lo, hi = 1.0, 2.0
        for _ in range(80):
            r = (lo + hi) / 2
            lo, hi = (r, hi) if size * (r**m - 1) / (r - 1) < length else (lo, r)
        return round(r ** (m - 1), 6)

    gy = (1 / grade(YB - A, ny[0]), 1, grade(YB - A, ny[2]))
    gz = (1 / grade(-A - ZLO, nz[0]), 1, grade(ZHI - A, nz[2]))
    blocks = []
    for k in range(3):
        for j in range(3):
            if (j, k) != (1, 1):
                q = (4 * k + j, 4 * k + j + 1, 4 * k + j + 5, 4 * k + j + 4)
                blocks.append((q, ny[j], nz[k], gy[j], gz[k]))
    sq = (5, 6, 10, 9)
    for i in range(4):
        a, b = 16 + i, 16 + (i + 1) % 4
        blocks.append(((a, sq[i], sq[(i + 1) % 4], b), n["ring"] * 1, n["arc"], 20, 1))
    _mesh(path, blocks, verts, edges, {
        "airToCopper": ("mappedWall", _mapped("copper", "copperToAir"),
                        [(16 + i, 16 + (i + 1) % 4) for i in range(4)]),
        "bottom": ("patch", "", [(j, j + 1) for j in range(3)]),
        "top": ("patch", "", [(12 + j, 13 + j) for j in range(3)]),
        "sides": ("patch", "", [(4 * k + o, 4 * k + 4 + o) for k in range(3) for o in (0, 3)]),
        "frontBack": ("empty", "", "ends")})


def copper_mesh(path, n):
    verts, edges = _ring(RI, RO, 0)
    blocks = [((i, 4 + i, 4 + (i + 1) % 4, (i + 1) % 4), n["wall"], n["arc"], 1, 1) for i in range(4)]
    _mesh(path, blocks, verts, edges, {
        "copperToWater": ("mappedWall", _mapped("water", "waterToCopper"), [(i, (i + 1) % 4) for i in range(4)]),
        "copperToAir": ("mappedWall", _mapped("air", "airToCopper"),
                        [(4 + i, 4 + (i + 1) % 4) for i in range(4)]),
        "frontBack": ("empty", "", "ends")})


def water_mesh(path, n):
    core = 0.45 * RI
    verts, edges = _ring(core, RI, 0)
    edges = edges[4:]                                  # straight-sided core square
    blocks = [((0, 1, 2, 3), n["arc"], n["arc"], 1, 1)]
    blocks += [((i, 4 + i, 4 + (i + 1) % 4, (i + 1) % 4), n["bore"] * 2, n["arc"], 0.1, 1) for i in range(4)]
    _mesh(path, blocks, verts, edges, {
        "waterToCopper": ("mappedWall", _mapped("copper", "copperToWater"),
                          [(4 + i, 4 + (i + 1) % 4) for i in range(4)]),
        "inlet": ("patch", "", "ends0"), "outlet": ("patch", "", "ends1")})


RGAS = 8314.47 / 28.9
# perfectGas, not incompressiblePerfectGas: the latter sets cp - cv = 0 and the modified
# Eucken formula then returns a conductivity 26 % too high.
CP7 = (1000 / RGAS, 0, 0, 0, 0, 0, 0)      # constant cp: the transient solver offers no sutherland + hConst
AIR = {"thermoType": dict(type="heRhoThermo", mixture="pureMixture", transport="sutherland", thermo="janaf",
                          equationOfState="perfectGas", specie="specie", energy="sensibleEnthalpy"),
       "mixture": {"specie": {"molWeight": 28.9},
                   "thermodynamics": {"Tlow": 100, "Thigh": 5000, "Tcommon": 1000, "highCpCoeffs": CP7,
                                      "lowCpCoeffs": CP7},
                   "transport": {"As": 1.4584e-6, "Ts": 110.33}}}
WATER = {"thermoType": dict(type="heRhoThermo", mixture="pureMixture", transport="const", thermo="hConst",
                            equationOfState="rhoConst", specie="specie", energy="sensibleEnthalpy"),
         "mixture": {"specie": {"molWeight": 18.0}, "equationOfState": {"rho": 988},
                     "thermodynamics": {"Cp": 4180, "Hf": 0}, "transport": {"mu": 5.6e-4, "Pr": 3.65}}}
COPPER = {"thermoType": dict(type="heSolidThermo", mixture="pureMixture", transport="constIso", thermo="hConst",
                             equationOfState="rhoConst", specie="specie", energy="sensibleEnthalpy"),
          "mixture": {"specie": {"molWeight": 63.5}, "transport": {"kappa": 380},
                      "thermodynamics": {"Hf": 0, "Cp": 385}, "equationOfState": {"rho": 8940}}}


def air_props(t, p=1e5):
    """Density, viscosity, conductivity as the solver computes them (Sutherland, modified Eucken)."""
    mu = 1.4584e-6 * math.sqrt(t) / (1 + 110.33 / t)
    cv = 1000 - RGAS
    return p / (RGAS * t), mu, mu * cv * (1.32 + 1.77 * RGAS / cv)


def fields(case, mode, perturb=True):
    z = Path(case) / "0"
    tw, free = T_WATER[mode], mode == "free"
    emp = {"type": "empty"}
    cal = {"type": "calculated", "value": "$internalField"}
    u0 = "uniform (0 0 0)" if free else f"uniform (0 {0.3 * U_AIR if perturb else 0} {U_AIR})"
    openu = {"type": "pressureInletOutletVelocity", "value": "uniform (0 0 0)"}
    of.field(z / "air/U", "[0 1 -1 0 0 0 0]", u0, {
        "bottom": openu if free else {"type": "fixedValue", "value": f"uniform (0 0 {U_AIR})"},
        "top": openu if free else {"type": "inletOutlet", "inletValue": "uniform (0 0 0)", "value": "uniform (0 0 0)"},
        "sides": {"type": "slip"}, "airToCopper": {"type": "noSlip"}, "frontBack": emp}, "volVectorField")
    amb = {"type": "inletOutlet", "inletValue": f"uniform {T_INF}", "value": f"uniform {T_INF}"}
    of.field(z / "air/T", "[0 0 0 1 0 0 0]", f"uniform {T_INF}", {
        "bottom": amb if free else {"type": "fixedValue", "value": f"uniform {T_INF}"}, "top": amb,
        "sides": {"type": "zeroGradient"}, "airToCopper": of.coupled("fluidThermo", tw), "frontBack": emp})
    # still air: entrainment through the bottom is driven from rest (total pressure)
    flux = {"type": "fixedFluxPressure", "value": "uniform 1e5"}
    of.field(z / "air/p_rgh", "[1 -1 -2 0 0 0 0]", "uniform 1e5", {
        "bottom": {"type": "totalPressure", "p0": "uniform 1e5", "gamma": 1, "value": "uniform 1e5"} if free else flux,
        "top": {"type": "fixedValue", "value": "uniform 1e5"}, "sides": flux, "airToCopper": flux, "frontBack": emp})
    of.field(z / "air/p", "[1 -1 -2 0 0 0 0]", "uniform 1e5", {".*": cal, "frontBack": emp})
    of.field(z / "water/U", "[0 1 -1 0 0 0 0]", f"uniform ({U_WATER} 0 0)", {
        "inlet": {"type": "fixedValue", "value": f"uniform ({U_WATER} 0 0)"}, "outlet": {"type": "zeroGradient"},
        "waterToCopper": {"type": "noSlip"}}, "volVectorField")
    of.field(z / "water/T", "[0 0 0 1 0 0 0]", f"uniform {tw}", {
        "inlet": {"type": "fixedValue", "value": f"uniform {tw}"}, "outlet": {"type": "zeroGradient"},
        "waterToCopper": of.coupled("fluidThermo", tw)})
    of.field(z / "water/p_rgh", "[1 -1 -2 0 0 0 0]", "uniform 0", {
        "outlet": {"type": "fixedValue", "value": "uniform 0"}, ".*": {"type": "fixedFluxPressure", "value": "uniform 0"}})
    of.field(z / "water/p", "[1 -1 -2 0 0 0 0]", "uniform 0", {".*": cal})
    of.field(z / "copper/T", "[0 0 0 1 0 0 0]", f"uniform {tw}", {
        "copperTo.*": of.coupled("solidThermo", tw), "frontBack": emp})
    of.field(z / "copper/p", "[1 -1 -2 0 0 0 0]", "uniform 0", {".*": cal, "frontBack": emp})


def schemes(sys_dir, transient, upwind=False):
    b = "" if transient else "bounded "
    conv = (lambda f: f"{b}Gauss upwind") if upwind else (lambda f: f"{b}Gauss linearUpwind grad({f})")
    ddt = ("Euler" if upwind else "backward") if transient else "steadyState"
    base = {"ddtSchemes": {"default": ddt}, "gradSchemes": {"default": "Gauss linear"},
            "divSchemes": {"default": "none", "div(phi,U)": conv("U"), "div(phi,h)": conv("h"),
                           "div(phi,K)": f"{b}Gauss linear", "div(phiv,p)": "Gauss linear",
                           "div(((rho*nuEff)*dev2(T(grad(U)))))": "Gauss linear"},
            "laplacianSchemes": {"default": "Gauss linear corrected"}, "interpolationSchemes": {"default": "linear"},
            "snGradSchemes": {"default": "corrected"}}
    for r in [None, *REGIONS]:
        of.write(Path(sys_dir) / (r or "") / "fvSchemes", base)


def solution(sys_dir, transient):
    tight = dict(relTol=0)
    lin = {"solver": "PBiCGStab", "preconditioner": "DILU", "tolerance": 1e-9, "relTol": 0.01}
    # air is carried at 1e5 Pa absolute, so the residual cannot fall below about 1e-6 (round-off)
    prs = {"solver": "GAMG", "smoother": "DICGaussSeidel", "tolerance": 1e-6, "relTol": 0.01, "maxIter": 12}
    hs = {"solver": "PCG", "preconditioner": "DIC", "tolerance": 1e-11, "relTol": 0.001}
    final = {'"(U|h)Final"': {**lin, **tight}, "p_rghFinal": {**prs, "tolerance": 2e-6, "relTol": 2e-3, "maxIter": 12}, "hFinal": {**hs, **tight}}
    rho = {'"rho.*"': {"solver": "PCG", "preconditioner": "DIC", "tolerance": 1e-9, "relTol": 0}}
    fluid = {"solvers": {**rho, '"(U|h)"': lin, "p_rgh": prs,
                         **({k: final[k] for k in ('"(U|h)Final"', "p_rghFinal")} if transient else {})}}
    solid = {"solvers": {"h": hs, **({"hFinal": final["hFinal"]} if transient else {})}}
    if transient:
        fluid["PIMPLE"] = {"momentumPredictor": True, "nCorrectors": 2, "nNonOrthogonalCorrectors": 0}
        solid["PIMPLE"] = {"nNonOrthogonalCorrectors": 0}
        of.write(Path(sys_dir) / "fvSolution", {"PIMPLE": {"nOuterCorrectors": 1}})
    else:
        fluid["SIMPLE"] = {"momentumPredictor": True, "nNonOrthogonalCorrectors": 1}
        fluid["relaxationFactors"] = {"fields": {"p_rgh": 0.3, "rho": 1}, "equations": {"U": 0.7, "h": 0.9}}
        solid["SIMPLE"] = {"nNonOrthogonalCorrectors": 0}
        solid["relaxationFactors"] = {"equations": {"h": 1}}
        of.write(Path(sys_dir) / "fvSolution", {"SIMPLE": {}})
    for r in ("air", "water"):
        of.write(Path(sys_dir) / r / "fvSolution", fluid)
    of.write(Path(sys_dir) / "copper/fvSolution", solid)


def control(sys_dir, transient, end, dt, avg_from, sample_water=True):
    every = {"executeControl": "timeStep", "executeInterval": 1, "writeControl": "timeStep",
             "writeInterval": 2 if transient else 10}
    fn = {}
    for r in REGIONS:
        fn[f"q_{r}"] = {"type": "wallHeatFlux", "libs": "(fieldFunctionObjects)", "region": r,
                        "writeFields": False, **every}
    fn["forces"] = {"type": "forces", "libs": "(forces)", "region": "air", "patches": "(airToCopper)",
                    "p": "p_rgh", "rho": "rho", "CofR": "(0 0 0)", "pRef": 100000, **every}
    fn["residuals"] = {"type": "solverInfo", "libs": "(utilityFunctionObjects)", "region": "air",
                       "fields": "(U p_rgh h)", **every}
    flds = ["T", "wallHeatFlux"]
    if transient:
        fn["avg"] = {"type": "fieldAverage", "libs": "(fieldFunctionObjects)", "region": "air",
                     "timeStart": avg_from, "writeControl": "writeTime",
                     "fields": "(" + " ".join(f"{f} {{ mean on; prime2Mean off; base time; }}"
                                              for f in ("U", "T", "wallHeatFlux")) + ")"}
        flds += ["TMean", "wallHeatFluxMean"]
    fn["pipe"] = {"type": "surfaces", "libs": "(sampling)", "region": "air", "writeControl": "onEnd",
                  "interpolationScheme": "cell", "surfaceFormat": "raw", "fields": "(" + " ".join(flds) + ")",
                  "surfaces": {"pipe": {"type": "patch", "patches": "(airToCopper)", "interpolate": False}}}
    fn["plane"] = {"type": "surfaces", "libs": "(sampling)", "region": "air", "writeControl": "onEnd",
                   "interpolationScheme": "cell", "surfaceFormat": "raw", "fields": "(T U)",
                   "surfaces": {"mid": {"type": "cuttingPlane", "planeType": "pointAndNormal",
                                        "pointAndNormalDict": {"point": f"({LX / 2 + 1e-5} 0 0)", "normal": "(1 0 0)"},
                                        "interpolate": False}}}
    of.write(Path(sys_dir) / "controlDict", {
        "application": "chtMultiRegionFoam" if transient else "chtMultiRegionSimpleFoam",
        "startFrom": "latestTime", "stopAt": "endTime", "endTime": end, "deltaT": dt,
        "writeControl": "timeStep", "writeInterval": round(end / dt), "purgeWrite": 1, "writeFormat": "binary",
        "writePrecision": 10, "timePrecision": 8, "runTimeModifiable": False, "adjustTimeStep": False, "maxCo": 10,
        "functions": fn})


def constants(case, mode, water=WATER):
    c = Path(case) / "constant"
    of.write(c / "regionProperties", {"regions": "(fluid (air water) solid (copper))"})
    for r, d in (("air", AIR), ("water", water), ("copper", COPPER)):
        of.write(c / r / "thermophysicalProperties", d)
        of.write(c / r / "turbulenceProperties", {"simulationType": "laminar"})
        of.write(c / r / "radiationProperties", {"radiation": "off", "radiationModel": "none"})
        of.g_file(c / r / "g", "(0 0 -9.81)" if mode == "free" and r == "air" else "(0 0 0)")
    of.g_file(c / "g", "(0 0 -9.81)" if mode == "free" else "(0 0 0)")


def write(case, mode, grid, transient=None, end=None, dt=None, avg_from=None, np=1, upwind=False):
    """Write the whole case; returns the set-up record (also case_setup.json)."""
    case = Path(case)
    transient = True if transient is None else transient
    n = cells(grid)
    dt = dt or ((0.03 if mode == "forced" else 0.02) / GRIDS[grid] if transient else 1)
    end = end or ((110 if mode == "forced" else 45) if transient else 3000)
    avg_from = avg_from if avg_from is not None else (end - 50 if mode == "forced" else end - 15)
    air_mesh(case / "system/air/blockMeshDict", n)
    copper_mesh(case / "system/copper/blockMeshDict", n)
    water_mesh(case / "system/water/blockMeshDict", n)
    constants(case, mode)
    fields(case, mode)
    schemes(case / "system", transient, upwind)
    solution(case / "system", transient)
    control(case / "system", transient, end, dt, avg_from)
    of.decompose_dicts(case, REGIONS, np, {None: (1, 1, np)})
    setup = dict(case="HT-02", mode=mode, grid=grid, transient=transient, end=end, dt=dt, averaged_from=avg_from,
                 cells_around=4 * n["arc"], radial_cells=n["ring"], refinement=GRIDS[grid],
                 convection="first-order upwind" if upwind else "second-order linear-upwind",
                 T_water_K=T_WATER[mode], T_air_K=T_INF)
    (case / "case_setup.json").write_text(json.dumps(setup, indent=2) + "\n", encoding="utf-8")
    return setup


def main():
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("case", type=Path)
    ap.add_argument("--mode", choices=T_WATER, required=True)
    ap.add_argument("--grid", choices=GRIDS, required=True)
    ap.add_argument("--steady", action="store_true")
    ap.add_argument("--end", type=float)
    ap.add_argument("--dt", type=float)
    ap.add_argument("--average-from", type=float)
    ap.add_argument("--upwind", action="store_true")
    ap.add_argument("--np", type=int, default=1)
    ap.add_argument("--run", action="store_true")
    a = ap.parse_args()
    s = write(a.case, a.mode, a.grid, not a.steady, a.end, a.dt, a.average_from, np=a.np, upwind=a.upwind)
    if a.run:
        solver = "chtMultiRegionFoam" if s["transient"] else "chtMultiRegionSimpleFoam"
        print(json.dumps(of.execute(a.case, REGIONS, a.np, solver, [f"blockMesh -region {r}" for r in REGIONS])))


if __name__ == "__main__":
    main()
