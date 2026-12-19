"""HT-04: plate-fin heat sink in an air duct, half domain (Ventola et al. 2016).

Fourteen aluminium fins on a base that is let into the duct floor, heated by a
power transistor through a 1.555 cm2 patch under the base. Flow rate, power and
air temperature are the measured values of the paper's Table 2. Air and aluminium
are solved together with chtMultiRegionSimpleFoam, k-omega SST, walls resolved.

Half of the duct is solved; the symmetry plane is the middle of the central gap.
The junction-to-case resistance (0.5 K/W, transistor data sheet) is outside the
model and is added in the reduction, as the paper does.
"""

from __future__ import annotations

import argparse
import json
import shutil
import sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "common"))
import ofcase as of  # noqa: E402

REGIONS = ["air", "sink"]
GRIDS = {"coarse": 1.0, "medium": 1.3, "fine": 1.69}
L, W, TB, NF, H, TF = 57.2e-3, 41.4e-3, 8.4e-3, 14, 21.8e-3, 1.0e-3
GAP = (W - NF * TF) / (NF - 1)                   # 2.108 mm; the paper rounds to 2.1
DUCT_B, DUCT_H = 74.7e-3, 130.7e-3
# Heated patch: the paper gives only its area, 1.555 cm2. Its edge is put on the outer face of
# the second fin so that every grid heats exactly the same area.
SRC_Y = 2 * (1.5 * GAP + 2 * TF)                 # 10.3 mm across the flow
SRC_X = 1.555e-4 / SRC_Y                         # 15.1 mm along the flow
UP, DOWN = 3 * L, 6 * L
R_JC = 0.5
# nominal speed: flow m3/s, power W, air deg C, measured R_ja K/W (Ventola Table 2)
POINTS = {"5.6": (0.054, 56.64, 23.8, 1.31), "8.8": (0.086, 82.36, 24.8, 1.14), "11.5": (0.112, 85.07, 25.8, 1.08)}
RHO, MU, CP, K_AIR, K_AL = 1.1794, 1.8415e-5, 1013.4, 0.0259, 209.0
TU, NUT_RATIO = 0.05, 10.0                        # inlet turbulence is not reported; assumed


def lattice(s):
    def n(v):
        return max(2, round(v * s))

    xp = [-UP, 0.0, (L - SRC_X) / 2, (L + SRC_X) / 2, L, L + DOWN]
    cx = [(n(22), 1 / 60), (n(22), 12), (n(9), 1), (n(16), 0.35), (n(34), 80)]
    yp, cy = [0.0], []
    y = GAP / 2
    yp.append(y)
    cy.append((n(6), 1 / 5))
    for i in range(NF // 2):
        yp.append(yp[-1] + TF)
        cy.append((n(3), 1))
        if i < NF // 2 - 1:
            yp.append(yp[-1] + GAP)
            cy.append((n(12), of.two_sided(5)))
    yp.append(DUCT_B / 2)
    cy.append((n(16), 25))
    zp = [-TB, 0.0, H, DUCT_H]
    cz = [(n(6), 1), (n(26), of.two_sided(12)), (n(20), 60)]
    last = len(cy) - 1

    def zone(i, j, k):
        in_x = 1 <= i <= 3
        if k == 0:
            return "sink" if in_x and j < last else None
        if k == 1 and in_x and j % 2 == 1 and j < last:
            return "sink"
        return "air"

    def patch(i, j, k, side):
        z = zone(i, j, k)
        if side == "-y" and j == 0:
            return "symmetry"
        if z == "sink":
            return "base" if side == "-z" else "insulated"
        return {"-x": "inlet", "+x": "outlet", "+y": "ductSide", "+z": "ductTop", "-z": "ductFloor"}[side]

    return of.Lattice((xp, yp, zp), (cx, cy, cz), zone, patch,
                      {"symmetry": "symmetryPlane", "base": "wall", "insulated": "wall", "ductSide": "wall",
                       "ductTop": "wall", "ductFloor": "wall"})


def write(case, speed, grid, end=None, np_=8, laminar=False):
    case = Path(case)
    end = end or {"coarse": 800, "medium": 400, "fine": 400}[grid]
    flow, power, t_c, r_meas = POINTS[speed]
    t_in, u_in = t_c + 273.15, flow / (DUCT_B * DUCT_H)
    k_in = 1.5 * (TU * u_in) ** 2
    om_in = k_in / (NUT_RATIO * MU / RHO)
    lat = lattice(GRIDS[grid])
    lat.write(case / "system/blockMeshDict")
    c, z, s = case / "constant", case / "0.orig", case / "system"
    of.write(c / "regionProperties", {"regions": "(fluid (air) solid (sink))"})
    of.write(c / "air/thermophysicalProperties", {
        "thermoType": dict(type="heRhoThermo", mixture="pureMixture", transport="const", thermo="hConst",
                           equationOfState="incompressiblePerfectGas", specie="specie", energy="sensibleEnthalpy"),
        "mixture": {"specie": {"molWeight": 28.96}, "equationOfState": {"pRef": RHO * 8314.47 / 28.96 * 298.15},
                    "thermodynamics": {"Cp": CP, "Hf": 0}, "transport": {"mu": MU, "Pr": MU * CP / K_AIR}}})
    of.write(c / "sink/thermophysicalProperties", {
        "thermoType": dict(type="heSolidThermo", mixture="pureMixture", transport="constIso", thermo="hConst",
                           equationOfState="rhoConst", specie="specie", energy="sensibleEnthalpy"),
        "mixture": {"specie": {"molWeight": 27}, "transport": {"kappa": K_AL},
                    "thermodynamics": {"Hf": 0, "Cp": 897}, "equationOfState": {"rho": 2700}}})
    of.write(c / "air/turbulenceProperties", {"simulationType": "laminar"} if laminar else {
        "simulationType": "RAS", "RAS": {"RASModel": "kOmegaSST", "turbulence": True, "printCoeffs": True}})
    of.g_file(c / "g", "(0 0 0)")
    for r in REGIONS:
        of.g_file(c / r / "g", "(0 0 0)")
        of.write(c / r / "radiationProperties", {"radiation": "off", "radiationModel": "none"})

    sym = {"type": "symmetryPlane"}
    wall = '"(duct.*|air_to_sink)"'
    of.field(z / "air/U", "[0 1 -1 0 0 0 0]", f"uniform ({u_in:.8g} 0 0)", {
        "inlet": {"type": "fixedValue", "value": "$internalField"},
        "outlet": {"type": "inletOutlet", "inletValue": "uniform (0 0 0)", "value": "$internalField"},
        wall: {"type": "noSlip"}, "symmetry": sym}, "volVectorField")
    of.field(z / "air/p_rgh", "[1 -1 -2 0 0 0 0]", "uniform 0", {
        "outlet": {"type": "fixedValue", "value": "uniform 0"}, "inlet": {"type": "zeroGradient"},
        wall: {"type": "zeroGradient"}, "symmetry": sym})
    of.field(z / "air/T", "[0 0 0 1 0 0 0]", f"uniform {t_in}", {
        "inlet": {"type": "fixedValue", "value": f"uniform {t_in}"},
        "outlet": {"type": "inletOutlet", "inletValue": f"uniform {t_in}", "value": f"uniform {t_in}"},
        "duct.*": {"type": "zeroGradient"}, "air_to_sink": of.coupled("fluidThermo", t_in + 40), "symmetry": sym})
    io = lambda v: {"type": "inletOutlet", "inletValue": f"uniform {v:.8g}", "value": f"uniform {v:.8g}"}  # noqa: E731
    fx = lambda v: {"type": "fixedValue", "value": f"uniform {v:.8g}"}  # noqa: E731
    of.field(z / "air/k", "[0 2 -2 0 0 0 0]", f"uniform {k_in:.8g}", {
        "inlet": fx(k_in), "outlet": io(k_in), wall: {"type": "fixedValue", "value": "uniform 1e-12"}, "symmetry": sym})
    of.field(z / "air/omega", "[0 0 -1 0 0 0 0]", f"uniform {om_in:.8g}", {
        "inlet": fx(om_in), "outlet": io(om_in), wall: {"type": "omegaWallFunction", "value": f"uniform {om_in:.8g}"},
        "symmetry": sym})
    calc = {"type": "calculated", "value": "uniform 0"}
    of.field(z / "air/nut", "[0 2 -1 0 0 0 0]", "uniform 0", {
        '"(inlet|outlet)"': calc, wall: {"type": "nutLowReWallFunction", "value": "uniform 0"}, "symmetry": sym})
    of.field(z / "air/alphat", "[1 -1 -1 0 0 0 0]", "uniform 0", {
        '"(inlet|outlet)"': calc, wall: {"type": "fixedValue", "value": "uniform 0"}, "symmetry": sym})
    for r in REGIONS:
        of.field(z / r / "p", "[1 -1 -2 0 0 0 0]", "uniform 0", {".*": calc, "symmetry": sym})
    # heat enters through the part of the base over the transistor
    q = power / (SRC_X * SRC_Y)
    of.field(z / "sink/T", "[0 0 0 1 0 0 0]", f"uniform {t_in + 40}", {
        "sink_to_air": of.coupled("solidThermo", t_in + 40), "insulated": {"type": "zeroGradient"}, "symmetry": sym,
        "base": {"type": "zeroGradient"},
        "source": {"type": "externalWallHeatFluxTemperature", "mode": "power", "Q": power / 2,
                   "kappaMethod": "solidThermo", "value": f"uniform {t_in + 40}"}})

    sch = {"ddtSchemes": {"default": "steadyState"},
           "gradSchemes": {"default": "Gauss linear", "limited": "cellLimited Gauss linear 1",
                           "grad(U)": "cellLimited Gauss linear 1", "grad(k)": "$limited", "grad(omega)": "$limited"},
           "divSchemes": {"default": "none", "div(phi,U)": "bounded Gauss linearUpwind grad(U)",
                          "div(phi,h)": "bounded Gauss limitedLinear 1", "div(phi,K)": "bounded Gauss linear",
                          "div(phi,k)": "bounded Gauss limitedLinear 1", "div(phi,omega)": "bounded Gauss limitedLinear 1",
                          "div(((rho*nuEff)*dev2(T(grad(U)))))": "Gauss linear"},
           "laplacianSchemes": {"default": "Gauss linear orthogonal"}, "interpolationSchemes": {"default": "linear"},
           "snGradSchemes": {"default": "orthogonal"}, "wallDist": {"method": "meshWave"}}
    for r in [None, *REGIONS]:
        of.write(s / (r or "") / "fvSchemes", sch)
    of.write(s / "fvSolution", {"SIMPLE": {}})
    of.write(s / "air/fvSolution", {
        "solvers": {"rho": {"solver": "PCG", "preconditioner": "DIC", "tolerance": 1e-9, "relTol": 0},
                    "p_rgh": {"solver": "GAMG", "smoother": "DICGaussSeidel", "tolerance": 1e-9, "relTol": 0.03},
                    '"(U|k|omega)"': {"solver": "PBiCGStab", "preconditioner": "DILU", "tolerance": 1e-11, "relTol": 0.1},
                    "h": {"solver": "PBiCGStab", "preconditioner": "DILU", "tolerance": 1e-12, "relTol": 0.03}},
        "SIMPLE": {"momentumPredictor": True, "nNonOrthogonalCorrectors": 0},
        "relaxationFactors": {"fields": {"p_rgh": 0.3, "rho": 1},
                              "equations": {"U": 0.7, "h": 0.95, '"(k|omega)"': 0.6}}})
    of.write(s / "sink/fvSolution", {
        "solvers": {"h": {"solver": "GAMG", "smoother": "DICGaussSeidel", "tolerance": 1e-12, "relTol": 0.001}},
        "SIMPLE": {"nNonOrthogonalCorrectors": 0}, "relaxationFactors": {"equations": {"h": 1}}})
    # cut the heated patch out of the base after the regions are split
    eps = 1e-6
    of.write(s / "sink/topoSetDict", {"actions": [
        {"name": "sourceFaces", "type": "faceSet", "action": "new", "source": "patchToFace", "patch": "base"},
        {"name": "sourceFaces", "type": "faceSet", "action": "subset", "source": "boxToFace",
         "min": ((L - SRC_X) / 2 - eps, -1.0, -TB - eps), "max": ((L + SRC_X) / 2 + eps, SRC_Y / 2 + eps, -TB + eps)}]})
    of.write(s / "sink/createPatchDict", {"pointSync": False, "patches": [
        {"name": "source", "patchInfo": {"type": "wall"}, "constructFrom": "set", "set": "sourceFaces"}]})

    every = {"executeControl": "timeStep", "executeInterval": 10, "writeControl": "timeStep", "writeInterval": 10}
    fn = {f"q_{r}": {"type": "wallHeatFlux", "libs": "(fieldFunctionObjects)", "region": r, "writeFields": False,
                     **every} for r in REGIONS}

    def sfv(region, patch, op, fields, **extra):
        return {"type": "surfaceFieldValue", "libs": "(fieldFunctionObjects)", "region": region, "regionType": "patch",
                "name": patch, "operation": op, "fields": f"({fields})", "writeFields": False, **extra, **every}

    fn["source"] = sfv("sink", "source", "areaAverage", "T")
    fn["sourceMax"] = sfv("sink", "source", "max", "T")
    fn["wetted"] = sfv("sink", "sink_to_air", "areaAverage", "T")
    fn["pIn"] = sfv("air", "inlet", "areaAverage", "p_rgh")
    fn["mOut"] = sfv("air", "outlet", "sum", "phi")
    fn["tOut"] = sfv("air", "outlet", "weightedAverage", "T", weightField="phi")
    fn["forces"] = {"type": "forces", "libs": "(forces)", "region": "air", "patches": "(air_to_sink)", "p": "p_rgh",
                    "rho": "rho", "CofR": "(0 0 0)", "pRef": 0, **every}
    fn["yPlus"] = {"type": "yPlus", "libs": "(fieldFunctionObjects)", "region": "air", "writeFields": False,
                   "executeControl": "onEnd", "writeControl": "onEnd"}
    fn["residuals"] = {"type": "solverInfo", "libs": "(utilityFunctionObjects)", "region": "air",
                       "fields": "(U p_rgh h k omega)", **every}
    cut = {"type": "surfaces", "libs": "(sampling)", "writeControl": "onEnd", "interpolationScheme": "cell",
           "surfaceFormat": "raw"}

    def plane(pt, nrm):
        return {"type": "cuttingPlane", "planeType": "pointAndNormal", "interpolate": False,
                "pointAndNormalDict": {"point": pt, "normal": nrm}}

    cuts = {"cross": plane(f"({L / 2 + 1e-5} 0 0)", "(1 0 0)"), "gap": plane(f"(0 {GAP + TF + 1e-5} 0)", "(0 1 0)"),
            "half": plane(f"(0 0 {H / 2 + 1e-5})", "(0 0 1)")}
    fn["airCuts"] = {**cut, "region": "air", "fields": "(T U)", "surfaces": cuts}
    fn["sinkCuts"] = {**cut, "region": "sink", "fields": "(T)", "surfaces": {"cross": cuts["cross"]}}
    of.write(s / "controlDict", {
        "application": "chtMultiRegionSimpleFoam", "startFrom": "latestTime", "stopAt": "endTime", "endTime": end,
        "deltaT": 1, "writeControl": "timeStep", "writeInterval": end, "purgeWrite": 1, "writeFormat": "binary",
        "writePrecision": 10, "timePrecision": 8, "runTimeModifiable": True, "functions": fn})
    of.decompose_dicts(case, REGIONS, np_, {None: (np_ // 2, 1, 2)})
    setup = dict(case="HT-04", speed=speed, grid=grid, refinement=GRIDS[grid], flow_m3_s=flow, u_in=u_in,
                 power_W=power, T_in_C=t_c, R_ja_measured=r_meas, R_jc=R_JC, source_flux_W_m2=q, gap_mm=GAP * 1e3,
                 model="laminar" if laminar else "k-omega SST", cells=lat.counts(), inlet_turbulence=dict(
                     intensity=TU, viscosity_ratio=NUT_RATIO, status="assumed, not reported"))
    (case / "case_setup.json").write_text(json.dumps(setup, indent=2) + "\n", encoding="utf-8")
    return setup


MESH = ["blockMesh", "splitMeshRegions -cellZones -overwrite", "topoSet -region sink",
        "createPatch -region sink -overwrite"]


def install_fields(case):
    """Put the initial fields in place once the regions and the heated patch exist."""
    shutil.rmtree(Path(case) / "0", ignore_errors=True)        # splitMeshRegions leaves cellToRegion here
    shutil.copytree(Path(case) / "0.orig", Path(case) / "0")


def speed_scale(case, source):
    """Factors that carry a solution to another air speed; None when the speed is the same."""
    new, old = (json.loads((Path(c) / "case_setup.json").read_text(encoding="utf-8")) for c in (case, source))
    r = new["u_in"] / old["u_in"]
    if abs(r - 1) < 1e-9:
        return None
    rise = new["power_W"] / old["power_W"] * r**-0.55        # h grows as about U^0.55 here
    return {"U": (r, 0, 0), "p_rgh": (r * r, 0, 0), "k": (r * r, 0, 0), "omega": (r, 0, 0),
            "T": (rise, old["T_in_C"] + 273.15, new["T_in_C"] + 273.15)}


def main():
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("case", type=Path)
    ap.add_argument("--speed", choices=POINTS, required=True)
    ap.add_argument("--grid", choices=GRIDS, required=True)
    ap.add_argument("--start-from", type=Path, help="finished coarser case whose fields start this run")
    ap.add_argument("--laminar", action="store_true")
    ap.add_argument("--end", type=int)
    ap.add_argument("--np", type=int, default=8)
    ap.add_argument("--run", action="store_true")
    a = ap.parse_args()
    print(write(a.case, a.speed, a.grid, a.end, a.np, a.laminar))

    def begin(case):
        install_fields(case)
        if a.start_from:
            of.map_fields(case, a.start_from, a.np, REGIONS, speed_scale(case, a.start_from))

    if a.run:
        print(json.dumps(of.execute(a.case, REGIONS, a.np, "chtMultiRegionSimpleFoam", MESH,
                                    begin)))


if __name__ == "__main__":
    main()
