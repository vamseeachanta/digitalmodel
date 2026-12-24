"""Generate the hot-aisle/cold-aisle data center pod case (buoyantSimpleFoam).

Ten racks in two rows of five face a shared open (uncontained) cold aisle.
Cooling air enters through floor grilles across the cold aisle (raised-floor
CRAH supply) and returns through ceiling grilles over the two hot aisles.
Each rack is a solid block: its front face draws a fixed mass flow and its
rear face returns the same flow at the flux-weighted intake temperature plus
the rack rise P/(m cp) (``outletMappedUniformInlet``). Intake face
temperatures give the server inlet temperatures.

usage: python make_case.py <case_dir> --rack-kw 40 --liquid 0.0 [--cell 0.1] [--iters 3000]
"""

from __future__ import annotations

import argparse
import json
import sys
from pathlib import Path

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parent / "common"))
sys.path.insert(0, str(HERE.parents[5] / "src"))

from foamio import field, write_dict  # noqa: E402

from digitalmodel.thermal.datacenter import CP_AIR, RowDesign  # noqa: E402

ROOM = (5.4, 7.2, 3.6)  # x along the rows, y across, z up from raised floor
RACK_W, RACK_D, RACK_H = 0.6, 1.2, 2.2
N_PER_ROW = 5
X0 = 1.2  # first rack starts here
ROW_A = (1.8, 3.0)  # y range, front (intake) at y = 3.0
ROW_B = (4.2, 5.4)  # front at y = 4.2
COLD = (3.0, 4.2)
HOT_A = (0.6, 1.8)
HOT_B = (5.4, 6.6)
EPS = 0.005


def racks() -> dict:
    out = {}
    for i in range(N_PER_ROW):
        x0, x1 = X0 + i * RACK_W, X0 + (i + 1) * RACK_W
        out[f"A{i + 1}"] = {"box": ((x0, ROW_A[0], 0.0), (x1, ROW_A[1], RACK_H)),
                            "front_y": ROW_A[1], "rear_y": ROW_A[0], "x": (x0, x1)}
        out[f"B{i + 1}"] = {"box": ((x0, ROW_B[0], 0.0), (x1, ROW_B[1], RACK_H)),
                            "front_y": ROW_B[0], "rear_y": ROW_B[1], "x": (x0, x1)}
    return out


def fbox(x0, x1, y0, y1, z0, z1, e=EPS):
    return f"({x0 - e} {y0 - e} {z0 - e}) ({x1 + e} {y1 + e} {z1 + e})"


def write(case: Path, design: RowDesign, cell: float, iters: int) -> dict:
    s, c, z = case / "system", case / "constant", case / "0.orig"
    L, B, H = ROOM
    nx, ny, nz = (round(v / cell) for v in ROOM)
    rk = racks()
    xa, xb = X0, X0 + N_PER_ROW * RACK_W

    write_dict(s / "blockMeshDict", {
        "scale": 1,
        "vertices": f"((0 0 0) ({L} 0 0) ({L} {B} 0) (0 {B} 0) (0 0 {H}) ({L} 0 {H}) ({L} {B} {H}) (0 {B} {H}))",
        "blocks": f"(hex (0 1 2 3 4 5 6 7) ({nx} {ny} {nz}) simpleGrading (1 1 1))",
        "boundary": "(\n    walls { type wall; faces ((0 4 7 3) (1 2 6 5) (0 1 5 4) (3 7 6 2) (0 3 2 1) (4 5 6 7)); }\n"
                    "    rackWalls { type wall; faces (); }\n)",
    })
    boxes = " ".join(fbox(lo[0], hi[0], lo[1], hi[1], lo[2], hi[2], -EPS)
                     for lo, hi in (r["box"] for r in rk.values()))
    write_dict(s / "topoSetDict.cells", {"actions": [
        {"name": "solid", "type": "cellSet", "action": "new", "source": "boxToCell", "boxes": f"({boxes})"},
        {"name": "fluid", "type": "cellSet", "action": "new", "source": "cellToCell", "sets": "(solid)"},
        {"name": "fluid", "type": "cellSet", "action": "invert"}]})

    acts, patches = [], []

    def fs(name, box):
        acts.append({"name": name, "type": "faceSet", "action": "new", "source": "boxToFace",
                     "boxes": f"({box})"})
        patches.append({"name": name, "patchInfo": {"type": "patch"}, "constructFrom": "set", "set": name})

    for n, r in rk.items():
        x0, x1 = r["x"]
        fs(f"in_{n}", fbox(x0, x1, r["front_y"], r["front_y"], 0, RACK_H))
        fs(f"out_{n}", fbox(x0, x1, r["rear_y"], r["rear_y"], 0, RACK_H))
    fs("supply", fbox(xa, xb, COLD[0], COLD[1], 0, 0))
    acts.append({"name": "ret", "type": "faceSet", "action": "new", "source": "boxToFace",
                 "boxes": f"({fbox(xa, xb, *HOT_A, H, H)} {fbox(xa, xb, *HOT_B, H, H)})"})
    patches.append({"name": "return", "patchInfo": {"type": "patch"}, "constructFrom": "set", "set": "ret"})
    write_dict(s / "topoSetDict.faces", {"actions": acts})
    write_dict(s / "createPatchDict", {"pointSync": False, "patches": patches})
    write_dict(s / "decomposeParDict", {"numberOfSubdomains": 6, "method": "scotch"})

    fo = {"minmax": {"type": "fieldMinMax", "libs": "(fieldFunctionObjects)", "writeControl": "timeStep",
                     "writeInterval": 50, "log": False, "fields": "(T U)", "location": True},
          "returnT": {"type": "surfaceFieldValue", "libs": "(fieldFunctionObjects)", "writeControl": "timeStep",
                      "writeInterval": 50, "log": False, "writeFields": False, "regionType": "patch",
                      "name": "return", "operation": "weightedAverage", "weightField": "phi", "fields": "(T)"},
          "intakes": {"type": "surfaces", "libs": "(sampling)", "writeControl": "writeTime",
                      "surfaceFormat": "raw", "fields": "(T)",
                      "surfaces": {"intakes": {"type": "patch", "patches": "(\"in_.*\")",
                                               "interpolate": False},
                                   "racktops": {"type": "patch", "patches": "(\"out_.*\")",
                                                "interpolate": False}}},
          "returnFlow": {"type": "surfaceFieldValue", "libs": "(fieldFunctionObjects)",
                         "writeControl": "timeStep", "writeInterval": 50, "log": False, "writeFields": False,
                         "regionType": "patch", "name": "return", "operation": "sum", "fields": "(phi)"}}
    write_dict(s / "controlDict", {
        "application": "buoyantSimpleFoam", "startFrom": "latestTime", "startTime": 0, "stopAt": "endTime",
        "endTime": iters, "deltaT": 1, "writeControl": "timeStep", "writeInterval": iters, "purgeWrite": 1,
        "writeFormat": "ascii", "writePrecision": 7, "timeFormat": "general", "runTimeModifiable": True,
        "functions": fo})
    write_dict(s / "fvSchemes", {
        "ddtSchemes": {"default": "steadyState"},
        "gradSchemes": {"default": "Gauss linear", "grad(U)": "cellLimited Gauss linear 1",
                        "grad(h)": "cellLimited Gauss linear 1"},
        "divSchemes": {"default": "none", "div(phi,U)": "bounded Gauss linearUpwind grad(U)",
                       "div(phi,h)": "bounded Gauss linearUpwind grad(h)", "div(phi,K)": "bounded Gauss upwind",
                       "div(phi,k)": "bounded Gauss upwind", "div(phi,epsilon)": "bounded Gauss upwind",
                       "div(phi,Ekp)": "bounded Gauss upwind",
                       "div(((rho*nuEff)*dev2(T(grad(U)))))": "Gauss linear"},
        "laplacianSchemes": {"default": "Gauss linear corrected"},
        "interpolationSchemes": {"default": "linear"}, "snGradSchemes": {"default": "corrected"}})
    write_dict(s / "fvSolution", {
        "solvers": {"p_rgh": {"solver": "GAMG", "smoother": "GaussSeidel", "tolerance": 1e-7, "relTol": 0.01},
                    "\"(U|h|k|epsilon)\"": {"solver": "PBiCGStab", "preconditioner": "DILU",
                                             "tolerance": 1e-7, "relTol": 0.1}},
        "SIMPLE": {"momentumPredictor": True, "nNonOrthogonalCorrectors": 0,
                   "residualControl": {"p_rgh": 1e-5, "U": 1e-5, "h": 1e-6, "\"(k|epsilon)\"": 1e-5}},
        "relaxationFactors": {"fields": {"p_rgh": 0.5},
                              "equations": {"U": 0.5, "h": 0.5, "\"(k|epsilon)\"": 0.6}}})
    write_dict(c / "g", {"dimensions": "[0 1 -2 0 0 0 0]", "value": "(0 0 -9.81)"},
               cls="uniformDimensionedVectorField")
    write_dict(c / "thermophysicalProperties", {
        "thermoType": {"type": "heRhoThermo", "mixture": "pureMixture", "transport": "const", "thermo": "hConst",
                       "equationOfState": "perfectGas", "specie": "specie", "energy": "sensibleEnthalpy"},
        "mixture": {"specie": {"molWeight": 28.96}, "thermodynamics": {"Cp": CP_AIR, "Hf": 0},
                    "transport": {"mu": 1.83e-05, "Pr": 0.71}}})
    write_dict(c / "turbulenceProperties", {"simulationType": "RAS",
                                             "RAS": {"RASModel": "realizableKE", "turbulence": True,
                                                     "printCoeffs": True}})

    ts = design.supply_c + 273.15
    m_rack = design.rack_kg_s
    dT = design.rack_air_w / (m_rack * CP_AIR)
    wall = "\"(walls|rackWalls)\""
    calc0 = {"type": "calculated", "value": "uniform 0"}
    U = {wall: {"type": "noSlip"},
         "supply": {"type": "flowRateInletVelocity", "massFlowRate": f"constant {design.supply_kg_s:.6g}",
                    "rhoInlet": 1.19, "value": "uniform (0 0 0)"},
         "return": {"type": "pressureInletOutletVelocity", "value": "uniform (0 0 0)"},
         "\"in_.*\"": {"type": "flowRateOutletVelocity", "massFlowRate": f"constant {m_rack:.6g}",
                       "value": "uniform (0 0 0)"},
         "\"out_.*\"": {"type": "flowRateInletVelocity", "massFlowRate": f"constant {m_rack:.6g}",
                        "rhoInlet": 1.15, "value": "uniform (0 0 0)"}}
    field(z / "U", "volVectorField", "[0 1 -1 0 0 0 0]", "uniform (0 0 0)", U)
    T = {wall: {"type": "zeroGradient"}, "supply": {"type": "fixedValue", "value": f"uniform {ts}"},
         "return": {"type": "inletOutlet", "inletValue": f"uniform {ts}", "value": f"uniform {ts}"},
         "\"in_.*\"": {"type": "zeroGradient"}}
    for n in rk:
        T[f"out_{n}"] = {"type": "outletMappedUniformInlet",
                         "outlets": {f"in_{n}": {"fraction": 1, "offset": round(dT, 6), "timeDelay": 0}},
                         "value": f"uniform {ts + dT}"}
    field(z / "T", "volScalarField", "[0 0 0 1 0 0 0]", f"uniform {ts}", T)
    ff = {"type": "fixedFluxPressure", "value": "uniform 1e5"}
    field(z / "p_rgh", "volScalarField", "[1 -1 -2 0 0 0 0]", "uniform 1e5",
          {wall: ff, "supply": ff, "\"(in|out)_.*\"": ff,
           "return": {"type": "prghTotalPressure", "p0": "uniform 1e5", "value": "uniform 1e5"}})
    field(z / "p", "volScalarField", "[1 -1 -2 0 0 0 0]", "uniform 1e5",
          {"\".*\"": {"type": "calculated", "value": "uniform 1e5"}})
    k0, e0 = 0.01, 0.005
    inl = "\"(supply|out_.*)\""
    field(z / "k", "volScalarField", "[0 2 -2 0 0 0 0]", f"uniform {k0}",
          {wall: {"type": "kqRWallFunction", "value": f"uniform {k0}"},
           inl: {"type": "turbulentIntensityKineticEnergyInlet", "intensity": 0.05, "value": f"uniform {k0}"},
           "return": {"type": "inletOutlet", "inletValue": f"uniform {k0}", "value": f"uniform {k0}"},
           "\"in_.*\"": {"type": "zeroGradient"}})
    field(z / "epsilon", "volScalarField", "[0 2 -3 0 0 0 0]", f"uniform {e0}",
          {wall: {"type": "epsilonWallFunction", "value": f"uniform {e0}"},
           inl: {"type": "turbulentMixingLengthDissipationRateInlet", "mixingLength": 0.02,
                 "value": f"uniform {e0}"},
           "return": {"type": "inletOutlet", "inletValue": f"uniform {e0}", "value": f"uniform {e0}"},
           "\"in_.*\"": {"type": "zeroGradient"}})
    field(z / "nut", "volScalarField", "[0 2 -1 0 0 0 0]", "uniform 0",
          {wall: {"type": "nutkWallFunction", "value": "uniform 0"}, "\"(supply|return|in_.*|out_.*)\"": calc0})
    field(z / "alphat", "volScalarField", "[1 -1 -1 0 0 0 0]", "uniform 0",
          {wall: {"type": "compressible::alphatWallFunction", "Prt": 0.85, "value": "uniform 0"},
           "\"(supply|return|in_.*|out_.*)\"": calc0})

    setup = {"room_m": ROOM, "cell_m": cell, "blocks": [nx, ny, nz], "racks": rk,
             "rack_size_m": [RACK_W, RACK_D, RACK_H], "cold_aisle_y": COLD, "hot_aisles_y": [HOT_A, HOT_B],
             "supply_area_m2": (xb - xa) * (COLD[1] - COLD[0]), "iterations": iters,
             "design": design.as_dict()}
    setup["supply_velocity_m_s"] = design.supply_kg_s / 1.19 / setup["supply_area_m2"]
    (case / "case_setup.json").write_text(json.dumps(setup, indent=2) + "\n")
    return setup


def main() -> None:
    ap = argparse.ArgumentParser()
    ap.add_argument("case", type=Path)
    ap.add_argument("--rack-kw", type=float, default=40.0)
    ap.add_argument("--liquid", type=float, default=0.0, help="fraction of rack heat to direct liquid cooling")
    ap.add_argument("--rack-dt", type=float, default=15.0)
    ap.add_argument("--supply-c", type=float, default=20.0)
    ap.add_argument("--supply-ratio", type=float, default=1.1)
    ap.add_argument("--cell", type=float, default=0.1)
    ap.add_argument("--iters", type=int, default=3000)
    a = ap.parse_args()
    d = RowDesign(2 * N_PER_ROW, a.rack_kw, a.liquid, a.rack_dt, a.supply_c, a.supply_ratio)
    setup = write(a.case, d, a.cell, a.iters)
    print(json.dumps({k: setup[k] for k in ("supply_velocity_m_s", "design")}, indent=1))


if __name__ == "__main__":
    main()
