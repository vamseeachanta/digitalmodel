"""Generate the engine room ventilation case (buoyantSimpleFoam, radiation off).

Generic mid-size cargo ship engine room as a box, one two-stroke main engine
and two diesel gensets as heat-emitting blocks, supply openings on the side
shell, exhaust openings in the deckhead (casing), and engine turbocharger
intakes drawing room air. Flow rates and heat loads come from the ISO 8861
hand calculation in ``digitalmodel.thermal.iso8861``.

usage: python make_case.py <case_dir> [--cell 0.3] [--iters 2500] [--radiation none|P1|fvDOM]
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

from digitalmodel.thermal.iso8861 import T_OUTSIDE_C, typical_engine_room, ventilation  # noqa: E402

# Geometry, metres. x aft->fore, y port(+)/stbd(-), z up from tank top.
# Every coordinate is a multiple of the 0.3 m base cell so blocks align with the mesh.
ROOM = (24.0, 19.2, 12.0)
BOXES = {
    "mainEngine": ((8.1, -1.5, 0.0), (16.2, 1.5, 7.2)),
    "genset1": ((2.1, 4.2, 0.0), (6.9, 6.0, 2.7)),
    "genset2": ((2.1, -6.0, 0.0), (6.9, -4.2, 2.7)),
}
INTAKES = {  # turbocharger / air filter intakes on top of each engine
    "meIntake": ((13.5, -1.5, 7.2), (16.2, 1.5, 7.2)),
    "gs1Intake": ((2.1, 4.2, 2.7), (3.3, 6.0, 2.7)),
    "gs2Intake": ((2.1, -6.0, 2.7), (3.3, -4.2, 2.7)),
}
SUPPLY = [  # 1.2 m x 1.2 m duct outlets on the side shell
    ((5.1, 9.6, 3.0), (6.3, 9.6, 4.2)),
    ((11.7, 9.6, 3.0), (12.9, 9.6, 4.2)),
    ((5.1, -9.6, 3.0), (6.3, -9.6, 4.2)),
    ((11.7, -9.6, 3.0), (12.9, -9.6, 4.2)),
]
EXHAUST = [  # 2.4 m x 2.4 m openings into the engine casing
    ((16.8, 1.2, 12.0), (19.2, 3.6, 12.0)),
    ((16.8, -3.6, 12.0), (19.2, -1.2, 12.0)),
]
T_AMB = T_OUTSIDE_C + 273.15
EPS = 0.01


def grow(box, e=EPS):
    (x0, y0, z0), (x1, y1, z1) = box
    return f"({x0 - e} {y0 - e} {z0 - e}) ({x1 + e} {y1 + e} {z1 + e})"


def hand_calc() -> dict:
    srcs = typical_engine_room()
    res = ventilation(srcs)
    d = res.as_dict()
    d["source_map"] = {"mainEngine": "main_engine", "genset1": "genset_1", "genset2": "genset_2"}
    return d


def write(case: Path, cell: float, iters: int, radiation: str) -> dict:
    hc = hand_calc()
    L, B, H = ROOM
    nx, ny, nz = (round(v / cell) for v in ROOM)
    s = case / "system"
    c = case / "constant"
    z = case / "0.orig"

    write_dict(s / "blockMeshDict", {
        "scale": 1,
        "vertices": f"""
(
    (0 {-B / 2} 0) ({L} {-B / 2} 0) ({L} {B / 2} 0) (0 {B / 2} 0)
    (0 {-B / 2} {H}) ({L} {-B / 2} {H}) ({L} {B / 2} {H}) (0 {B / 2} {H})
)""",
        "blocks": f"(hex (0 1 2 3 4 5 6 7) ({nx} {ny} {nz}) simpleGrading (1 1 1))",
        "boundary": """
(
    walls { type wall; faces ((0 4 7 3) (1 2 6 5) (0 1 5 4) (3 7 6 2) (0 3 2 1) (4 5 6 7)); }
    hotSurfaces { type wall; faces (); }
)""",
    })

    # Stage 1: remove engine volumes. Stage 2: carve patches out of the boundary.
    cells_actions = [{"name": "solid", "type": "cellSet", "action": "new", "source": "boxToCell",
                      "boxes": "(" + " ".join(grow(b, -EPS) for b in BOXES.values()) + ")"},
                     {"name": "fluid", "type": "cellSet", "action": "new", "source": "cellToCell",
                      "sets": "(solid)"},
                     {"name": "fluid", "type": "cellSet", "action": "invert"}]
    write_dict(s / "topoSetDict.cells", {"actions": cells_actions})

    face_actions = []

    def faceset(name, boxes):
        face_actions.append({"name": name, "type": "faceSet", "action": "new",
                             "source": "boxToFace", "boxes": "(" + " ".join(grow(b) for b in boxes) + ")"})

    for n, b in INTAKES.items():
        faceset(n, [b])
    for n, b in BOXES.items():
        faceset(n, [b])
        intake = {"mainEngine": "meIntake", "genset1": "gs1Intake", "genset2": "gs2Intake"}[n]
        face_actions.append({"name": n, "type": "faceSet", "action": "subtract",
                             "source": "faceToFace", "sets": f"({intake})"})
    faceset("supply", SUPPLY)
    faceset("exhaust", EXHAUST)
    write_dict(s / "topoSetDict.faces", {"actions": face_actions})

    patches = []
    for n in [*INTAKES, *BOXES, "supply", "exhaust"]:
        kind = "wall" if n in BOXES else "patch"
        patches.append({"name": n, "patchInfo": {"type": kind}, "constructFrom": "set", "set": n})
    write_dict(s / "createPatchDict", {"pointSync": False, "patches": patches})

    write_dict(s / "decomposeParDict", {"numberOfSubdomains": 6, "method": "scotch"})

    fo = {
        "outflows": {"type": "surfaceFieldValue", "libs": "(fieldFunctionObjects)",
                     "writeControl": "timeStep", "writeInterval": 50, "log": False,
                     "writeFields": False, "regionType": "patch", "name": "exhaust",
                     "operation": "weightedAverage", "weightField": "phi", "fields": "(T)"},
        "volT": {"type": "volFieldValue", "libs": "(fieldFunctionObjects)",
                 "writeControl": "timeStep", "writeInterval": 50, "log": False,
                 "writeFields": False, "regionType": "all", "operation": "volAverage",
                 "fields": "(T)"},
        "maxT": {"type": "fieldMinMax", "libs": "(fieldFunctionObjects)", "writeControl": "timeStep",
                 "writeInterval": 50, "log": False, "fields": "(T U)", "location": True},
    }
    for n in INTAKES:
        fo[f"T_{n}"] = {"type": "surfaceFieldValue", "libs": "(fieldFunctionObjects)",
                        "writeControl": "timeStep", "writeInterval": 50, "log": False,
                        "writeFields": False, "regionType": "patch", "name": n,
                        "operation": "weightedAverage", "weightField": "phi", "fields": "(T)"}
    for n in ["exhaust", "supply", *INTAKES]:
        fo[f"flow_{n}"] = {"type": "surfaceFieldValue", "libs": "(fieldFunctionObjects)",
                           "writeControl": "timeStep", "writeInterval": 50, "log": False,
                           "writeFields": False, "regionType": "patch", "name": n,
                           "operation": "sum", "fields": "(phi)"}
    write_dict(s / "controlDict", {
        "application": "buoyantSimpleFoam", "startFrom": "latestTime", "startTime": 0,
        "stopAt": "endTime", "endTime": iters, "deltaT": 1, "writeControl": "timeStep",
        "writeInterval": iters, "purgeWrite": 1, "writeFormat": "ascii", "writePrecision": 7,
        "timeFormat": "general", "runTimeModifiable": True, "functions": fo,
    })
    div = {"default": "none",
           "div(phi,U)": "bounded Gauss linearUpwind grad(U)",
           "div(phi,h)": "bounded Gauss linearUpwind grad(h)",
           "div(phi,K)": "bounded Gauss upwind",
           "div(phi,k)": "bounded Gauss upwind",
           "div(phi,epsilon)": "bounded Gauss upwind",
           "div(phi,Ekp)": "bounded Gauss upwind",
           "div(Ji,Ii_h)": "bounded Gauss linearUpwind grad(Ii_h)",
           "div(((rho*nuEff)*dev2(T(grad(U)))))": "Gauss linear"}
    write_dict(s / "fvSchemes", {
        "ddtSchemes": {"default": "steadyState"},
        "gradSchemes": {"default": "Gauss linear", "grad(U)": "cellLimited Gauss linear 1",
                        "grad(h)": "cellLimited Gauss linear 1"},
        "divSchemes": div, "laplacianSchemes": {"default": "Gauss linear corrected"},
        "interpolationSchemes": {"default": "linear"}, "snGradSchemes": {"default": "corrected"},
        "wallDist": {"method": "meshWave"},
    })
    write_dict(s / "fvSolution", {
        "solvers": {
            "p_rgh": {"solver": "GAMG", "smoother": "GaussSeidel", "tolerance": 1e-7, "relTol": 0.01},
            "\"(U|h|k|epsilon)\"": {"solver": "PBiCGStab", "preconditioner": "DILU",
                                     "tolerance": 1e-7, "relTol": 0.1},
            "\"(G|Ii)\"": {"solver": "GAMG", "smoother": "symGaussSeidel", "tolerance": 1e-5,
                           "relTol": 0.1},
        },
        "SIMPLE": {"momentumPredictor": True, "nNonOrthogonalCorrectors": 0,
                   "residualControl": {"p_rgh": 1e-5, "U": 1e-5, "h": 1e-6,
                                       "\"(k|epsilon)\"": 1e-5}},
        "relaxationFactors": {"fields": {"p_rgh": 0.5},
                              "equations": {"U": 0.5, "h": 0.5, "\"(k|epsilon)\"": 0.6,
                                            "\"(G|Ii.*)\"": 0.7}},
    })

    write_dict(c / "g", {"dimensions": "[0 1 -2 0 0 0 0]", "value": "(0 0 -9.81)"},
               cls="uniformDimensionedVectorField")
    write_dict(c / "thermophysicalProperties", {
        "thermoType": {"type": "heRhoThermo", "mixture": "pureMixture", "transport": "const",
                       "thermo": "hConst", "equationOfState": "perfectGas", "specie": "specie",
                       "energy": "sensibleEnthalpy"},
        "mixture": {"specie": {"molWeight": 28.96},
                    "thermodynamics": {"Cp": 1007, "Hf": 0},
                    "transport": {"mu": 1.86e-05, "Pr": 0.71}},
    })
    write_dict(c / "turbulenceProperties", {"simulationType": "RAS",
                                             "RAS": {"RASModel": "realizableKE", "turbulence": True,
                                                     "printCoeffs": True}})
    rad = {"radiation": radiation != "none", "radiationModel": radiation if radiation != "none" else "none",
           "solverFreq": 10}
    if radiation == "P1":
        rad["P1Coeffs"] = {"C": "C [0 0 0 0 0 0 0] 0"}
    if radiation == "fvDOM":
        rad["fvDOMCoeffs"] = {"nPhi": 3, "nTheta": 3, "tolerance": 1e-3, "maxIter": 5}
    if radiation != "none":
        rad["absorptionEmissionModel"] = "constantAbsorptionEmission"
        rad["constantAbsorptionEmissionCoeffs"] = {"absorptivity": "absorptivity [0 -1 0 0 0 0 0] 0.01",
                                                    "emissivity": "emissivity [0 -1 0 0 0 0 0] 0.01",
                                                    "E": "E [1 -1 -3 0 0 0 0] 0"}
        rad["scatterModel"] = "none"
        rad["sootModel"] = "none"
        write_dict(c / "boundaryRadiationProperties", {
            "\".*\"": {"type": "opaqueDiffusive", "wallAbsorptionEmissionModel":
                   {"type": "multiBandAbsorption", "absorptivity": "(0.9)", "emissivity": "(0.9)"}},
            "\"(supply|exhaust|.*Intake)\"": {"type": "opaqueDiffusive", "wallAbsorptionEmissionModel":
                                               {"type": "multiBandAbsorption", "absorptivity": "(1)",
                                                "emissivity": "(1)"}}})
    write_dict(c / "radiationProperties", rad)

    # Boundary conditions
    m_total = hc["m_total_kg_s"]
    src = hc["per_source"]
    smap = hc["source_map"]
    intake_flow = {"meIntake": src["main_engine"]["combustion_kg_s"],
                   "gs1Intake": src["genset_1"]["combustion_kg_s"],
                   "gs2Intake": src["genset_2"]["combustion_kg_s"]}
    heat_w = {n: 1000.0 * src[smap[n]]["heat_kw"] for n in BOXES}

    wall = "\"(walls|hotSurfaces)\""
    eng = "\"(mainEngine|genset1|genset2)\""

    U = {wall: {"type": "noSlip"}, eng: {"type": "noSlip"},
         "supply": {"type": "flowRateInletVelocity", "massFlowRate": f"constant {m_total:.6g}",
                    "rhoInlet": 1.13, "value": "uniform (0 0 0)"},
         "exhaust": {"type": "pressureInletOutletVelocity", "value": "uniform (0 0 0)"}}
    for n, m in intake_flow.items():
        U[n] = {"type": "flowRateOutletVelocity", "massFlowRate": f"constant {m:.6g}",
                "value": "uniform (0 0 0)"}
    field(z / "U", "volVectorField", "[0 1 -1 0 0 0 0]", "uniform (0 0 0)", U)

    # With radiation on, adiabatic walls must hand absorbed radiation back to the air
    # (net flux zero), otherwise radiant energy absorbed at a wall is lost.
    wall_T = ({"type": "externalWallHeatFluxTemperature", "mode": "flux", "q": "uniform 0",
               "kappaMethod": "fluidThermo", "qr": "qr", "qrRelaxation": 0.05, "relaxation": 0.3,
               "value": f"uniform {T_AMB}"}
              if radiation != "none" else {"type": "zeroGradient"})
    T = {wall: wall_T,
         "supply": {"type": "fixedValue", "value": f"uniform {T_AMB}"},
         "exhaust": {"type": "inletOutlet", "inletValue": f"uniform {T_AMB}", "value": f"uniform {T_AMB}"},
         "\".*Intake\"": {"type": "zeroGradient"}}
    for n, q in heat_w.items():
        T[n] = {"type": "externalWallHeatFluxTemperature", "mode": "power", "Q": f"constant {q:.6g}",
                "kappaMethod": "fluidThermo", "qr": "qr" if radiation != "none" else "none",
                **({"qrRelaxation": 0.05, "relaxation": 0.3} if radiation != "none" else {}),
                "value": f"uniform {T_AMB}"}
    field(z / "T", "volScalarField", "[0 0 0 1 0 0 0]", f"uniform {T_AMB}", T)

    fixed_flux = {"type": "fixedFluxPressure", "value": "uniform 1e5"}
    field(z / "p_rgh", "volScalarField", "[1 -1 -2 0 0 0 0]", "uniform 1e5",
          {wall: fixed_flux, eng: fixed_flux, "supply": fixed_flux, "\".*Intake\"": fixed_flux,
           "exhaust": {"type": "prghTotalPressure", "p0": "uniform 1e5", "value": "uniform 1e5"}})
    field(z / "p", "volScalarField", "[1 -1 -2 0 0 0 0]", "uniform 1e5",
          {"\".*\"": {"type": "calculated", "value": "uniform 1e5"}})

    k0, e0 = 0.01, 0.001
    out = {"type": "inletOutlet", "inletValue": f"uniform {k0}", "value": f"uniform {k0}"}
    field(z / "k", "volScalarField", "[0 2 -2 0 0 0 0]", f"uniform {k0}",
          {wall: {"type": "kqRWallFunction", "value": f"uniform {k0}"},
           eng: {"type": "kqRWallFunction", "value": f"uniform {k0}"},
           "supply": {"type": "turbulentIntensityKineticEnergyInlet", "intensity": 0.05,
                      "value": f"uniform {k0}"},
           "exhaust": out, "\".*Intake\"": {"type": "zeroGradient"}})
    out_e = {"type": "inletOutlet", "inletValue": f"uniform {e0}", "value": f"uniform {e0}"}
    field(z / "epsilon", "volScalarField", "[0 2 -3 0 0 0 0]", f"uniform {e0}",
          {wall: {"type": "epsilonWallFunction", "value": f"uniform {e0}"},
           eng: {"type": "epsilonWallFunction", "value": f"uniform {e0}"},
           "supply": {"type": "turbulentMixingLengthDissipationRateInlet", "mixingLength": 0.12,
                      "value": f"uniform {e0}"},
           "exhaust": out_e, "\".*Intake\"": {"type": "zeroGradient"}})
    field(z / "nut", "volScalarField", "[0 2 -1 0 0 0 0]", "uniform 0",
          {wall: {"type": "nutkWallFunction", "value": "uniform 0"},
           eng: {"type": "nutkWallFunction", "value": "uniform 0"},
           "\"(supply|exhaust|.*Intake)\"": {"type": "calculated", "value": "uniform 0"}})
    field(z / "alphat", "volScalarField", "[1 -1 -1 0 0 0 0]", "uniform 0",
          {wall: {"type": "compressible::alphatWallFunction", "Prt": 0.85, "value": "uniform 0"},
           eng: {"type": "compressible::alphatWallFunction", "Prt": 0.85, "value": "uniform 0"},
           "\"(supply|exhaust|.*Intake)\"": {"type": "calculated", "value": "uniform 0"}})
    if radiation == "P1":
        field(z / "G", "volScalarField", "[1 0 -3 0 0 0 0]", "uniform 0",
              {"\".*\"": {"type": "MarshakRadiation", "value": "uniform 0"}})
    if radiation == "fvDOM":
        field(z / "IDefault", "volScalarField", "[1 0 -3 0 0 0 0]", "uniform 0",
              {"\".*\"": {"type": "greyDiffusiveRadiation", "value": "uniform 0"}})
    if radiation != "none":
        field(z / "qr", "volScalarField", "[1 0 -3 0 0 0 0]", "uniform 0",
              {"\".*\"": {"type": "calculated", "value": "uniform 0"}})

    setup = {"room_m": ROOM, "cell_m": cell, "blocks": [nx, ny, nz], "boxes": BOXES,
             "intakes": INTAKES, "supply": SUPPLY, "exhaust": EXHAUST, "T_ambient_K": T_AMB,
             "radiation": radiation, "iterations": iters, "heat_w": heat_w,
             "intake_kg_s": intake_flow, "supply_kg_s": m_total, "hand_calc": hc}
    (case / "case_setup.json").write_text(json.dumps(setup, indent=2) + "\n")
    return setup


def main() -> None:
    ap = argparse.ArgumentParser()
    ap.add_argument("case", type=Path)
    ap.add_argument("--cell", type=float, default=0.3)
    ap.add_argument("--iters", type=int, default=2500)
    ap.add_argument("--radiation", default="none", choices=["none", "P1", "fvDOM"])
    a = ap.parse_args()
    write(a.case, a.cell, a.iters, a.radiation)
    print(f"wrote case to {a.case}")


if __name__ == "__main__":
    main()
