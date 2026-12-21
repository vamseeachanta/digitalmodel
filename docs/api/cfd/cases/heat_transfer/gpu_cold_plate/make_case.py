"""Generate the GPU cold plate conjugate heat transfer case (chtMultiRegionSimpleFoam).

Half model (symmetry at y = 0) of one bare-die GPU package under a copper
straight-fin cold plate with water coolant:

* die: 26 mm x 31 mm x 0.75 mm silicon (806 mm2, close to the 814 mm2 GH100
  die), heat into its bottom (active) face; package substrate side adiabatic;
* TIM: 0.10 mm, k = 5 W/(m K);
* copper base 2.0 mm over a 50 mm x 40 mm plate;
* 40 straight channels 0.6 mm wide x 3.0 mm tall at 1.0 mm pitch (0.4 mm
  fins), flow along x over the full 50 mm, lid adiabatic;
* water 30 C inlet, 1.5 L/min for the full plate (0.75 L/min in the half model).

The fin pitch is coarser than production skived plates (about 0.1 to 0.3 mm
fins) so that the mesh stays near 0.3 million cells; the hand calculation uses
the same geometry, so the comparison is like for like.

usage: python make_case.py <case_dir> [--power 700] [--flow-lpm 1.5] [--iters 4000]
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

from digitalmodel.thermal.cold_plate import ColdPlate  # noqa: E402

MM = 1e-3


def y_segments(cp: ColdPlate):
    """(y0, y1, kind, ncells) across the half plate, fins centred on integer pitches."""
    p, w, f = cp.pitch, cp.channel_w, cp.fin_t
    segs = [(0.0, f / 2, "fin", 1)]
    for k in range(cp.n_channels // 2):
        y0 = k * p + f / 2
        segs.append((y0, y0 + w, "chan", 4))
        segs.append((y0 + w, y0 + w + f if k < cp.n_channels // 2 - 1 else y0 + w + f / 2, "fin",
                     2 if k < cp.n_channels // 2 - 1 else 1))
    return segs


def z_levels(cp: ColdPlate):
    return [("die", cp.die_t, 3), ("tim", cp.tim_t, 2), ("base", cp.base_t, 6), ("fin", cp.fin_h, 12)]


def grading(segs_len_n):
    total = sum(s[0] for s in segs_len_n)
    parts = " ".join(f"({s[0] / total:.10g} {s[1]} 1)" for s in segs_len_n)
    return f"({parts})"


def write(case: Path, cp: ColdPlate, iters: int) -> dict:
    s, c, z0 = case / "system", case / "constant", case / "0.orig"
    ys = y_segments(cp)
    W = ys[-1][1]
    L = cp.plate_l
    zl = z_levels(cp)
    H = sum(t for _, t, _ in zl)
    nx = round(L / (0.5 * MM))
    ny = sum(n for *_, n in ys)
    nz = sum(n for *_, n in zl)
    ygrad = grading([(y1 - y0, n) for y0, y1, _, n in ys])
    zgrad = grading([(t, n) for _, t, n in zl])
    write_dict(s / "blockMeshDict", {
        "scale": 1,
        "vertices": f"((0 0 0) ({L} 0 0) ({L} {W} 0) (0 {W} 0) (0 0 {H}) ({L} 0 {H}) ({L} {W} {H}) (0 {W} {H}))",
        "blocks": f"(hex (0 1 2 3 4 5 6 7) ({nx} {ny} {nz}) simpleGrading (1 {ygrad} {zgrad}))",
        "boundary": """(
    front { type patch; faces ((0 4 7 3)); }
    back { type patch; faces ((1 2 6 5)); }
    sym { type symmetryPlane; faces ((0 1 5 4)); }
    side { type wall; faces ((3 7 6 2)); }
    bottom { type wall; faces ((0 3 2 1)); }
    lid { type wall; faces ((4 5 6 7)); }
    adiabatic { type wall; faces (); }
)""",
    })
    e = 1e-7
    z_die, z_tim, z_base = cp.die_t, cp.die_t + cp.tim_t, cp.die_t + cp.tim_t + cp.base_t
    dx0, dx1 = (L - cp.die_l) / 2, (L + cp.die_l) / 2
    dy1 = cp.die_w / 2

    def box(x0, y0, zz0, x1, y1, zz1):
        return f"({x0 - e} {y0 - e} {zz0 - e}) ({x1 + e} {y1 + e} {zz1 + e})"

    write_dict(s / "topoSetDict.void", {"actions": [
        {"name": "low", "type": "cellSet", "action": "new", "source": "boxToCell",
         "box": box(0, 0, 0, L, W, z_tim)},
        {"name": "low", "type": "cellSet", "action": "subtract", "source": "boxToCell",
         "box": box(dx0, 0, 0, dx1, dy1, z_tim)},
        {"name": "keep", "type": "cellSet", "action": "new", "source": "cellToCell", "sets": "(low)"},
        {"name": "keep", "type": "cellSet", "action": "invert"}]})
    chans = " ".join(box(0, y0, z_base, L, y1, H) for y0, y1, kind, _ in ys if kind == "chan")
    write_dict(s / "topoSetDict.zones", {"actions": [
        {"name": "die", "type": "cellSet", "action": "new", "source": "boxToCell", "box": box(0, 0, 0, L, W, z_die)},
        {"name": "tim", "type": "cellSet", "action": "new", "source": "boxToCell",
         "box": box(0, 0, z_die, L, W, z_tim)},
        {"name": "water", "type": "cellSet", "action": "new", "source": "boxToCell", "boxes": f"({chans})"},
        {"name": "copper", "type": "cellSet", "action": "new", "source": "boxToCell",
         "box": box(0, 0, z_tim, L, W, H)},
        {"name": "copper", "type": "cellSet", "action": "subtract", "source": "cellToCell", "sets": "(water)"},
        *[{"name": n, "type": "cellZoneSet", "action": "new", "source": "setToCellZone", "set": n}
          for n in ("die", "tim", "copper", "water")]]})
    write_dict(c / "regionProperties", {"regions": "(fluid (water) solid (die tim copper))"})
    for r in ("", "water", "die", "tim", "copper"):
        write_dict(s / r / "decomposeParDict", {"numberOfSubdomains": 6, "method": "scotch"})

    ap_w = cp.n_channels / 2 * cp.channel_w * cp.fin_h
    fo = {
        "pIn": {"type": "surfaceFieldValue", "libs": "(fieldFunctionObjects)", "region": "water",
                "writeControl": "timeStep", "writeInterval": 50, "log": False, "writeFields": False,
                "regionType": "patch", "name": "front", "operation": "areaAverage", "fields": "(p T)"},
        "pOut": {"type": "surfaceFieldValue", "libs": "(fieldFunctionObjects)", "region": "water",
                 "writeControl": "timeStep", "writeInterval": 50, "log": False, "writeFields": False,
                 "regionType": "patch", "name": "back", "operation": "areaAverage", "fields": "(p)"},
        "tOut": {"type": "surfaceFieldValue", "libs": "(fieldFunctionObjects)", "region": "water",
                 "writeControl": "timeStep", "writeInterval": 50, "log": False, "writeFields": False,
                 "regionType": "patch", "name": "back", "operation": "weightedAverage", "weightField": "phi",
                 "fields": "(T)"},
        "dieMax": {"type": "fieldMinMax", "libs": "(fieldFunctionObjects)", "region": "die",
                   "writeControl": "timeStep", "writeInterval": 50, "log": False, "fields": "(T)",
                   "location": True},
        "dieBottom": {"type": "surfaceFieldValue", "libs": "(fieldFunctionObjects)", "region": "die",
                      "writeControl": "timeStep", "writeInterval": 50, "log": False, "writeFields": False,
                      "regionType": "patch", "name": "bottom", "operation": "areaAverage", "fields": "(T)"},
        "dieTop": {"type": "surfaceFieldValue", "libs": "(fieldFunctionObjects)", "region": "die",
                   "writeControl": "timeStep", "writeInterval": 50, "log": False, "writeFields": False,
                   "regionType": "patch", "name": "die_to_tim", "operation": "areaAverage", "fields": "(T)"},
    }
    write_dict(s / "controlDict", {
        "application": "chtMultiRegionSimpleFoam", "startFrom": "latestTime", "startTime": 0, "stopAt": "endTime",
        "endTime": iters, "deltaT": 1, "writeControl": "timeStep", "writeInterval": iters, "purgeWrite": 1,
        "writeFormat": "ascii", "writePrecision": 8, "timeFormat": "general", "runTimeModifiable": True,
        "functions": fo})
    # top-level dictionaries are read by the mesh utilities only
    write_dict(s / "fvSchemes", {
        "ddtSchemes": {"default": "steadyState"}, "gradSchemes": {"default": "Gauss linear"},
        "divSchemes": {"default": "none"}, "laplacianSchemes": {"default": "Gauss linear corrected"},
        "interpolationSchemes": {"default": "linear"}, "snGradSchemes": {"default": "corrected"}})
    write_dict(s / "fvSolution", {"solvers": {}, "SIMPLE": {}})

    # fluid region
    write_dict(s / "water" / "fvSchemes", {
        "ddtSchemes": {"default": "steadyState"}, "gradSchemes": {"default": "Gauss linear"},
        "divSchemes": {"default": "none", "div(phi,U)": "bounded Gauss linearUpwind grad(U)",
                       "div(phi,h)": "bounded Gauss linearUpwind grad(h)", "div(phi,K)": "bounded Gauss upwind",
                       "div(phi,Ekp)": "bounded Gauss upwind",
                       "div(((rho*nuEff)*dev2(T(grad(U)))))": "Gauss linear"},
        "laplacianSchemes": {"default": "Gauss linear corrected"},
        "interpolationSchemes": {"default": "linear"}, "snGradSchemes": {"default": "corrected"}})
    write_dict(s / "water" / "fvSolution", {
        "solvers": {"p_rgh": {"solver": "GAMG", "smoother": "GaussSeidel", "tolerance": 1e-8, "relTol": 0.01},
                    "\"(U|h)\"": {"solver": "PBiCGStab", "preconditioner": "DILU", "tolerance": 1e-8,
                                  "relTol": 0.1}},
        "SIMPLE": {"momentumPredictor": True, "nNonOrthogonalCorrectors": 0, "rhoMin": 900, "rhoMax": 1100},
        "relaxationFactors": {"fields": {"rho": 1, "p_rgh": 0.5}, "equations": {"U": 0.6, "h": 0.8}}})
    for r in ("die", "tim", "copper"):
        write_dict(s / r / "fvSchemes", {
            "ddtSchemes": {"default": "steadyState"}, "gradSchemes": {"default": "Gauss linear"},
            "divSchemes": {"default": "none"},
            "laplacianSchemes": {"default": "none", "laplacian(alpha,h)": "Gauss linear corrected"},
            "interpolationSchemes": {"default": "linear"}, "snGradSchemes": {"default": "corrected"}})
        write_dict(s / r / "fvSolution", {
            "solvers": {"h": {"solver": "PCG", "preconditioner": "DIC", "tolerance": 1e-9, "relTol": 0.01}},
            "SIMPLE": {"nNonOrthogonalCorrectors": 0}, "relaxationFactors": {"equations": {"h": 1}}})

    for gdir in (c, c / "water"):
        write_dict(gdir / "g", {"dimensions": "[0 1 -2 0 0 0 0]", "value": "(0 0 -9.81)"},
                   cls="uniformDimensionedVectorField")
    wp = cp.water
    write_dict(c / "water" / "thermophysicalProperties", {
        "thermoType": {"type": "heRhoThermo", "mixture": "pureMixture", "transport": "const", "thermo": "hConst",
                       "equationOfState": "rhoConst", "specie": "specie", "energy": "sensibleEnthalpy"},
        "mixture": {"specie": {"molWeight": 18}, "equationOfState": {"rho": wp["rho"]},
                    "thermodynamics": {"Cp": wp["cp"], "Hf": 0},
                    "transport": {"mu": wp["mu"], "Pr": wp["mu"] * wp["cp"] / wp["k"]}}})
    write_dict(c / "water" / "turbulenceProperties", {"simulationType": "laminar"})
    for r in ("water", "die", "tim", "copper"):
        write_dict(c / r / "radiationProperties", {"radiation": "off", "radiationModel": "none"})
    for r, (k, rho, cpp) in {"die": (cp.k_si, 2330, 705), "tim": (cp.k_tim, 2500, 1000),
                             "copper": (cp.k_cu, 8933, 385)}.items():
        write_dict(c / r / "thermophysicalProperties", {
            "thermoType": {"type": "heSolidThermo", "mixture": "pureMixture", "transport": "constIso",
                           "thermo": "hConst", "equationOfState": "rhoConst", "specie": "specie",
                           "energy": "sensibleEnthalpy"},
            "mixture": {"specie": {"molWeight": 50}, "transport": {"kappa": k},
                        "thermodynamics": {"Hf": 0, "Cp": cpp}, "equationOfState": {"rho": rho}}})

    tin = cp.t_in_c + 273.15
    q_half = cp.power_w / 2
    m_half = cp.m_dot / 2
    v_in = m_half / wp["rho"] / ap_w
    sym = {"type": "symmetryPlane"}
    tw = f"uniform {tin}"
    # water
    zw = z0 / "water"
    field(zw / "U", "volVectorField", "[0 1 -1 0 0 0 0]", "uniform (0 0 0)",
          {"front": {"type": "fixedValue", "value": f"uniform ({v_in:.8g} 0 0)"},
           "back": {"type": "inletOutlet", "inletValue": "uniform (0 0 0)", "value": "uniform (0 0 0)"},
           "sym": sym, "\"(lid|side|adiabatic|water_to_.*)\"": {"type": "noSlip"}})
    field(zw / "T", "volScalarField", "[0 0 0 1 0 0 0]", tw,
          {"front": {"type": "fixedValue", "value": tw},
           "back": {"type": "inletOutlet", "inletValue": tw, "value": tw}, "sym": sym,
           "\"(lid|side|adiabatic)\"": {"type": "zeroGradient"},
           "\"water_to_.*\"": {"type": "compressible::turbulentTemperatureCoupledBaffleMixed", "Tnbr": "T",
                               "kappaMethod": "fluidThermo", "value": tw}})
    field(zw / "p_rgh", "volScalarField", "[1 -1 -2 0 0 0 0]", "uniform 1e5",
          {"back": {"type": "fixedValue", "value": "uniform 1e5"}, "sym": sym,
           "\"(front|lid|side|adiabatic|water_to_.*)\"": {"type": "fixedFluxPressure", "value": "uniform 1e5"}})
    field(zw / "p", "volScalarField", "[1 -1 -2 0 0 0 0]", "uniform 1e5",
          {"sym": sym, "\"(front|back|lid|side|adiabatic|water_to_.*)\"": {"type": "calculated",
                                                                             "value": "uniform 1e5"}})
    for r in ("die", "tim", "copper"):
        bf = {"sym": sym, "\"(front|back|side|lid|adiabatic|bottom)\"": {"type": "zeroGradient"},
              f"\"{r}_to_.*\"": {"type": "compressible::turbulentTemperatureCoupledBaffleMixed", "Tnbr": "T",
                                 "kappaMethod": "solidThermo", "value": tw}}
        if r == "die":
            bf["bottom"] = {"type": "externalWallHeatFluxTemperature", "mode": "power",
                            "Q": f"constant {q_half:.8g}", "kappaMethod": "solidThermo", "qr": "none",
                            "value": tw}
        field(z0 / r / "T", "volScalarField", "[0 0 0 1 0 0 0]", tw, bf)
        field(z0 / r / "p", "volScalarField", "[1 -1 -2 0 0 0 0]", "uniform 1e5",
              {"sym": sym, "\".*\"": {"type": "calculated", "value": "uniform 1e5"}})

    setup = {"hand_calc": cp.as_dict(), "half_model": True, "cells_block": [nx, ny, nz],
             "inlet_velocity_m_s": v_in, "iterations": iters}
    (case / "case_setup.json").write_text(json.dumps(setup, indent=2) + "\n")
    return setup


def main() -> None:
    ap = argparse.ArgumentParser()
    ap.add_argument("case", type=Path)
    ap.add_argument("--power", type=float, default=700.0)
    ap.add_argument("--flow-lpm", type=float, default=1.5)
    ap.add_argument("--iters", type=int, default=4000)
    a = ap.parse_args()
    cp = ColdPlate(power_w=a.power, flow_lpm=a.flow_lpm)
    setup = write(a.case, cp, a.iters)
    print(json.dumps(setup["hand_calc"]["summary"], indent=1))


if __name__ == "__main__":
    main()
