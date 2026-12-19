"""Generate the axisymmetric Natick-class vessel in a seawater current (buoyantSimpleFoam).

Transient (buoyantPimpleFoam): steady SIMPLE diverged in the separated wake
behind the blunt tail, so the case runs in time and reports fields averaged
over the second half of the run. A 12.2 m x 2.8 m body of revolution (cylinder with 1.0 m deep oblate domed
caps, an assumption) sits in a uniform axial seawater current. The hull
carries a uniform outward heat flux. Gravity is off: the case is axisymmetric
(5 degree wedge) and the mixed-convection check is in the report. The default
flux is the bounding case where all 240 kW leaves through the hull, the
"integrated heat exchanger" idea of US 9,801,313; the 1-D network shows the
real hull share is about 1 %, so real hull and wake rises scale down by that
share (the problem is linear in the flux at constant properties).

usage: python make_case.py <case_dir> [--current 0.5] [--q-w 240000] [--iters 3000]
"""

from __future__ import annotations

import argparse
import json
import math
import sys
from pathlib import Path

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parent / "common"))
sys.path.insert(0, str(HERE.parents[5] / "src"))

from foamio import field, write_dict  # noqa: E402

from digitalmodel.thermal.natick import SW, NatickNetwork, Vessel, h_external_axial  # noqa: E402

WEDGE_DEG = 5.0
X_IN, X_OUT, R_OUT, R_MID = -15.0, 52.0, 15.0, 4.0


def geometry(v: Vessel) -> dict:
    a, R, Lb = v.cap_length, v.radius, v.length
    pts = {
        "A0": (X_IN, 0.0), "A1": (a - R_MID, 0.0), "N": (0.0, 0.0), "T": (Lb, 0.0),
        "A2": (Lb - a + R_MID, 0.0), "A3": (X_OUT, 0.0),
        "S1": (a, R), "S2": (Lb - a, R),
        "C0": (X_IN, R_MID), "C1": (a, R_MID), "C2": (Lb - a, R_MID), "C3": (X_OUT, R_MID),
        "D0": (X_IN, R_OUT), "D1": (a, R_OUT), "D2": (Lb - a, R_OUT), "D3": (X_OUT, R_OUT),
    }
    return pts


def write(case: Path, current: float, q_w: float, iters: int, refine: int = 2) -> dict:
    v = Vessel()
    pts = geometry(v)
    names = list(pts)
    idx: dict[str, int] = {}
    verts: list[str] = []
    th = math.radians(WEDGE_DEG / 2)
    for n in names:
        x, r = pts[n]
        if r == 0.0:
            idx[n + "f"] = idx[n + "b"] = len(verts)
            verts.append(f"({x} 0 0)")
        else:
            idx[n + "f"] = len(verts)
            verts.append(f"({x} {r * math.cos(th):.9g} {-r * math.sin(th):.9g})")
            idx[n + "b"] = len(verts)
            verts.append(f"({x} {r * math.cos(th):.9g} {r * math.sin(th):.9g})")

    def P(x, r, side):
        s = -1 if side == "f" else 1
        return f"({x:.9g} {r * math.cos(th):.9g} {s * r * math.sin(th):.9g})"

    k = refine
    n_rad, n_cap, n_mid, n_up, n_dn, n_out = 40 * k, 20 * k, 60 * k, 30 * k, 80 * k, 25 * k

    def hexb(q, n1, n2, g1, g2):
        ids = [idx[p + "f"] for p in q] + [idx[p + "b"] for p in q]
        return f"hex ({' '.join(map(str, ids))}) ({n1} {n2} 1) simpleGrading ({g1} {g2} 1)"

    blocks = [
        hexb(["A0", "A1", "C1", "C0"], n_up, n_cap, 0.1, 1),
        hexb(["A1", "N", "S1", "C1"], n_rad, n_cap, 1 / 40, 1),
        hexb(["S1", "S2", "C2", "C1"], n_mid, n_rad, 1, 40),
        hexb(["T", "A2", "C2", "S2"], n_rad, n_cap, 40, 1),
        hexb(["A2", "A3", "C3", "C2"], n_dn, n_cap, 10, 1),
        hexb(["C0", "C1", "D1", "D0"], n_up, n_out, 0.1, 5),
        hexb(["C1", "C2", "D2", "D1"], n_mid, n_out, 1, 5),
        hexb(["C2", "C3", "D3", "D2"], n_dn, n_out, 10, 5),
    ]
    a, R, Lb = v.cap_length, v.radius, v.length
    edges = []
    for side in "fb":
        # the A1-C1 and C2-A2 block edges stay straight: an arc there meets the
        # C0-C1 edge tangentially and collapses the upstream corner cells
        # elliptic caps as polylines
        nose = [P(a - a * math.cos(t), R * math.sin(t), side) for t in
                [math.pi / 2 * i / 24 for i in range(1, 24)]]
        tail = [P(Lb - a + a * math.sin(t), R * math.cos(t), side) for t in
                [math.pi / 2 * i / 24 for i in range(1, 24)]]
        edges.append(f"polyLine {idx['N' + side]} {idx['S1' + side]} ({' '.join(nose)})")
        edges.append(f"polyLine {idx['S2' + side]} {idx['T' + side]} ({' '.join(tail)})")

    def face(p0, p1):
        return f"({idx[p0 + 'f']} {idx[p1 + 'f']} {idx[p1 + 'b']} {idx[p0 + 'b']})"

    def wedge_faces(side):
        out = []
        for q in (["A0", "A1", "C1", "C0"], ["A1", "N", "S1", "C1"], ["S1", "S2", "C2", "C1"],
                  ["T", "A2", "C2", "S2"], ["A2", "A3", "C3", "C2"], ["C0", "C1", "D1", "D0"],
                  ["C1", "C2", "D2", "D1"], ["C2", "C3", "D3", "D2"]):
            ids = [idx[p + side] for p in q]
            if side == "b":
                ids = ids[::-1]
            out.append("(" + " ".join(map(str, ids)) + ")")
        return " ".join(out)

    boundary = f"""(
    inlet {{ type patch; faces ({face('A0', 'C0')} {face('C0', 'D0')}); }}
    outlet {{ type patch; faces ({face('A3', 'C3')} {face('C3', 'D3')}); }}
    top {{ type patch; faces ({face('D0', 'D1')} {face('D1', 'D2')} {face('D2', 'D3')}); }}
    hull {{ type wall; faces ({face('N', 'S1')} {face('S1', 'S2')} {face('S2', 'T')}); }}
    front {{ type wedge; faces ({wedge_faces('f')}); }}
    back {{ type wedge; faces ({wedge_faces('b')}); }}
    axis {{ type empty; faces ({face('A0', 'A1')} {face('A1', 'N')} {face('T', 'A2')} {face('A2', 'A3')}); }}
)"""
    s, c, z = case / "system", case / "constant", case / "0.orig"
    write_dict(s / "blockMeshDict", {"scale": 1, "vertices": "(\n    " + "\n    ".join(verts) + "\n)",
                                     "blocks": "(\n    " + "\n    ".join(blocks) + "\n)",
                                     "edges": "(\n    " + "\n    ".join(edges) + "\n)",
                                     "boundary": boundary})
    write_dict(s / "decomposeParDict", {"numberOfSubdomains": 4, "method": "scotch"})
    probes_x = [Lb + d for d in (1.0, 5.0, 10.0, 20.0, 35.0)]
    sets = {f"wake_x{int(round(x - Lb))}m": {"type": "uniform", "axis": "y", "start": f"({x} 0.001 0)",
                                              "end": f"({x} {R_MID * 1.5} 0)", "nPoints": 300}
            for x in probes_x}
    fo = {
        "hullT": {"type": "surfaceFieldValue", "libs": "(fieldFunctionObjects)", "writeControl": "timeStep",
                  "writeInterval": 50, "log": False, "writeFields": False, "regionType": "patch",
                  "name": "hull", "operation": "areaAverage", "fields": "(T)"},
        "hullTmax": {"type": "surfaceFieldValue", "libs": "(fieldFunctionObjects)", "writeControl": "timeStep",
                     "writeInterval": 50, "log": False, "writeFields": False, "regionType": "patch",
                     "name": "hull", "operation": "max", "fields": "(T)"},
        "outletT": {"type": "surfaceFieldValue", "libs": "(fieldFunctionObjects)", "writeControl": "timeStep",
                    "writeInterval": 50, "log": False, "writeFields": False, "regionType": "patch",
                    "name": "outlet", "operation": "weightedAverage", "weightField": "phi", "fields": "(T)"},
        "wallHeatFlux": {"type": "wallHeatFlux", "libs": "(fieldFunctionObjects)", "writeControl": "writeTime",
                         "patches": "(hull)"},
        "yPlus": {"type": "yPlus", "libs": "(fieldFunctionObjects)", "writeControl": "writeTime"},
        "wake": {"type": "sets", "libs": "(sampling)", "writeControl": "writeTime", "setFormat": "csv",
                 "interpolationScheme": "cellPoint", "fields": "(T U)", "sets": sets},
        "hullProfile": {"type": "surfaces", "libs": "(sampling)", "writeControl": "writeTime",
                        "surfaceFormat": "raw", "fields": "(T wallHeatFlux)",
                        "surfaces": {"hull": {"type": "patch", "patches": "(hull)", "interpolate": False}}},
    }
    t_avg = iters / 2
    fo["average"] = {"type": "fieldAverage", "libs": "(fieldFunctionObjects)", "writeControl": "writeTime",
                     "timeStart": t_avg, "fields": "(T { mean on; prime2Mean off; base time; } "
                                                  "U { mean on; prime2Mean off; base time; })"}
    fo["wake"]["fields"] = "(T TMean U UMean)"
    fo["hullProfile"]["fields"] = "(T TMean wallHeatFlux)"
    for name in ("hullT", "hullTmax", "outletT"):
        fo[name]["writeInterval"] = 20
    write_dict(s / "controlDict", {
        "application": "buoyantPimpleFoam", "startFrom": "latestTime", "startTime": 0, "stopAt": "endTime",
        "endTime": iters, "deltaT": 0.05, "adjustTimeStep": True, "maxCo": 4, "maxDeltaT": 0.5,
        "writeControl": "adjustable", "writeInterval": iters, "purgeWrite": 1,
        "writeFormat": "ascii", "writePrecision": 8, "timeFormat": "general", "runTimeModifiable": True,
        "functions": fo})
    write_dict(s / "fvSchemes", {
        "ddtSchemes": {"default": "Euler"},
        "gradSchemes": {"default": "Gauss linear", "grad(U)": "cellLimited Gauss linear 1"},
        "divSchemes": {"default": "none", "div(phi,U)": "bounded Gauss limitedLinearV 1",
                       "div(phi,h)": "bounded Gauss limitedLinear 1", "div(phi,K)": "bounded Gauss upwind",
                       "div(phi,k)": "bounded Gauss upwind", "div(phi,omega)": "bounded Gauss upwind",
                       "div(phi,Ekp)": "bounded Gauss upwind",
                       "div(((rho*nuEff)*dev2(T(grad(U)))))": "Gauss linear"},
        "laplacianSchemes": {"default": "Gauss linear corrected"},
        "interpolationSchemes": {"default": "linear"}, "snGradSchemes": {"default": "corrected"},
        "wallDist": {"method": "meshWave"}})
    write_dict(s / "fvSolution", {
        "solvers": {"\"rho.*\"": {"solver": "diagonal"},
                    "p_rgh": {"solver": "GAMG", "smoother": "GaussSeidel", "tolerance": 1e-7, "relTol": 0.01},
                    "p_rghFinal": {"solver": "GAMG", "smoother": "GaussSeidel", "tolerance": 1e-7, "relTol": 0},
                    "\"(U|h|k|omega)\"": {"solver": "PBiCGStab", "preconditioner": "DILU", "tolerance": 1e-8,
                                           "relTol": 0.1},
                    "\"(U|h|k|omega)Final\"": {"solver": "PBiCGStab", "preconditioner": "DILU",
                                                "tolerance": 1e-8, "relTol": 0}},
        "PIMPLE": {"momentumPredictor": True, "nOuterCorrectors": 2, "nCorrectors": 2,
                   "nNonOrthogonalCorrectors": 1, "rhoMin": 900, "rhoMax": 1100},
        "relaxationFactors": {"equations": {"\".*\"": 1}}})
    write_dict(c / "g", {"dimensions": "[0 1 -2 0 0 0 0]", "value": "(0 0 0)"},
               cls="uniformDimensionedVectorField")
    write_dict(c / "thermophysicalProperties", {
        "thermoType": {"type": "heRhoThermo", "mixture": "pureMixture", "transport": "const", "thermo": "hConst",
                       "equationOfState": "rhoConst", "specie": "specie", "energy": "sensibleEnthalpy"},
        "mixture": {"specie": {"molWeight": 18.0}, "equationOfState": {"rho": SW["rho"]},
                    "thermodynamics": {"Cp": SW["cp"], "Hf": 0},
                    "transport": {"mu": SW["mu"], "Pr": SW["mu"] * SW["cp"] / SW["k"]}}})
    write_dict(c / "turbulenceProperties", {"simulationType": "RAS",
                                             "RAS": {"RASModel": "kOmegaSST", "turbulence": True,
                                                     "printCoeffs": True}})
    write_dict(c / "radiationProperties", {"radiation": "off", "radiationModel": "none"})

    t_sw = 10.0 + 273.15
    q_flux = q_w / v.area
    U = current
    intensity = 0.02
    k0 = 1.5 * (intensity * U) ** 2
    om0 = math.sqrt(k0) / (0.09**0.25 * 0.5)
    wedge = {"type": "wedge"}
    empty = {"type": "empty"}
    tw = f"uniform {t_sw}"
    common = {"front": wedge, "back": wedge, "axis": empty}
    field(z / "U", "volVectorField", "[0 1 -1 0 0 0 0]", f"uniform ({U} 0 0)", {
        "inlet": {"type": "fixedValue", "value": f"uniform ({U} 0 0)"},
        "outlet": {"type": "inletOutlet", "inletValue": "uniform (0 0 0)", "value": f"uniform ({U} 0 0)"},
        "top": {"type": "slip"}, "hull": {"type": "noSlip"}, **common})
    field(z / "T", "volScalarField", "[0 0 0 1 0 0 0]", tw, {
        "inlet": {"type": "fixedValue", "value": tw},
        "outlet": {"type": "inletOutlet", "inletValue": tw, "value": tw},
        "top": {"type": "zeroGradient"},
        "hull": {"type": "externalWallHeatFluxTemperature", "mode": "flux", "q": f"uniform {q_flux:.8g}",
                 "kappaMethod": "fluidThermo", "qr": "none", "value": tw}, **common})
    field(z / "p_rgh", "volScalarField", "[1 -1 -2 0 0 0 0]", "uniform 1e5", {
        "inlet": {"type": "fixedFluxPressure", "value": "uniform 1e5"},
        "outlet": {"type": "fixedValue", "value": "uniform 1e5"},
        "top": {"type": "fixedFluxPressure", "value": "uniform 1e5"},
        "hull": {"type": "fixedFluxPressure", "value": "uniform 1e5"}, **common})
    field(z / "p", "volScalarField", "[1 -1 -2 0 0 0 0]", "uniform 1e5", {
        "\"(inlet|outlet|top|hull)\"": {"type": "calculated", "value": "uniform 1e5"}, **common})
    free = {"type": "inletOutlet"}
    field(z / "k", "volScalarField", "[0 2 -2 0 0 0 0]", f"uniform {k0:.6g}", {
        "inlet": {"type": "fixedValue", "value": f"uniform {k0:.6g}"},
        "\"(outlet|top)\"": {**free, "inletValue": f"uniform {k0:.6g}", "value": f"uniform {k0:.6g}"},
        "hull": {"type": "kqRWallFunction", "value": f"uniform {k0:.6g}"}, **common})
    field(z / "omega", "volScalarField", "[0 0 -1 0 0 0 0]", f"uniform {om0:.6g}", {
        "inlet": {"type": "fixedValue", "value": f"uniform {om0:.6g}"},
        "\"(outlet|top)\"": {**free, "inletValue": f"uniform {om0:.6g}", "value": f"uniform {om0:.6g}"},
        "hull": {"type": "omegaWallFunction", "value": f"uniform {om0:.6g}"}, **common})
    field(z / "nut", "volScalarField", "[0 2 -1 0 0 0 0]", "uniform 0", {
        "\"(inlet|outlet|top)\"": {"type": "calculated", "value": "uniform 0"},
        "hull": {"type": "nutkWallFunction", "value": "uniform 0"}, **common})
    field(z / "alphat", "volScalarField", "[1 -1 -1 0 0 0 0]", "uniform 0", {
        "\"(inlet|outlet|top)\"": {"type": "calculated", "value": "uniform 0"},
        "hull": {"type": "compressible::alphatJayatillekeWallFunction", "Prt": 0.85, "value": "uniform 0"},
        **common})

    net = NatickNetwork(current_m_s=current).solve()
    setup = {"vessel": {"length": v.length, "diameter": v.diameter, "cap_length": v.cap_length,
                        "area_m2": v.area}, "current_m_s": current, "q_hull_w": q_w, "q_flux_w_m2": q_flux,
             "wedge_deg": WEDGE_DEG, "domain": {"x_in": X_IN, "x_out": X_OUT, "r_out": R_OUT},
             "refine": refine, "iterations": iters,
             "hand_calc": {"h_external_mean": h_external_axial(current, v.length),
                           "hull_rise_mean_k": q_flux / h_external_axial(current, v.length),
                           "network": net}}
    (case / "case_setup.json").write_text(json.dumps(setup, indent=2) + "\n")
    return setup


def main() -> None:
    ap = argparse.ArgumentParser()
    ap.add_argument("case", type=Path)
    ap.add_argument("--current", type=float, default=0.5)
    ap.add_argument("--q-w", type=float, default=240e3)
    ap.add_argument("--iters", type=int, default=400, help="end time in seconds (transient)")
    ap.add_argument("--refine", type=int, default=2)
    a = ap.parse_args()
    s = write(a.case, a.current, a.q_w, a.iters, a.refine)
    print(json.dumps(s["hand_calc"]["hull_rise_mean_k"]))


if __name__ == "__main__":
    main()
