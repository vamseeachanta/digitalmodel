"""HT-03: copper micro-channel heat sink, one half unit cell (Qu and Mudawar 2002).

Water, copper and the polycarbonate cover are solved together with
chtMultiRegionSimpleFoam. Dimensions are Table 1 of the paper; the three 1.6 mm
slots that split the copper block are adiabatic voids, and the heater power
enters through the copper left between them, as in the paper's Eqs. 13 and 14.
Water viscosity and conductivity vary with temperature; density and specific
heat are constant.

The domain runs from the middle of the rib (y = 0) to the middle of the channel.
"""

from __future__ import annotations

import argparse
import json
import operator
import sys
from pathlib import Path

import numpy as np

sys.path.insert(0, str(Path(__file__).resolve().parents[5] / "src"))
from digitalmodel.common.validate import in_range, positive  # noqa: E402

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "common"))
import ofcase as of  # noqa: E402

REGIONS = ["water", "copper", "cover"]
GRIDS = {"coarse": 1.0, "medium": 2**0.5, "fine": 2.0}
W_RIB, W_CH, L = 118e-6, 231e-6 / 2, 44.764e-3
H_BASE, H_CH, H_COVER, H_TH = 5.637e-3, 0.713e-3, 12.7e-3, 3.175e-3
N_CH = 21
SLOT, SLOT_X = 1.6e-3, [5e-3 + 11.588e-3 * (i + 0.5) for i in range(3)]
X_TH = [5e-3 + 11.588e-3 * i for i in range(4)]
AREA_TOP = 1.0e-2 * 4.48e-2                      # planform that defines q_eff
RHO, CP, K_CU, K_PC = 997.0, 4180.0, 401.0, 0.2
D_H = 4 * (2 * W_CH * H_CH) / (2 * (2 * W_CH + H_CH))
# Inlet temperature (deg C): difference between the thermocouple readings (Fig. 7a) and rises (Fig. 6a)
FLOWS = {226: 17.0, 890: 16.4, 1454: 14.6}
Q_EFF = 100e4
PITCH = 2 * (W_RIB + W_CH)
_DEFAULT_INLET = object()


def set_channel_width(width):
    """Set a finite channel width in metres strictly between zero and the pitch."""
    global W_CH, W_RIB, D_H
    width = in_range("width", width, 0, PITCH, low_inclusive=False, high_inclusive=False)
    W_CH, W_RIB = width / 2, PITCH / 2 - width / 2
    D_H = 4 * (2 * W_CH * H_CH) / (2 * (2 * W_CH + H_CH))


def mu(t):
    """Water viscosity, Pa s (Vogel form; within 1 % of IAPWS from 15 to 90 deg C)."""
    return 2.414e-5 * 10 ** (247.8 / (t - 140.0))


def k_w(t):
    """Water conductivity, W/m/K (Ramires et al. 1995)."""
    return 0.6065 * (-1.48445 + 4.12292 * t / 298.15 - 1.63866 * (t / 298.15) ** 2)


def poly(fn, deg, lo=283.0, hi=375.0):
    t = np.linspace(lo, hi, 200)
    c = np.polynomial.Polynomial.fit(t, fn(t), deg).convert().coef
    err = np.max(np.abs(np.polynomial.polynomial.polyval(t, c) / fn(t) - 1))
    return tuple(float(x) for x in c) + (0.0,) * (8 - len(c)), err


def lattice(s):
    def n(v):
        return max(2, round(v * s))

    xp, cx = [0.0], []
    for c in SLOT_X:
        xp += [c - SLOT / 2, c + SLOT / 2]
    xp.append(L)
    cx = [(n(62), 12)] + [(n(6), 1), (n(32), 1)] * 3
    yp, cy = [0.0, W_RIB, W_RIB + W_CH], [(n(6), 1), (n(12), 4)]
    zp = [0.0, H_TH, H_BASE, H_BASE + H_CH, H_BASE + H_CH + H_COVER]
    cz = [(n(9), 1), (n(10), 0.25), (n(40), of.two_sided(4)), (n(14), 25)]

    def zone(i, j, k):
        if k == 3:
            return "cover"
        if k == 2 and j == 1:
            return "water"
        return None if (k == 0 and i % 2 == 1) else "copper"

    def patch(i, j, k, side):
        if zone(i, j, k) == "water" and side in ("-x", "+x"):
            return "inlet" if side == "-x" else "outlet"
        if side in ("-y", "+y"):
            return "symRib" if side == "-y" else "symChannel"
        if side == "-z" and k == 0:
            return "heater"
        return "coverTop" if side == "+z" else "adiabatic"

    return of.Lattice((xp, yp, zp), (cx, cy, cz), zone, patch,
                      {"symRib": "symmetryPlane", "symChannel": "symmetryPlane", "adiabatic": "wall",
                       "heater": "wall", "coverTop": "wall"})


def solid(kappa, rho, cp):
    return {"thermoType": dict(type="heSolidThermo", mixture="pureMixture", transport="constIso", thermo="hConst",
                               equationOfState="rhoConst", specie="specie", energy="sensibleEnthalpy"),
            "mixture": {"specie": {"molWeight": 60}, "transport": {"kappa": kappa},
                        "thermodynamics": {"Hf": 0, "Cp": cp}, "equationOfState": {"rho": rho}}}


def write(case, re, grid, end=600, np_=5, unheated=False, t_in_c=_DEFAULT_INLET, const_props=False):
    """Write a case for a listed Re and grid, positive integer steps and ranks, and boolean switches.

    The default inlet follows FLOWS. An override in °C must lie in the property fit (283–375 K).
    """
    case = Path(case)
    for name, count in (("Re", re), ("end", end), ("np", np_)):
        positive(name, count)
    re, end, np_ = map(operator.index, (re, end, np_))
    if re not in FLOWS or grid not in GRIDS:
        raise ValueError("unknown HT-03 flow or grid")
    if not isinstance(unheated, bool) or not isinstance(const_props, bool):
        raise TypeError("unheated and const_props must be boolean switches")
    if t_in_c is _DEFAULT_INLET:
        t_in_c = FLOWS[re]
    t_in_c = in_range("t_in_c", t_in_c, 283 - 273.15, 375 - 273.15)
    t_in = t_in_c + 273.15
    u_in = re * mu(t_in) / (RHO * D_H)
    power = 0.0 if unheated else Q_EFF * AREA_TOP
    area_bot = (2 * (W_RIB + W_CH)) * (L - 3 * SLOT)
    q_bot = power / (N_CH * area_bot)
    lat = lattice(GRIDS[grid])
    lat.write(case / "system/blockMeshDict")
    c = case / "constant"
    of.write(c / "regionProperties", {"regions": "(fluid (water) solid (copper cover))"})
    mu_c, mu_err = poly(mu, 6)
    k_c, k_err = poly(k_w, 2)
    if const_props:
        mu_c, k_c = (float(mu(t_in)),) + (0.0,) * 7, (float(k_w(t_in)),) + (0.0,) * 7
    of.write(c / "water/thermophysicalProperties", {
        "thermoType": dict(type="heRhoThermo", mixture="pureMixture", transport="polynomial", thermo="hPolynomial",
                           equationOfState="icoPolynomial", specie="specie", energy="sensibleEnthalpy"),
        "mixture": {"specie": {"molWeight": 18.0},
                    "equationOfState": {"rhoCoeffs<8>": (RHO, 0, 0, 0, 0, 0, 0, 0)},
                    "thermodynamics": {"Hf": 0, "Sf": 0, "CpCoeffs<8>": (CP, 0, 0, 0, 0, 0, 0, 0)},
                    "transport": {"muCoeffs<8>": mu_c, "kappaCoeffs<8>": k_c}}})
    of.write(c / "copper/thermophysicalProperties", solid(K_CU, 8940, 385))
    of.write(c / "cover/thermophysicalProperties", solid(K_PC, 1200, 1250))
    of.g_file(c / "g", "(0 0 0)")
    for r in REGIONS:
        of.g_file(c / r / "g", "(0 0 0)")
        of.write(c / r / "radiationProperties", {"radiation": "off", "radiationModel": "none"})
    of.write(c / "water/turbulenceProperties", {"simulationType": "laminar"})

    z = case / "0"
    ti = f"uniform {t_in}"
    sym = {"type": "symmetryPlane"}
    of.field(z / "water/U", "[0 1 -1 0 0 0 0]", f"uniform ({u_in:.10g} 0 0)", {
        "inlet": {"type": "fixedValue", "value": "$internalField"}, "outlet": {"type": "zeroGradient"},
        "water_to_.*": {"type": "noSlip"}, "sym.*": sym}, "volVectorField")
    of.field(z / "water/T", "[0 0 0 1 0 0 0]", ti, {
        "inlet": {"type": "fixedValue", "value": ti}, "outlet": {"type": "zeroGradient"},
        "water_to_.*": of.coupled("fluidThermo", t_in), "sym.*": sym})
    of.field(z / "water/p_rgh", "[1 -1 -2 0 0 0 0]", "uniform 0", {
        "outlet": {"type": "fixedValue", "value": "uniform 0"}, "inlet": {"type": "zeroGradient"},
        "water_to_.*": {"type": "zeroGradient"}, "sym.*": sym})
    cal = {"type": "calculated", "value": "uniform 0"}
    for r in REGIONS:
        of.field(z / r / "p", "[1 -1 -2 0 0 0 0]", "uniform 0", {".*": cal, "sym.*": sym})
    of.field(z / "copper/T", "[0 0 0 1 0 0 0]", f"uniform {t_in + (0 if unheated else 15)}", {
        "copper_to_.*": of.coupled("solidThermo", t_in + 15), "adiabatic": {"type": "zeroGradient"}, "sym.*": sym,
        "heater": {"type": "externalWallHeatFluxTemperature", "mode": "flux", "q": f"uniform {q_bot:.10g}",
                   "kappaMethod": "solidThermo", "value": f"uniform {t_in + (0 if unheated else 15)}"}})
    of.field(z / "cover/T", "[0 0 0 1 0 0 0]", f"uniform {t_in + 5}", {
        "cover_to_.*": of.coupled("solidThermo", t_in + 5), "adiabatic": {"type": "zeroGradient"}, "sym.*": sym,
        "coverTop": {"type": "externalWallHeatFluxTemperature", "mode": "coefficient", "h": "uniform 10",
                     "Ta": f"constant {t_in if unheated else 298.15}", "kappaMethod": "solidThermo", "value": f"uniform {t_in + 5}"}})

    s = case / "system"
    sch = {"ddtSchemes": {"default": "steadyState"}, "gradSchemes": {"default": "Gauss linear"},
           "divSchemes": {"default": "none", "div(phi,U)": "bounded Gauss linearUpwind grad(U)",
                          "div(phi,h)": "bounded Gauss limitedLinear 1", "div(phi,K)": "bounded Gauss linear",
                          "div(((rho*nuEff)*dev2(T(grad(U)))))": "Gauss linear"},
           "laplacianSchemes": {"default": "Gauss linear orthogonal"}, "interpolationSchemes": {"default": "linear"},
           "snGradSchemes": {"default": "orthogonal"}}
    for r in [None, *REGIONS]:
        of.write(s / (r or "") / "fvSchemes", sch)
    of.write(s / "fvSolution", {"SIMPLE": {}})
    # stretched cells: GAMG as a preconditioner needs a quarter of the sweeps of GAMG alone
    pcg = {"solver": "PCG", "preconditioner": {"preconditioner": "GAMG", "smoother": "DICGaussSeidel",
                                               "tolerance": 1e-12, "relTol": 0.1, "nVcycles": 1}}
    of.write(s / "water/fvSolution", {
        "solvers": {"rho": {"solver": "PCG", "preconditioner": "DIC", "tolerance": 1e-9, "relTol": 0},
                    "p_rgh": {**pcg, "tolerance": 1e-10, "relTol": 0.02},
                    "U": {"solver": "PBiCGStab", "preconditioner": "DILU", "tolerance": 1e-12, "relTol": 0.05},
                    "h": {"solver": "PBiCGStab", "preconditioner": "DILU", "tolerance": 1e-13, "relTol": 0.01}},
        "SIMPLE": {"momentumPredictor": True, "nNonOrthogonalCorrectors": 0},
        "relaxationFactors": {"fields": {"p_rgh": 0.3, "rho": 1}, "equations": {"U": 0.7, "h": 0.98}}})
    for r in ("copper", "cover"):
        of.write(s / r / "fvSolution", {
            "solvers": {"h": {**pcg, "tolerance": 1e-13, "relTol": 0.001}},
            "SIMPLE": {"nNonOrthogonalCorrectors": 0}, "relaxationFactors": {"equations": {"h": 1}}})
    every = {"executeControl": "timeStep", "executeInterval": 10, "writeControl": "timeStep", "writeInterval": 10}
    fn = {f"q_{r}": {"type": "wallHeatFlux", "libs": "(fieldFunctionObjects)", "region": r,
                      "writeFields": False, **every} for r in REGIONS}
    for name, patch, op, fld, extra in (
            ("pIn", "inlet", "areaAverage", "p_rgh", {}), ("pOut", "outlet", "areaAverage", "p_rgh", {}),
            ("tOut", "outlet", "weightedAverage", "T", {"weightField": "phi"}),
            ("mIn", "inlet", "sum", "phi", {}), ("uTOut", "outlet", "areaAverage", "T", {})):
        fn[name] = {"type": "surfaceFieldValue", "libs": "(fieldFunctionObjects)", "region": "water",
                    "regionType": "patch", "name": patch, "operation": op, "fields": f"({fld})",
                    "writeFields": False, **extra, **every}
    # heat conducted out through the fixed-temperature inlet face
    fn["gradT"] = {"type": "grad", "libs": "(fieldFunctionObjects)", "region": "water", "field": "T",
                   "executeControl": "timeStep", "executeInterval": 10, "writeControl": "none"}
    fn["gIn"] = {"type": "surfaceFieldValue", "libs": "(fieldFunctionObjects)", "region": "water",
                 "regionType": "patch", "name": "inlet", "operation": "areaNormalIntegrate",
                 "fields": '("grad(T)")', "writeFields": False, **every}
    pts = " ".join(f"({x:.8g} 1e-8 {H_TH})" for x in X_TH)
    fn["thermocouples"] = {"type": "probes", "libs": "(sampling)", "region": "copper", "fields": "(T)",
                           "interpolationScheme": "cellPoint", "probeLocations": f"({pts})", **every}
    fn["residuals"] = {"type": "solverInfo", "libs": "(utilityFunctionObjects)", "region": "water",
                       "fields": "(U p_rgh h)", **every}
    line = {"type": "sets", "libs": "(sampling)", "writeControl": "onEnd", "interpolationScheme": "cellPoint",
            "setFormat": "raw"}
    fn["lineCopper"] = {**line, "region": "copper", "fields": "(T)", "sets": {"tcPlane": {
        "type": "uniform", "axis": "x", "start": f"(1e-5 1e-8 {H_TH + 1e-7})", "end": f"({L - 1e-5} 1e-8 {H_TH + 1e-7})",
        "nPoints": 400}}}
    yc = W_RIB + W_CH - 1e-8
    fn["lineWater"] = {**line, "region": "water", "fields": "(T p_rgh U)", "sets": {"centre": {
        "type": "uniform", "axis": "x", "start": f"(1e-6 {yc} {H_BASE + H_CH / 2})",
        "end": f"({L - 1e-6} {yc} {H_BASE + H_CH / 2})", "nPoints": 400}}}
    fn["walls"] = {"type": "surfaces", "libs": "(sampling)", "region": "water", "writeControl": "onEnd",
                   "interpolationScheme": "cell", "surfaceFormat": "raw", "fields": "(T wallHeatFlux)",
                   "surfaces": {"copperWall": {"type": "patch", "patches": "(water_to_copper)", "interpolate": False}}}
    of.write(s / "controlDict", {
        "application": "chtMultiRegionSimpleFoam", "startFrom": "latestTime", "stopAt": "endTime", "endTime": end,
        "deltaT": 1, "writeControl": "timeStep", "writeInterval": end, "purgeWrite": 1, "writeFormat": "binary",
        "writePrecision": 10, "timePrecision": 8, "runTimeModifiable": True, "functions": fn})
    of.decompose_dicts(case, REGIONS, np_, {None: (np_, 1, 1)})
    setup = dict(case="HT-03", Re=re, grid=grid, refinement=GRIDS[grid], T_in_C=t_in_c, u_in=u_in, d_h=D_H,
                 channel_width_um=2 * W_CH * 1e6, constant_properties=const_props,
                 flow_ml_min=u_in * N_CH * 2 * W_CH * H_CH * 6e7, power_W=power, q_heater_W_m2=q_bot,
                 heat_half_cell_W=q_bot * area_bot / 2, cells=lat.counts(),
                 fit_error_pct=dict(viscosity=100 * mu_err, conductivity=100 * k_err))
    (case / "case_setup.json").write_text(json.dumps(setup, indent=2, default=float) + "\n", encoding="utf-8")
    return setup


def main():
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("case", type=Path)
    ap.add_argument("--re", type=int, choices=FLOWS, required=True)
    ap.add_argument("--grid", choices=GRIDS, required=True)
    ap.add_argument("--start-from", type=Path, help="finished coarser case whose fields start this run")
    ap.add_argument("--unheated", action="store_true", help="no heat: friction check against laminar duct theory")
    ap.add_argument("--end", type=int, default=600)
    ap.add_argument("--np", type=int, default=5)
    ap.add_argument("--run", action="store_true")
    ap.add_argument("--t-in", type=float, default=_DEFAULT_INLET, help="inlet temperature, deg C (default: the value in FLOWS)")
    ap.add_argument("--width-um", type=float, help="channel width at the paper's pitch (default 231)")
    ap.add_argument("--const-props", action="store_true", help="viscosity and conductivity fixed at the inlet")
    a = ap.parse_args()
    if a.width_um is not None:
        set_channel_width(a.width_um * 1e-6)
    print(write(a.case, a.re, a.grid, a.end, a.np, a.unheated, a.t_in, a.const_props))
    if a.run:
        print(json.dumps(of.execute(a.case, REGIONS, a.np, "chtMultiRegionSimpleFoam",
                                    ["blockMesh", "splitMeshRegions -cellZones -overwrite"],
                                    (lambda c: of.map_fields(c, a.start_from, a.np, REGIONS))
                                    if a.start_from else None)))


if __name__ == "__main__":
    main()
