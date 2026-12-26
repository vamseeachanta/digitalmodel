"""HT-06: production-pitch cold plate with inlet and outlet manifolds, resolved and porous.

Half of the plate is solved; the symmetry plane runs along the flow through the
middle of the central channel. Inputs are in ``case.yaml``.

- ``resolved``: water and copper fins on one block lattice, split into the regions
  ``water`` and ``copper`` (chtMultiRegionSimpleFoam, laminar).
- ``porous``: the fin block is replaced by two overlapping regions of the same box:
  ``water`` carries a Darcy-Forchheimer resistance there, ``fins`` is a solid with the
  fins' anisotropic conductivity, and the two exchange heat through a volumetric
  coefficient (``constantHeatTransfer``). Coefficients come from duct theory, not from
  the resolved runs (see ``porous_coefficients``).

    python make_case.py <case dir> --model resolved --grid coarse --flow 1.5 [--start-from DIR] --run
"""

from __future__ import annotations

import argparse
import json
import math
import re
import subprocess
import time
import shutil
import sys
from numbers import Real
from pathlib import Path

import yaml

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parent / "common"))
import ofcase as of  # noqa: E402

CFG = yaml.safe_load((HERE / "case.yaml").read_text(encoding="utf-8"))
MM = 1e-3
G = {k: v if k == "fins_half" else v * MM for k, v in CFG["geometry_mm"].items()}
W = CFG["water"]
K_CU = CFG["copper"]["k"]
P = G["channel"] + G["fin"]
NPITCH = G["fins_half"]
Y_EDGE = G["channel"] / 2 + NPITCH * P - G["channel"]          # outer face of the last fin
X_BLOCK = (0.0, G["heater_x0"], G["heater_x0"] + G["heater_x"], G["length"])
XP = (-G["header_x"], *X_BLOCK, G["length"] + G["header_x"])
Z_BASE, Z_FIN, Z_HEAD = G["base"], G["base"] + G["fin_height"], G["base"] + G["header_depth"]


def finite(value):
    if isinstance(value, bool) or not isinstance(value, Real):
        return False
    try:
        return math.isfinite(value)
    except OverflowError:
        return False


def positive(name, value):
    if not finite(value) or value <= 0:
        raise ValueError(f"{name} must be positive and finite")
    return float(value)


def check_model(model):
    if model not in ("resolved", "porous"):
        raise ValueError("model must be resolved or porous")


def strips():
    """y planes of the resolved lattice: half channel, then fin and channel in turn."""
    ys, kinds = [0.0, G["channel"] / 2], ["channel"]
    for k in range(NPITCH):
        ys.append(ys[-1] + G["fin"])
        kinds.append("fin")
        if k < NPITCH - 1:
            ys.append(ys[-1] + G["channel"])
            kinds.append("channel")
    return ys, kinds


def check_planes(ys):
    for name in ("port_half_y", "heater_half_y"):
        if not any(abs(y - G[name]) < 1e-9 for y in ys):
            raise SystemExit(f"{name} = {G[name]} is not on a fin face")


def x_cells(s):
    n = CFG["grids"][s]
    return [(n["header_x"], 1), (n["edge_x"], 1), (n["heater_x"], 1), (n["edge_x"], 1), (n["header_x"], 1)]


def z_cells(s):
    n = CFG["grids"][s]
    return [(n["base"], 1), (n["fin_height"], 1), (n["header_extra"], 1)]


def resolved_lattice(grid):
    n = CFG["grids"][grid]
    ys, kinds = strips()
    check_planes(ys)
    cy = [((n["channel"] // 2) if j == 0 else n[kind], 1) for j, kind in enumerate(kinds)]
    jp = ys.index(min(ys, key=lambda y: abs(y - G["port_half_y"])))
    jh = ys.index(min(ys, key=lambda y: abs(y - G["heater_half_y"])))
    zp = [0.0, Z_BASE, Z_FIN, Z_HEAD]

    def zone(i, j, k):
        header = i in (0, 4)
        if k == 0:
            return "copper"
        if k == 1:
            return "water" if header or kinds[j] == "channel" else "copper"
        return "water" if header else None

    def patch(i, j, k, side):
        if side == "-y":
            return "symmetry"
        if side == "-z" and k == 0:
            return "heater" if i == 2 and j < jh else "bottom"
        if zone(i, j, k) == "water" and j < jp and ((side == "-x" and i == 0) or (side == "+x" and i == 4)):
            return "inlet" if side == "-x" else "outlet"
        return "walls"

    return of.Lattice((XP, ys, zp), (x_cells(grid), cy, z_cells(grid)), zone, patch,
                      {"symmetry": "symmetryPlane", "heater": "wall", "bottom": "wall", "walls": "wall"})


def porous_planes(grid):
    """y planes of the porous model: port edge, heater edge and plate edge, cells near one pitch."""
    ys = [0.0, G["port_half_y"], G["heater_half_y"], Y_EDGE]
    per = CFG["grids"][grid]["porous_per_pitch"]
    cy = [(max(2, round((b - a) / P * per)), 1) for a, b in zip(ys[:-1], ys[1:])]
    return ys, cy


def mapped(region, patch_name):
    for name, value in (("region", region), ("patch_name", patch_name)):
        if not isinstance(value, str) or not value.strip():
            raise ValueError(f"{name} must be a nonempty name")
    return (f"mappedWall;\n        inGroups (wall);\n        sampleMode nearestPatchFace;\n"
            f"        sampleRegion {region};\n        samplePatch {patch_name};\n        offsetMode uniform;\n"
            f"        offset (0 0 0)")


def porous_lattices(grid):
    ys, cy = porous_planes(grid)
    cx, cz = x_cells(grid), z_cells(grid)

    def water_zone(i, j, k):
        if k == 0:
            return "header" if i in (0, 4) else "block"
        return "header" if i in (0, 4) else None

    def water_patch(i, j, k, side):
        if side == "-y":
            return "symmetry"
        if side == "-z" and k == 0:
            return "water_to_copper" if i in (0, 4) else "floor"
        if j == 0 and ((side == "-x" and i == 0) or (side == "+x" and i == 4)):
            return "inlet" if side == "-x" else "outlet"
        return "walls"

    water = of.Lattice((XP, ys, [Z_BASE, Z_FIN, Z_HEAD]), (cx, cy, cz[1:]), water_zone, water_patch,
                       {"symmetry": "symmetryPlane", "floor": "wall", "walls": "wall",
                        "water_to_copper": mapped("copper", "copper_to_water")})
    fins = of.Lattice((X_BLOCK, ys, [Z_BASE, Z_FIN]), (cx[1:4], cy, cz[1:2]), lambda i, j, k: "fins",
                      lambda i, j, k, side: {"-y": "symmetry", "-z": "fins_to_copper"}.get(side, "walls"),
                      {"symmetry": "symmetryPlane", "walls": "wall", "fins_to_copper": mapped("copper", "copper_to_fins")})

    def copper_patch(i, j, k, side):
        if side == "-y":
            return "symmetry"
        if side == "-z":
            return "heater" if i == 2 and j < 2 else "bottom"
        if side == "+z":
            return "copper_to_water" if i in (0, 4) else "copper_to_fins"
        return "walls"

    copper = of.Lattice((XP, ys, [0.0, Z_BASE]), (cx, cy, cz[:1]), lambda i, j, k: "copper", copper_patch,
                        {"symmetry": "symmetryPlane", "heater": "wall", "bottom": "wall", "walls": "wall",
                         "copper_to_water": mapped("water", "water_to_copper"),
                         "copper_to_fins": mapped("fins", "fins_to_copper")})
    return {"water": water, "fins": fins, "copper": copper}


def channel_flow(flow_l_min):
    """Mean channel velocity, Reynolds number and the porous-model coefficients from duct theory."""
    flow_l_min = positive("flow_l_min", flow_l_min)
    s, h, t = G["channel"], G["fin_height"], G["fin"]
    eps = s / P
    n_channels = 2 * NPITCH - 1                               # whole plate: 79 channels
    u_ch = flow_l_min / 60000 / (n_channels * s * h)
    if u_ch == 0 or not math.isfinite(W["rho"] * u_ch * u_ch):
        raise ValueError("flow_l_min outside representable velocity and dynamic pressure range")
    a = s / h
    dh = 2 * s * h / (s + h)
    re = W["rho"] * u_ch * dh / W["mu"]
    f_re = 24 * (1 - 1.3553 * a + 1.9467 * a**2 - 1.7012 * a**3 + 0.9564 * a**4 - 0.2537 * a**5)
    k_inf = 0.6796 + 1.2197 * a + 3.3089 * a**2 - 9.5921 * a**3 + 8.9089 * a**4 - 2.9959 * a**5
    pr = W["mu"] * W["cp"] / W["k"]
    # Stephan correlation, simultaneously developing flow between parallel plates (gap s, Dh = 2 s)
    re_pp = W["rho"] * u_ch * 2 * s / W["mu"]
    entrance_length = 2 * s * re_pp * pr
    if not entrance_length:
        raise ValueError("flow_l_min too small for the thermal entrance calculation")
    x_star = G["length"] / entrance_length
    if not math.isfinite(x_star):
        raise ValueError("flow_l_min too small for the thermal entrance calculation")
    nu_m = 7.55 + 0.024 * x_star**-1.14 / (1 + 0.0358 * pr**0.17 * x_star**-0.64)
    htc = nu_m * W["k"] / (2 * s)
    dp_channel = (2 * f_re * W["mu"] * u_ch / dh**2 * G["length"]) + k_inf * 0.5 * W["rho"] * u_ch**2
    return {"porosity": eps, "u_channel_m_s": u_ch, "u_superficial_m_s": eps * u_ch, "dh_m": dh, "reynolds": re,
            "f_re": f_re, "k_inf": k_inf, "prandtl": pr, "x_star": x_star, "nu_mean_stephan": nu_m,
            "htc_w_m2k": htc, "dp_channel_theory_pa": dp_channel,
            "darcy_d_m2": [2 * f_re / (eps * dh**2), CFG["porous"]["lateral_factor"] * 2 * f_re / (eps * dh**2),
                           12 / (eps * s**2)],
            "forchheimer_f_m": [k_inf / (eps**2 * G["length"]), 0.0, 0.0],
            "area_density_m": (2 * h + s) / (P * h),
            "fin_kappa_w_mk": [(1 - eps) * K_CU, 1 / (eps / W["k"] + (1 - eps) / K_CU), (1 - eps) * K_CU],
            "fin_efficiency_estimate": math.tanh(math.sqrt(2 * htc / (K_CU * t)) * h) / (math.sqrt(2 * htc / (K_CU * t)) * h)}


def solid_thermo(path, kappa, rho=8933.0, cp=385.0):
    aniso = isinstance(kappa, (list, tuple))
    if aniso and len(kappa) != 3:
        raise ValueError("kappa needs three principal conductivities")
    for value in (kappa if aniso else [kappa]):
        positive("kappa", value)
    positive("rho", rho)
    positive("cp", cp)
    body = {"thermoType": dict(type="heSolidThermo", mixture="pureMixture", transport="constAnIso" if aniso else "constIso",
                               thermo="hConst", equationOfState="rhoConst", specie="specie", energy="sensibleEnthalpy"),
            "mixture": {"specie": {"molWeight": 63.5},
                        "transport": {"kappa": f"({' '.join(f'{k:.6g}' for k in kappa)})" if aniso else kappa},
                        "thermodynamics": {"Hf": 0, "Cp": cp}, "equationOfState": {"rho": rho}}}
    if aniso:
        body["coordinateSystem"] = {"type": "cartesian", "origin": "(0 0 0)",
                                    "rotation": {"type": "axes", "e1": "(1 0 0)", "e2": "(0 1 0)"}}
    of.write(path, body)


def write(case, model, grid, flow, end, np_):
    check_model(model)
    for name, value in (("end", end), ("np", np_)):
        if type(value) is not int or not 0 < value <= 2**31 - 1:
            raise ValueError(f"{name} must be a positive 32-bit integer")
    case = Path(case)
    c, z, s = case / "constant", case / "0.orig", case / "system"
    flow = positive("flow_l_min", flow)
    theory = channel_flow(flow)
    regions = ["water", "copper"] if model == "resolved" else ["water", "fins", "copper"]
    if model == "resolved":
        lat = resolved_lattice(grid)
        lat.write(s / "blockMeshDict")
        cells = lat.counts()
    else:
        lats = porous_lattices(grid)
        cells = {}
        for r, lat in lats.items():
            lat.write(s / r / "blockMeshDict")
            cells.update({r: sum(lat.counts().values())})
    solids = [r for r in regions if r != "water"]
    of.write(c / "regionProperties", {"regions": f"(fluid (water) solid ({' '.join(solids)}))"})
    of.g_file(c / "g", "(0 0 0)")
    for r in regions:
        of.g_file(c / r / "g", "(0 0 0)")
        of.write(c / r / "radiationProperties", {"radiation": "off", "radiationModel": "none"})
    of.write(c / "water/thermophysicalProperties", {
        "thermoType": dict(type="heRhoThermo", mixture="pureMixture", transport="const", thermo="hConst",
                           equationOfState="rhoConst", specie="specie", energy="sensibleEnthalpy"),
        "mixture": {"specie": {"molWeight": 18}, "equationOfState": {"rho": W["rho"]},
                    "thermodynamics": {"Cp": W["cp"], "Hf": 0}, "transport": {"mu": W["mu"], "Pr": theory["prandtl"]}}})
    of.write(c / "water/turbulenceProperties", {"simulationType": "laminar"})
    solid_thermo(c / "copper/thermophysicalProperties", K_CU)
    if model == "porous":
        solid_thermo(c / "fins/thermophysicalProperties", theory["fin_kappa_w_mk"])
        vec = lambda v: "(" + " ".join(f"{x:.8g}" for x in v) + ")"  # noqa: E731
        of.write(c / "water/fvOptions", {
            "finBlock": {"type": "explicitPorositySource", "explicitPorositySourceCoeffs": {
                "selectionMode": "cellZone", "cellZone": "block", "type": "DarcyForchheimer",
                "d": vec(theory["darcy_d_m2"]), "f": vec(theory["forchheimer_f_m"]),
                "coordinateSystem": {"origin": "(0 0 0)", "e1": "(1 0 0)", "e2": "(0 1 0)"}}},
            "waterToFins": {"type": "constantHeatTransfer", "interpolationMethod": "cellVolumeWeight",
                            "nbrRegion": "fins", "master": False, "nbrModel": "finsToWater", "fields": "(h)",
                            "semiImplicit": True}})
        of.write(c / "fins/fvOptions", {
            "finsToWater": {"type": "constantHeatTransfer", "interpolationMethod": "cellVolumeWeight",
                            "nbrRegion": "water", "master": True, "nbrModel": "waterToFins", "fields": "(h)",
                            "semiImplicit": True}})

    t_in = CFG["inlet_c"] + 273.15
    t_s = t_in + 15.0
    port_area = G["port_half_y"] * G["header_depth"]
    u_port = flow / 60000 / 2 / port_area
    sym = {"type": "symmetryPlane"}
    calc = {"type": "calculated", "value": "uniform 1e5"}
    fluid_walls = '"(walls|floor|water_to_.*)"'
    of.field(z / "water/U", "[0 1 -1 0 0 0 0]", "uniform (0 0 0)", {
        "inlet": {"type": "fixedValue", "value": f"uniform ({u_port:.8g} 0 0)"},
        "outlet": {"type": "inletOutlet", "inletValue": "uniform (0 0 0)", "value": "uniform (0 0 0)"},
        fluid_walls: {"type": "noSlip"}, "symmetry": sym}, "volVectorField")
    of.field(z / "water/p_rgh", "[1 -1 -2 0 0 0 0]", "uniform 1e5", {
        "outlet": {"type": "fixedValue", "value": "uniform 1e5"},
        '"(inlet|walls|floor|water_to_.*)"': {"type": "fixedFluxPressure", "value": "uniform 1e5"}, "symmetry": sym})
    of.field(z / "water/p", "[1 -1 -2 0 0 0 0]", "uniform 1e5", {".*": calc, "symmetry": sym})
    of.field(z / "water/T", "[0 0 0 1 0 0 0]", f"uniform {t_in}", {
        "inlet": {"type": "fixedValue", "value": f"uniform {t_in}"},
        "outlet": {"type": "inletOutlet", "inletValue": f"uniform {t_in}", "value": f"uniform {t_in}"},
        '"(walls|floor)"': {"type": "zeroGradient"}, "water_to_.*": of.coupled("fluidThermo", t_s), "symmetry": sym})
    for r in solids:
        patches = {"symmetry": sym, '"(walls|bottom)"': {"type": "zeroGradient"},
                   f"{r}_to_.*": of.coupled("solidThermo", t_s)}
        if r == "fins":
            # constAnIso hands |kappa| to the coupled wall condition; the fin roots conduct with kappa_z
            kz = theory["fin_kappa_w_mk"][2]
            patches[f"{r}_to_.*"] |= {"kappaMethod": "function", "kappaValue": f"constant {kz:.8g}",
                                      "alphaValue": f"constant {kz / 385.0:.8g}"}
        if r == "copper":
            patches["heater"] = {"type": "externalWallHeatFluxTemperature", "mode": "power", "Q": CFG["power_w"] / 2,
                                 "kappaMethod": "solidThermo", "qr": "none", "value": f"uniform {t_s}"}
        of.field(z / r / "T", "[0 0 0 1 0 0 0]", f"uniform {t_s}", patches)
        of.field(z / r / "p", "[1 -1 -2 0 0 0 0]", "uniform 1e5", {".*": calc, "symmetry": sym})
    if model == "porous":
        zg = {".*": {"type": "zeroGradient"}, "symmetry": sym}
        of.field(z / "fins/htcConst", "[1 0 -3 -1 0 0 0]", f"uniform {theory['htc_w_m2k']:.8g}", zg)
        of.field(z / "fins/AoV", "[0 -1 0 0 0 0 0]", f"uniform {theory['area_density_m']:.8g}", zg)

    sch = {"ddtSchemes": {"default": "steadyState"},
           "gradSchemes": {"default": "Gauss linear", "grad(U)": "cellLimited Gauss linear 1"},
           "divSchemes": {"default": "none", "div(phi,U)": "bounded Gauss linearUpwind grad(U)",
                          "div(phi,h)": "bounded Gauss limitedLinear 1", "div(phi,K)": "bounded Gauss linear",
                          "div(((rho*nuEff)*dev2(T(grad(U)))))": "Gauss linear"},
           "laplacianSchemes": {"default": "Gauss linear orthogonal"}, "interpolationSchemes": {"default": "linear"},
           "snGradSchemes": {"default": "orthogonal"}}
    for r in [None, *regions]:
        of.write(s / (r or "") / "fvSchemes", sch)
    of.write(s / "fvSolution", {"SIMPLE": {}})
    relax = CFG["relaxation"]
    of.write(s / "water/fvSolution", {
        "solvers": {"rho": {"solver": "PCG", "preconditioner": "DIC", "tolerance": 1e-9, "relTol": 0},
                    "p_rgh": {"solver": "GAMG", "smoother": "DICGaussSeidel", "tolerance": 1e-9, "relTol": 0.02},
                    "U": {"solver": "PBiCGStab", "preconditioner": "DILU", "tolerance": 1e-11, "relTol": 0.1},
                    "h": {"solver": "PBiCGStab", "preconditioner": "DILU", "tolerance": 1e-12, "relTol": 0.02}},
        "SIMPLE": {"momentumPredictor": True, "nNonOrthogonalCorrectors": 0, "rhoMin": 900, "rhoMax": 1100},
        "relaxationFactors": {"fields": {"p_rgh": relax["p_rgh"], "rho": 1},
                              "equations": {"U": relax["U"], "h": relax["h"]}}})
    for r in solids:
        of.write(s / r / "fvSolution", {
            "solvers": {"h": {"solver": "GAMG", "smoother": "DICGaussSeidel", "tolerance": 1e-12, "relTol": 0.001}},
            "SIMPLE": {"nNonOrthogonalCorrectors": 0}, "relaxationFactors": {"equations": {"h": 1}}})

    every = {"executeControl": "timeStep", "executeInterval": 10, "writeControl": "timeStep", "writeInterval": 10}

    def sfv(region, patch, op, fields, **extra):
        return {"type": "surfaceFieldValue", "libs": "(fieldFunctionObjects)", "region": region, "regionType": "patch",
                "name": patch, "operation": op, "fields": f"({fields})", "writeFields": False, **extra, **every}

    fn = {"heater": sfv("copper", "heater", "areaAverage", "T"), "heaterMax": sfv("copper", "heater", "max", "T"),
          "pIn": sfv("water", "inlet", "areaAverage", "p_rgh"), "pOut": sfv("water", "outlet", "areaAverage", "p_rgh"),
          "mOut": sfv("water", "outlet", "sum", "phi"),
          "tOut": sfv("water", "outlet", "weightedAverage", "T", weightField="phi"),
          "residuals": {"type": "solverInfo", "libs": "(utilityFunctionObjects)", "region": "water",
                        "fields": "(U p_rgh h)", **every}}
    for r in regions:
        fn[f"q_{r}"] = {"type": "wallHeatFlux", "libs": "(fieldFunctionObjects)", "region": r, "writeFields": False,
                        "executeControl": "writeTime", "writeControl": "writeTime"}
    for x_mm in (-1.0, 41.0):
        fn[f"p{'Up' if x_mm < 0 else 'Down'}"] = {
            "type": "surfaceFieldValue", "libs": "(fieldFunctionObjects)", "region": "water",
            "regionType": "sampledSurface", "name": f"x{x_mm:g}", "operation": "areaAverage", "fields": "(p_rgh)",
            "sampledSurfaceDict": {"type": "cuttingPlane", "planeType": "pointAndNormal", "interpolate": False,
                                   "pointAndNormalDict": {"point": f"({x_mm * MM + 1e-6} 0.001 0.003)", "normal": "(1 0 0)"}},
            "writeFields": False, **every}
    fn["split"] = {"type": "surfaces", "libs": "(sampling)", "region": "water", "writeControl": "onEnd",
                   "interpolationScheme": "cell", "surfaceFormat": "raw", "fields": "(U)",
                   "surfaces": {"mid": {"type": "cuttingPlane", "planeType": "pointAndNormal", "interpolate": False,
                                        "pointAndNormalDict": {"point": f"({G['length'] / 2 + 1e-6} 0 0)",
                                                               "normal": "(1 0 0)"}}}}
    of.write(s / "controlDict", {
        "application": "chtMultiRegionSimpleFoam", "startFrom": "latestTime", "stopAt": "endTime", "endTime": end,
        "deltaT": 1, "writeControl": "timeStep", "writeInterval": end, "purgeWrite": 1, "writeFormat": "binary",
        "writePrecision": 10, "timePrecision": 8, "runTimeModifiable": True, "functions": fn})
    of.decompose_dicts(case, regions, np_, {None: (2, 2, 1) if np_ == 4 else (np_, 1, 1)})
    setup = dict(case="HT-06", model=model, grid=grid, flow_l_min=flow, power_w=CFG["power_w"], inlet_c=CFG["inlet_c"],
                 u_port_m_s=u_port, cells=cells, theory=theory, regions=regions, iterations=end)
    (case / "case_setup.json").write_text(json.dumps(setup, indent=2) + "\n", encoding="utf-8")
    return setup


def mesh_cmds(model):
    check_model(model)
    if model == "resolved":
        return ["blockMesh", "splitMeshRegions -cellZones -overwrite"]
    return ["blockMesh -region water", "blockMesh -region fins", "blockMesh -region copper"]


def install_fields(case):
    if not case or not (Path(case) / "0.orig").is_dir():
        raise ValueError("case needs 0.orig before installing fields")
    shutil.rmtree(Path(case) / "0", ignore_errors=True)        # splitMeshRegions leaves cellToRegion here
    shutil.copytree(Path(case) / "0.orig", Path(case) / "0")


def flow_scale(case, source):
    new, old = (json.loads((Path(c) / "case_setup.json").read_text(encoding="utf-8")) for c in (case, source))
    r = positive("flow_l_min", new["flow_l_min"]) / positive("flow_l_min", old["flow_l_min"])
    positive("flow ratio", r)
    if abs(r - 1) < 1e-9:
        return None
    t_in = CFG["inlet_c"] + 273.15
    return {"U": (r, 0, 0), "p_rgh": (r, 1e5, 1e5), "p": (r, 1e5, 1e5), "T": (r**-0.4, t_in, t_in)}


def main():
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("case", type=Path)
    ap.add_argument("--model", choices=("resolved", "porous"))
    ap.add_argument("--grid", choices=CFG["grids"])
    ap.add_argument("--flow", type=float, help="whole-plate flow, L/min")
    ap.add_argument("--start-from", type=Path, help="finished case of the same model whose fields start this run")
    ap.add_argument("--end", type=int, default=CFG["iterations"])
    ap.add_argument("--np", type=int, default=4)
    ap.add_argument("--run", action="store_true", help="mesh, decompose and start the solver")
    ap.add_argument("--resume", action="store_true", help="continue a started case from its last write")
    ap.add_argument("--budget", type=float, default=540.0,
                    help="seconds of solving in this call; the solver then writes and stops, and --resume continues")
    a = ap.parse_args()
    positive("budget", a.budget)
    if a.resume:
        print(json.dumps(solve(a.case, a.budget)))
        return
    setup = write(a.case, a.model, a.grid, a.flow, a.end, a.np)
    print(json.dumps({k: setup[k] for k in ("model", "grid", "flow_l_min", "cells")}))
    if not a.run:
        return
    case, regions = a.case, setup["regions"]
    wall = {}
    for n, cmd in enumerate(mesh_cmds(a.model)):
        wall[f"mesh{n}"] = round(of.foam(cmd, case, f"log.mesh{n}"), 1)
    install_fields(case)
    if a.start_from:
        t = time.time()
        of.map_fields(case, a.start_from, a.np, regions, flow_scale(case, a.start_from))
        wall["map_fields"] = round(time.time() - t, 1)
    cells = {}
    for r in regions:
        of.foam(f"checkMesh -region {r} -constant", case, f"log.checkMesh.{r}")
        txt = (case / f"log.checkMesh.{r}").read_text(encoding="utf-8")
        cells[r] = int(re.search(r"^\s*cells:\s+(\d+)", txt, re.M).group(1))
        if "Mesh OK" not in txt:
            raise RuntimeError(f"checkMesh failed for {r}")
    wall["decomposePar"] = round(of.foam("decomposePar -allRegions -force", case, "log.decomposePar"), 1)
    state = {"solver": "chtMultiRegionSimpleFoam", "ranks": a.np, "partition": "hierarchical",
             "partition_md5": of.partition_md5(case, regions), "cells": cells, "cells_total": sum(cells.values()),
             "end": a.end, "start_from": a.start_from.name if a.start_from else None, "wall_s": wall, "chunks": [],
             "cpu": next((x.split(":", 1)[1].strip() for x in Path("/proc/cpuinfo").read_text(encoding="utf-8").splitlines()
                          if x.startswith("model name")), "unknown"),
             "machine_state": "shared with another CFD job; run under nice 19; rates are upper bounds"}
    (case / "manifest.json").write_text(json.dumps(state, indent=2) + "\n", encoding="utf-8")
    print(json.dumps(solve(case, a.budget)))


def latest_step(case):
    times = [float(d.name) for d in (Path(case) / "processor0").iterdir() if of._isnum(d.name)]
    return int(max(times))


def solve(case, budget):
    """Run the solver for at most ``budget`` seconds, then make it write and stop (stopAt writeNow)."""
    case = Path(case)
    budget = positive("budget", budget)
    man = json.loads((case / "manifest.json").read_text(encoding="utf-8"))
    ctl = case / "system/controlDict"
    ctl.write_text(re.sub(r"stopAt\s+\w+;", "stopAt endTime;", ctl.read_text(encoding="utf-8")), encoding="utf-8")
    start = latest_step(case)
    if start >= man["end"]:
        return man
    n = len(man["chunks"])
    log = case / f"log.solver.{n}"
    t0 = time.time()
    cmd = f'source "{of.BASHRC}" && mpirun --bind-to none -np {man["ranks"]} chtMultiRegionSimpleFoam -parallel'
    with open(log, "w", encoding="utf-8") as fh:
        proc = subprocess.Popen(["bash", "--norc", "-c", cmd], cwd=case, stdout=fh, stderr=subprocess.STDOUT)
        while proc.poll() is None:
            time.sleep(2)
            if time.time() - t0 > budget:
                ctl.write_text(re.sub(r"stopAt\s+\w+;", "stopAt writeNow;", ctl.read_text(encoding="utf-8")),
                               encoding="utf-8")
                proc.wait()
    ctl.write_text(re.sub(r"stopAt\s+\w+;", "stopAt endTime;", ctl.read_text(encoding="utf-8")), encoding="utf-8")
    text = log.read_text(encoding="utf-8", errors="replace")
    build = re.search(r"^Build\s*:\s*(.*)$", text, re.M)
    end = latest_step(case)
    man["chunks"].append({"from": start, "to": end, "wall_s": round(time.time() - t0, 1),
                          "fatal": proc.returncode != 0 or "FOAM FATAL" in text})
    man["openfoam_build"] = build.group(1).strip() if build else man.get("openfoam_build")
    man["steps"] = end
    man["finished"] = end >= man["end"] and not any(c["fatal"] for c in man["chunks"])
    solver_s = sum(c["wall_s"] for c in man["chunks"])
    man["wall_s"]["solver"] = round(solver_s, 1)
    man["us_per_cell_step"] = round(1e6 * solver_s / max(end - man["chunks"][0]["from"], 1) / man["cells_total"], 3)
    (case / "manifest.json").write_text(json.dumps(man, indent=2) + "\n", encoding="utf-8")
    return man


if __name__ == "__main__":
    main()
