"""SW-01: LV switchboard compartment, Joule-heated busbars, natural convection and radiation.

A closed, unventilated sheet-steel enclosure (0.6 m wide, 0.6 m deep, 1.0 m high)
stands free on the floor. Three vertical copper phase bars, 60 x 10 mm and 0.9 m
long, carry a fixed Joule heat. Air and copper are solved together with
chtMultiRegionSimpleFoam (OpenFOAM v2606), k-omega SST with resolved walls,
view-factor radiation between all inner surfaces.

Outside the enclosure nothing is meshed. Each outer face loses heat by natural
convection, with a coefficient from textbook correlations at the face
temperature, and by radiation to the room (emissivity 0.9). The floor is
adiabatic, as in the calculation method it is compared with (IEC TR 60890,
where the floor surface is not counted).

usage:
    python make_case.py <case> --grid coarse [--start-from <case>] [--h-wall 2.6 --h-roof 3.4] [--run]
    python make_case.py <case> --more 1000            # continue a run (runs were split into slots under 10 min)
    python make_case.py --suggest-h <finished case>   # outside coefficients from its wall temperatures
"""

from __future__ import annotations

import argparse
import json
import re
import shutil
import sys
from pathlib import Path

import yaml

from digitalmodel.common import validate

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parent / "common"))
import ofcase as of  # noqa: E402

CFG = yaml.safe_load((HERE / "case.yaml").read_text(encoding="utf-8"))
REGIONS = ["air", "bars"]
GRIDS = CFG["grids"]["scale"]
W, D, H = (CFG["enclosure_m"][k] for k in ("width", "depth", "height"))
BAR_T, BAR_W, BAR_Z0, BAR_Z1 = (CFG["busbars"][k] for k in ("thickness_m", "width_m", "z_bottom_m", "z_top_m"))
PITCH = CFG["busbars"]["pitch_m"]
T_AMB = CFG["ambient_c"] + 273.15
SIGMA = 5.670374419e-8
AIR = CFG["air"]
RADIATION = {"on": True}       # --no-radiation: diagnostic switch; no such run is reported in the README


def bar_power() -> dict:
    """Joule heat of the three bars from the current, the bar section and copper resistivity."""
    b, c = CFG["busbars"], CFG["copper"]
    rho = c["resistivity_20c_ohm_m"] * (1 + c["alpha_per_k"] * (b["resistivity_at_c"] - 20))
    length = BAR_Z1 - BAR_Z0
    r = rho * length / (BAR_T * BAR_W)
    current = validate.positive("current_a", b["current_a"])
    per_bar = current ** 2 * r * b["ac_resistance_factor"]
    return {"resistivity_ohm_m": rho, "resistance_per_bar_ohm": r, "per_bar_w": per_bar, "total_w": 3 * per_bar}


def lattice(s: float) -> of.Lattice:
    def n(v):
        return max(2, round(v * s))

    xc = [W / 2 - PITCH, W / 2, W / 2 + PITCH]
    xp = [0.0]
    for x in xc:
        xp += [x - BAR_T / 2, x + BAR_T / 2]
    xp.append(W)
    gap = PITCH - BAR_T
    cx = [(n(14), of.two_sided(8)), (n(3), 1), (n(10), of.two_sided(3)), (n(3), 1),
          (n(10), of.two_sided(3)), (n(3), 1), (n(14), of.two_sided(8))]
    assert abs(xp[2] - xp[1] - BAR_T) < 1e-12 and abs(xp[3] - xp[2] - gap) < 1e-12
    yp = [0.0, D / 2 - BAR_W / 2, D / 2 + BAR_W / 2, D]
    cy = [(n(14), of.two_sided(8)), (n(6), 1), (n(14), of.two_sided(8))]
    zp = [0.0, BAR_Z0, BAR_Z1, H]
    cz = [(n(4), of.two_sided(2)), (n(44), of.two_sided(4)), (n(4), of.two_sided(2))]

    def zone(i, j, k):
        return "bars" if i in (1, 3, 5) and j == 1 and k == 1 else "air"

    def patch(i, j, k, side):
        return {"-z": "floor", "+z": "roof"}.get(side, "walls")

    return of.Lattice((xp, yp, zp), (cx, cy, cz), zone, patch, {p: "wall" for p in ("floor", "roof", "walls")})


# --------------------------------------------------------------------------- outside coefficients
def air_props(t_k: float) -> dict:
    """Air at the film temperature: ideal gas density, constant mu, k and Pr of case.yaml."""
    rho = 101325 * AIR["mol_weight"] / 8314.46 / t_k
    nu = AIR["mu"] / rho
    k = AIR["mu"] * AIR["cp"] / AIR["pr"]
    return {"nu": nu, "alpha": nu / AIR["pr"], "k": k, "beta": 1 / t_k}


def h_vertical(t_wall: float, height: float = H) -> float:
    """Churchill and Chu (1975), whole range, vertical plate."""
    p = air_props(0.5 * (t_wall + T_AMB))
    ra = 9.81 * p["beta"] * abs(t_wall - T_AMB) * height**3 / (p["nu"] * p["alpha"])
    nu = (0.825 + 0.387 * ra ** (1 / 6) / (1 + (0.492 / AIR["pr"]) ** (9 / 16)) ** (8 / 27)) ** 2
    return nu * p["k"] / height


ROOF_RA = (2.2e4, 8e6, 1.6e9)  # Lloyd and Moran (1974), J. Heat Transfer 96:443-447, abstract; 1.6e9 is
# assumed (the indexed abstract garbles the upper inequality; value from a secondary summary). The abstract does
# not say which branch holds at exactly 8e6: the upper one is taken (30.000 against 28.719 for the lower).


class RoofCorrelationOutOfRange(ValueError):
    """A finite Rayleigh number lies outside the Lloyd and Moran correlation."""


def nu_roof(ra: float) -> float:
    """Hot plate facing up, L = area / perimeter (Lloyd and Moran 1974).

    Accept finite real Ra only. Use 0.54 Ra^1/4 for 2.2e4 <= Ra < 8e6 and
    0.15 Ra^1/3 for 8e6 <= Ra <= 1.6e9. Refuse extrapolation.
    """
    ra = validate.finite("Ra", ra)
    lo, mid, hi = ROOF_RA
    if not lo <= ra <= hi:
        raise RoofCorrelationOutOfRange(f"Ra = {ra:.3g} is outside the Lloyd and Moran range {lo:g} to {hi:g}")
    return 0.54 * ra**0.25 if ra < mid else 0.15 * ra ** (1 / 3)


def h_roof(t_wall: float) -> float:
    """Roof coefficient for a positive finite temperature in kelvin within the range of nu_roof."""
    t_wall = validate.positive("T_roof", t_wall)
    length = W * D / (2 * (W + D))
    p = air_props(0.5 * (t_wall + T_AMB))
    ra = 9.81 * p["beta"] * abs(t_wall - T_AMB) * length**3 / (p["nu"] * p["alpha"])
    return nu_roof(ra) * p["k"] / length


# --------------------------------------------------------------------------- case files
def require_empty(case: Path) -> None:
    """A fresh run writes only into a new or empty folder; continue an existing run with --more."""
    case = Path(case)
    if case.exists() and (not case.is_dir() or any(case.iterdir())):
        raise FileExistsError(f"{case} is not empty; a fresh run needs a new folder (continue a run with --more)")


def write(case: Path, grid: str, h_wall: float, h_top: float, end: int, np_: int) -> dict:
    """Write a named grid to a new or empty folder.

    Film coefficients must be positive, emissivities in (0, 1] with view-factor radiation and in [0, 1]
    with --no-radiation, and current positive.
    Iterations and ranks are positive integers. The rank split requires an even count.
    """
    case = Path(case)
    require_empty(case)
    if not isinstance(grid, str) or grid not in GRIDS:
        raise ValueError(f"unknown grid {grid!r}")
    h_wall = validate.positive("h_wall", h_wall)
    h_top = validate.positive("h_top", h_top)
    end = validate.positive("end", end)
    np_ = validate.positive("ranks", np_)
    if not end.is_integer() or np_ % 2:
        raise ValueError("expected whole iterations and an even rank count")
    end, np_ = int(end), int(np_)
    # viewFactor divides by the agglomerated emissivity (OpenFOAM v2606 viewFactor.C): zero only without it
    on = RADIATION["on"]
    eps_w = validate.in_range("emissivity_enclosure", CFG["radiation"]["emissivity_enclosure"], 0, 1,
                              low_inclusive=not on)
    eps_b = validate.in_range("emissivity_bars", CFG["radiation"]["emissivity_bars"], 0, 1, low_inclusive=not on)
    pw = bar_power()
    model = "viewFactor" if RADIATION["on"] else "none"
    lat = lattice(GRIDS[grid])
    lat.write(case / "system/blockMeshDict")
    c, z, s = case / "constant", case / "0.orig", case / "system"
    t0_air, t0_bar = T_AMB + 10.0, T_AMB + 35.0
    of.write(c / "regionProperties", {"regions": "(fluid (air) solid (bars))"})
    of.write(c / "air/thermophysicalProperties", {
        "thermoType": dict(type="heRhoThermo", mixture="pureMixture", transport="const", thermo="hConst",
                           equationOfState="perfectGas", specie="specie", energy="sensibleEnthalpy"),
        "mixture": {"specie": {"molWeight": AIR["mol_weight"]},
                    "thermodynamics": {"Cp": AIR["cp"], "Hf": 0},
                    "transport": {"mu": AIR["mu"], "Pr": AIR["pr"]}}})
    cu = CFG["copper"]
    of.write(c / "bars/thermophysicalProperties", {
        "thermoType": dict(type="heSolidThermo", mixture="pureMixture", transport="constIso", thermo="hConst",
                           equationOfState="rhoConst", specie="specie", energy="sensibleEnthalpy"),
        "mixture": {"specie": {"molWeight": 63.5}, "transport": {"kappa": cu["conductivity_w_mk"]},
                    "thermodynamics": {"Hf": 0, "Cp": cu["cp"]}, "equationOfState": {"rho": cu["density"]}}})
    of.write(c / "air/turbulenceProperties", {
        "simulationType": "RAS", "RAS": {"RASModel": "kOmegaSST", "turbulence": True, "printCoeffs": True}})
    for g in (c / "g", c / "air/g", c / "bars/g"):
        of.g_file(g, "(0 0 -9.81)")
    of.write(c / "bars/radiationProperties", {"radiation": "off", "radiationModel": "none"})
    qr = "qr" if RADIATION["on"] else "none"
    of.write(c / "air/radiationProperties", {
        "radiation": "on" if RADIATION["on"] else "off", "radiationModel": model,
        "viewFactorCoeffs": {"smoothing": True, "constantEmissivity": True},
        "solverFreq": CFG["radiation"]["solver_freq"], "absorptionEmissionModel": "none",
        "scatterModel": "none", "sootModel": "none"})
    of.write(c / "air/boundaryRadiationProperties", {
        '"(walls|roof|floor)"': {"type": "lookup", "emissivity": eps_w, "absorptivity": eps_w},
        "air_to_bars": {"type": "lookup", "emissivity": eps_b, "absorptivity": eps_b}})
    of.write(c / "air/viewFactorsDict", {
        "writeViewFactorMatrix": True, "writeFacesAgglomeration": False, "writePatchViewFactors": False,
        "patchAgglomeration": {"viewFactorWall": {
            "nFacesInCoarsestLevel": CFG["radiation"]["faces_per_patch_after_agglomeration"], "featureAngle": 45}}})
    # bars: Joule heat as a fixed source of enthalpy, spread over the copper volume
    of.write(c / "bars/fvOptions", {"joule": {
        "type": "scalarSemiImplicitSource", "selectionMode": "all", "volumeMode": "absolute",
        "sources": {"h": f"({pw['total_w']:.6g} 0)"}}})

    wall_bc = dict(type="externalWallHeatFluxTemperature", mode="coefficient", Ta=f"constant {T_AMB}",
                   kappaMethod="fluidThermo", emissivity=CFG["enclosure_m"]["emissivity_outside"], qr=qr,
                   thicknessLayers=f"({CFG['enclosure_m']['sheet_thickness']})",
                   kappaLayers=f"({CFG['enclosure_m']['sheet_conductivity']})", value=f"uniform {t0_air}",
                   qrRelaxation=CFG["radiation"]["qr_relaxation_at_walls"])
    t_air = {
        "walls": {**wall_bc, "h": f"constant {h_wall:.6g}"},
        "roof": {**wall_bc, "h": f"constant {h_top:.6g}"},
        "floor": {"type": "externalWallHeatFluxTemperature", "mode": "flux", "q": "uniform 0",
                  "kappaMethod": "fluidThermo", "qr": qr, "value": f"uniform {t0_air}",
                  "qrRelaxation": CFG["radiation"]["qr_relaxation_at_walls"]},
        "air_to_bars": {**of.coupled("fluidThermo", t0_air), "qr": qr, "qrNbr": "none"}}
    of.field(z / "air/T", "[0 0 0 1 0 0 0]", f"uniform {t0_air}", t_air)
    of.field(z / "bars/T", "[0 0 0 1 0 0 0]", f"uniform {t0_bar}", {
        "bars_to_air": {**of.coupled("solidThermo", t0_bar), "qr": "none", "qrNbr": qr}})
    walls = '".*"'
    of.field(z / "air/U", "[0 1 -1 0 0 0 0]", "uniform (0 0 0)", {walls: {"type": "noSlip"}}, "volVectorField")
    of.field(z / "air/p_rgh", "[1 -1 -2 0 0 0 0]", "uniform 1e5",
             {walls: {"type": "fixedFluxPressure", "value": "uniform 1e5"}})
    of.field(z / "air/p", "[1 -1 -2 0 0 0 0]", "uniform 1e5", {walls: {"type": "calculated", "value": "uniform 1e5"}})
    k0, om0 = CFG["turbulence"]["k0"], CFG["turbulence"]["omega0"]
    of.field(z / "air/k", "[0 2 -2 0 0 0 0]", f"uniform {k0}", {walls: {"type": "fixedValue", "value": "uniform 1e-10"}})
    of.field(z / "air/omega", "[0 0 -1 0 0 0 0]", f"uniform {om0}",
             {walls: {"type": "omegaWallFunction", "value": f"uniform {om0}"}})
    of.field(z / "air/nut", "[0 2 -1 0 0 0 0]", "uniform 0", {walls: {"type": "nutLowReWallFunction", "value": "uniform 0"}})
    of.field(z / "air/alphat", "[1 -1 -1 0 0 0 0]", "uniform 0", {walls: {"type": "fixedValue", "value": "uniform 0"}})
    if RADIATION["on"]:
        of.field(z / "air/qr", "[1 0 -3 0 0 0 0]", "uniform 0", {walls: {
            "type": "greyDiffusiveRadiationViewFactor", "qro": "uniform 0", "value": "uniform 0"}})
    of.field(z / "bars/p", "[1 -1 -2 0 0 0 0]", "uniform 1e5", {walls: {"type": "calculated", "value": "uniform 1e5"}})

    sch = {"ddtSchemes": {"default": "steadyState"},
           "gradSchemes": {"default": "Gauss linear"},
           "divSchemes": {"default": "none", "div(phi,U)": "bounded Gauss linearUpwind grad(U)",
                          "div(phi,h)": "bounded Gauss limitedLinear 1", "div(phi,K)": "bounded Gauss linear",
                          "div(phi,k)": "bounded Gauss limitedLinear 1", "div(phi,omega)": "bounded Gauss limitedLinear 1",
                          "div(phi,Ekp)": "bounded Gauss linear",
                          "div(((rho*nuEff)*dev2(T(grad(U)))))": "Gauss linear"},
           "laplacianSchemes": {"default": "Gauss linear corrected"}, "interpolationSchemes": {"default": "linear"},
           "snGradSchemes": {"default": "corrected"}, "wallDist": {"method": "meshWave"}}
    for r in [None, *REGIONS]:
        of.write(s / (r or "") / "fvSchemes", sch)
    of.write(s / "fvSolution", {"SIMPLE": {}})
    rel = CFG["relaxation"]
    of.write(s / "air/fvSolution", {
        "solvers": {"rho": {"solver": "PCG", "preconditioner": "DIC", "tolerance": 1e-9, "relTol": 0},
                    "p_rgh": {"solver": "GAMG", "smoother": "DICGaussSeidel", "tolerance": 1e-10, "relTol": CFG["p_rgh_rel_tol"]},
                    '"(U|k|omega)"': {"solver": "PBiCGStab", "preconditioner": "DILU", "tolerance": 1e-10, "relTol": 0.1},
                    "h": {"solver": "PBiCGStab", "preconditioner": "DILU", "tolerance": 1e-12, "relTol": 0.01}},
        "SIMPLE": {"momentumPredictor": True, "nNonOrthogonalCorrectors": 0, "pRefCell": 0, "pRefValue": 1e5,
                   "rhoMin": 0.5, "rhoMax": 2.0},
        "relaxationFactors": {"fields": {"p_rgh": rel["p_rgh"], "rho": 1, "qr": rel["qr"]},
                              "equations": {"U": rel["U"], "h": rel["h"], '"(k|omega)"': rel["turbulence"],
                                            "qr": rel["qr"]}}})
    of.write(s / "bars/fvSolution", {
        "solvers": {"h": {"solver": "GAMG", "smoother": "DICGaussSeidel", "tolerance": 1e-12, "relTol": 0.001}},
        "SIMPLE": {"nNonOrthogonalCorrectors": 0}, "relaxationFactors": {"equations": {"h": 1}}})

    every = {"executeControl": "timeStep", "executeInterval": 10, "writeControl": "timeStep", "writeInterval": 10}
    fn = {}
    for zf in CFG["monitor_heights"]:
        fn[f"Tz{int(round(zf * 1000)):04d}"] = {
            "type": "surfaceFieldValue", "libs": "(fieldFunctionObjects)", "region": "air",
            "regionType": "sampledSurface", "name": f"z{zf}", "operation": "areaAverage", "fields": "(T)",
            "writeFields": False, "surfaceFormat": "none",
            "sampledSurfaceDict": {"type": "cuttingPlane", "planeType": "pointAndNormal", "interpolate": False,
                                   "pointAndNormalDict": {"point": f"(0 0 {zf * H + 1e-6})", "normal": "(0 0 1)"}},
            **every}
    fn["airMean"] = {"type": "volFieldValue", "libs": "(fieldFunctionObjects)", "region": "air", "operation": "volAverage",
                     "fields": "(T)", "writeFields": False, **every}
    for op in ("volAverage", "max"):
        fn[f"bars_{op}"] = {"type": "volFieldValue", "libs": "(fieldFunctionObjects)", "region": "bars",
                            "operation": op, "fields": "(T)", "writeFields": False, **every}
    for p in ("walls", "roof", "floor", "air_to_bars"):
        base = {"type": "surfaceFieldValue", "libs": "(fieldFunctionObjects)", "region": "air", "regionType": "patch",
                "name": p, "writeFields": False, **every}
        if RADIATION["on"]:
            fn[f"qr_{p}"] = {**base, "operation": "areaIntegrate", "fields": "(qr)"}
        fn[f"T_{p}"] = {**base, "operation": "areaAverage", "fields": "(T)"}
    for r in REGIONS:   # per-patch integral of the wall heat flux, qr included: the exterior loss of walls and roof
        fn[f"q_{r}"] = {"type": "wallHeatFlux", "libs": "(fieldFunctionObjects)", "region": r, "writeFields": False,
                        **every}
    fn["yPlus"] = {"type": "yPlus", "libs": "(fieldFunctionObjects)", "region": "air", "writeFields": False,
                   "executeControl": "onEnd", "writeControl": "onEnd"}
    fn["residuals"] = {"type": "solverInfo", "libs": "(utilityFunctionObjects)", "region": "air",
                       "fields": "(U p_rgh h k omega)", **every}
    fn["cut"] = {"type": "surfaces", "libs": "(sampling)", "region": "air", "writeControl": "onEnd",
                 "interpolationScheme": "cell", "surfaceFormat": "raw", "fields": "(T U)",
                 "surfaces": {"mid": {"type": "cuttingPlane", "planeType": "pointAndNormal", "interpolate": False,
                                      "pointAndNormalDict": {"point": f"(0 {D / 2 + 1e-5} 0)", "normal": "(0 1 0)"}}}}
    of.write(s / "controlDict", {
        "application": "chtMultiRegionSimpleFoam", "startFrom": "latestTime", "stopAt": "endTime", "endTime": end,
        "deltaT": 1, "writeControl": "timeStep", "writeInterval": end, "purgeWrite": 1, "writeFormat": "binary",
        "writePrecision": 10, "timePrecision": 8, "runTimeModifiable": True, "functions": fn})
    of.decompose_dicts(case, REGIONS, np_, {None: (2, 1, np_ // 2)})
    setup = dict(case="SW-01", grid=grid, refinement=GRIDS[grid], cells=lat.counts(), power=pw,
                 h_out_wall=h_wall, h_out_roof=h_top, ambient_k=T_AMB, iterations=end, ranks=np_,
                 emissivity_bars=eps_b, emissivity_enclosure=eps_w, radiation_model=model)
    (case / "case_setup.json").write_text(json.dumps(setup, indent=2) + "\n", encoding="utf-8")
    return setup


MESH = ["blockMesh", "splitMeshRegions -cellZonesOnly -overwrite"]


def tag_view_factor_patches(case: Path) -> None:
    """Put every air-region wall into the viewFactorWall group that viewFactorsGen reads."""
    b = Path(case) / "constant/air/polyMesh/boundary"
    txt = b.read_text(encoding="utf-8")
    txt = re.sub(r"\n\s*inGroups\s+[^;]*;", "", txt)
    txt = re.sub(r"(\n\s*(walls|roof|floor|air_to_bars)\s*\n\s*\{\s*\n\s*type\s+\w+;)",
                 r"\1\n        inGroups        2(wall viewFactorWall);", txt)
    b.write_text(txt, encoding="utf-8")


SPLIT_OUTPUT = {"cellToRegion"}


def install_fields(case: Path) -> None:
    """Replace 0/ by 0.orig/. 0/ may hold only what splitMeshRegions leaves there (cellToRegion files)."""
    zero = Path(case) / "0"
    if zero.exists():
        other = [p for p in zero.rglob("*") if p.is_file() and p.name not in SPLIT_OUTPUT]
        if other:
            raise FileExistsError(f"{zero} holds files this script did not write, e.g. {other[0]}; not removed")
        shutil.rmtree(zero)
    shutil.copytree(Path(case) / "0.orig", zero)


def execute(case: Path, np_: int, start_from: Path | None) -> dict:
    """Mesh, map a coarser solution if given, decompose, agglomerate, view factors, solve; write manifest.json."""
    import time

    case, wall = Path(case), {}
    old = sorted(case.glob("processor*"))
    if old:
        raise FileExistsError(f"{old[0]} exists: execute() is for a fresh case; continue a run with --more")
    for n, cmd in enumerate(MESH):
        wall[cmd.split()[0]] = of.foam(cmd, case, f"log.mesh{n}")
    tag_view_factor_patches(case)
    install_fields(case)
    if start_from:
        of.map_fields(case, start_from, np_, REGIONS)
    cells = {}
    for r in REGIONS:
        of.foam(f"checkMesh -region {r} -constant", case, f"log.checkMesh.{r}")
        txt = (case / f"log.checkMesh.{r}").read_text(encoding="utf-8")
        cells[r] = int(re.search(r"^\s*cells:\s+(\d+)", txt, re.M).group(1))
    wall["decomposePar"] = of.foam("decomposePar -allRegions -force", case, "log.decomposePar")
    mp = f"mpirun --bind-to none -np {np_}"
    if RADIATION["on"]:
        wall["faceAgglomerate"] = of.foam(f"{mp} faceAgglomerate -region air -parallel",
                                          case, "log.faceAgglomerate")
        wall["viewFactorsGen"] = of.foam(f"{mp} viewFactorsGen -region air -parallel", case, "log.viewFactorsGen")
    t = time.time()
    wall["solver"] = of.foam(f"{mp} chtMultiRegionSimpleFoam -parallel", case, "log.solver", check=False)
    wall["solver"] = time.time() - t
    log = (case / "log.solver").read_text(encoding="utf-8", errors="replace")
    steps = len(re.findall(r"^Time = ", log, re.M))
    manifest = {
        "solver": "chtMultiRegionSimpleFoam",
        "openfoam_build": re.search(r"^Build\s*:\s*(.*)$", log, re.M).group(1).strip(),
        "cpu": next((x.split(":", 1)[1].strip() for x in Path("/proc/cpuinfo").read_text(encoding="utf-8").splitlines()
                     if x.startswith("model name")), "unknown"),
        "ranks": np_, "partition": "hierarchical", "partition_md5": of.partition_md5(case, REGIONS),
        "cells": cells, "cells_total": sum(cells.values()), "steps": steps,
        "finished": bool(re.search(r"^Finalising parallel run", log, re.M)) and "FOAM FATAL" not in log,
        "wall_s": {k: round(v, 1) for k, v in wall.items()},
        "us_per_cell_step": round(1e6 * wall["solver"] / max(steps, 1) / sum(cells.values()), 3),
        "machine_state": f"shared 8-core host, run under nice with {np_} ranks; rates are upper bounds",
        "start_from": Path(start_from).name if start_from else None,
    }
    (case / "manifest.json").write_text(json.dumps(manifest, indent=2) + "\n", encoding="utf-8")
    return manifest


def merge_restarts(segments) -> dict:
    """Merge {time: row} of each run segment, given as (start time, rows) in start order.

    A restart from time s supersedes every earlier row after s, whether or not it rewrote that time, so a
    row the restart did not reach cannot be borrowed from the older run. Rows at or before s are kept.
    """
    out: dict = {}
    for start, rows in segments:
        out = {t: v for t, v in out.items() if t <= start}
        out.update(rows)
    return out


def segment_starts(case: Path) -> list[float]:
    """Start times of the run segments of the case: the union over every time-series function object
    (postProcessing/<region>/<name>/<start>/*.dat). One timeline for the whole case, so a monitor that wrote
    no file in a restart still has that restart supersede its older rows.

    A manifest that counts more restarts than the folders show means restart output is missing: IncompleteRun.
    """
    case = Path(case)
    starts = sorted({float(f.parent.name) for f in case.glob("postProcessing/*/*/*/*.dat")
                     if re.fullmatch(r"[0-9.eE+-]+", f.parent.name)})
    man = case / "manifest.json"
    if man.is_file():
        want = json.loads(man.read_text(encoding="utf-8")).get("restarts", 0)
        if isinstance(want, int) and starts and len(starts) - 1 < want:
            raise RestartOutputMissing(f"{case.name}: manifest counts {want} restarts, the postProcessing "
                                       f"folders show {len(starts) - 1}")
    return starts


class RestartOutputMissing(RuntimeError):
    """A restart the manifest counts left no function-object output (reduce.py treats it as an incomplete run)."""


def history(case: Path, name: str) -> list[list[float]]:
    """Rows of one function object over every restart, in time order (superseded rows dropped).

    Every segment of the case (segment_starts) supersedes the older rows after its start, also when this
    monitor wrote no file in that segment: its rows after that start are then missing, not borrowed.
    """
    files = {float(f.parent.name): f for f in Path(case).glob(f"postProcessing/*/{name}/*/*.dat")}
    if not files:
        raise FileNotFoundError(f"{name} in {case}/postProcessing")
    starts = sorted(set(segment_starts(case)) | set(files))
    rows = merge_restarts((s, {r[0]: r for r in of.table(files[s])} if s in files else {}) for s in starts)
    return [rows[k] for k in sorted(rows)]


def last_row(case: Path, name: str) -> list[float]:
    return history(case, name)[-1]


def latest_time(case: Path) -> int:
    return max(int(float(d.name)) for d in (Path(case) / "processor0").iterdir() if re.fullmatch(r"[0-9.]+", d.name))


def proceed(case: Path, add: int, np_: int) -> dict:
    """Run ``add`` more iterations from the latest time (runs are split to fit the job's time slots)."""
    import time

    case = Path(case)
    end = latest_time(case) + add
    cd = case / "system/controlDict"
    txt = re.sub(r"\nendTime [^;]*;", f"\nendTime {end};", cd.read_text(encoding="utf-8"))
    txt = re.sub(r"\nwriteInterval [^;]*;", f"\nwriteInterval {end};", txt)
    cd.write_text(txt, encoding="utf-8")
    n = 1
    while (case / f"log.solver.{n}").exists():    # an unused suffix: of.foam opens its log with "w"
        n += 1
    t = time.time()
    of.foam(f"mpirun --bind-to none -np {np_} chtMultiRegionSimpleFoam -parallel", case, f"log.solver.{n}", check=False)
    dt = time.time() - t
    log = (case / f"log.solver.{n}").read_text(encoding="utf-8", errors="replace")
    m = json.loads((case / "manifest.json").read_text(encoding="utf-8"))
    steps = len(re.findall(r"^Time = ", log, re.M))
    m["steps"] += steps
    m["wall_s"]["solver"] = round(m["wall_s"]["solver"] + dt, 1)
    m["finished"] = m["finished"] and bool(re.search(r"^Finalising parallel run", log, re.M)) and "FOAM FATAL" not in log
    m["us_per_cell_step"] = round(1e6 * m["wall_s"]["solver"] / m["steps"] / m["cells_total"], 3)
    m["restarts"] = m.get("restarts", 0) + 1
    (case / "manifest.json").write_text(json.dumps(m, indent=2) + "\n", encoding="utf-8")
    return m


def suggest_h(case: Path) -> dict:
    """Outside coefficients from the wall and roof temperatures of one finished case at its final iteration.

    Accepted: a manifest with finished true and a positive whole step count, and for T_walls and T_roof a final
    row (restart timeline of history) at exactly that iteration with a positive finite temperature in K
    (validate.positive). Anything else raises ValueError: no coefficient from readings of different iterations.
    """
    man = json.loads((Path(case) / "manifest.json").read_text(encoding="utf-8"))
    steps = man.get("steps")
    if man.get("finished") is not True or isinstance(steps, bool) or not isinstance(steps, int) or steps <= 0:
        raise ValueError(f"{Path(case).name}: not a finished run (finished {man.get('finished')!r}, steps {steps!r})")
    temps = {}
    for name in ("T_walls", "T_roof"):
        row = last_row(case, name)
        if len(row) < 2 or row[0] != steps:
            raise ValueError(f"{Path(case).name}/{name}: last reading at {row[0]:g}, not the final iteration {steps}")
        temps[name] = validate.positive(name, row[1])
    tw, tr = temps["T_walls"], temps["T_roof"]
    return {"T_walls_C": tw - 273.15, "T_roof_C": tr - 273.15, "h_wall": h_vertical(tw), "h_roof": h_roof(tr)}


def main():
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("case", type=Path, nargs="?")
    ap.add_argument("--grid", choices=list(GRIDS))
    ap.add_argument("--start-from", type=Path)
    ap.add_argument("--h-wall", type=float, default=CFG["outside"]["h_wall_w_m2k"])
    ap.add_argument("--h-roof", type=float, default=CFG["outside"]["h_roof_w_m2k"])
    ap.add_argument("--end", type=int)
    ap.add_argument("--np", type=int, default=4)
    ap.add_argument("--run", action="store_true")
    ap.add_argument("--suggest-h", type=Path)
    ap.add_argument("--no-radiation", action="store_true", help="diagnostic: no radiation inside the enclosure")
    ap.add_argument("--eps-bars", type=float, help="sensitivity: bar emissivity instead of case.yaml")
    ap.add_argument("--current", type=float, help="sensitivity: bar current (A) instead of case.yaml")
    ap.add_argument("--more", type=int, help="continue an existing run by this many iterations")
    a = ap.parse_args()
    if a.suggest_h:
        print(json.dumps(suggest_h(a.suggest_h), indent=1))
        return
    if a.more:
        print(json.dumps(proceed(a.case, a.more, a.np), indent=1))
        return
    RADIATION["on"] = not a.no_radiation
    if a.eps_bars is not None:
        CFG["radiation"]["emissivity_bars"] = a.eps_bars
    if a.current is not None:
        CFG["busbars"]["current_a"] = a.current
    end = a.end or CFG["grids"]["iterations"][a.grid]
    print(json.dumps(write(a.case, a.grid, a.h_wall, a.h_roof, end, a.np), indent=1))
    if a.run:
        print(json.dumps(execute(a.case, a.np, a.start_from), indent=1))


if __name__ == "__main__":
    main()
