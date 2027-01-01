"""HT-05: conjugate heat transfer in a 700 W GPU cold plate, grid study.

Builds the case from ``docs/domains/cfd/runs/ht-05-gpu-cold-plate/case.yaml``,
runs it with OpenFOAM v2606 and compares the pressure drop with duct friction plus
entrance loss and the junction-to-inlet resistance with a hand-calculated network.
The model is half the plate; heat flows and forces below are for the half.

Only medium, fine and extra_fine decide the verdict. Other triples are diagnostic.

usage: ht05_cold_plate.py run [--grid coarse ...] [--root DIR]       (mesh, then solve)
       ht05_cold_plate.py mesh --grid extra_fine [--root DIR]          (build, mesh, checkMesh, decompose)
       ht05_cold_plate.py solve --grid extra_fine [--root DIR]         (solve a meshed case, write its manifest)
       ht05_cold_plate.py reduce [--root DIR] [--out DIR]              (default out: the results note)
"""

from __future__ import annotations

import argparse
import json
import math
import operator
from pathlib import Path

import htlib as ht
import yaml
from digitalmodel.common.validate import finite, finite_values, non_negative, non_negative_values, positive

DOC = ht.RUNS_DOC / "ht-05-gpu-cold-plate"
SOLIDS = ("die", "tim", "copper")
REGIONS = ("water", *SOLIDS)
HEAT_PATCHES = {
    "water": ("water_to_copper",),
    "die": ("bottom", "die_to_tim"),
    "tim": ("tim_to_die", "tim_to_copper"),
    "copper": ("copper_to_tim", "copper_to_water"),
}
DECIDING_GRIDS = ("medium", "fine", "extra_fine")
MONITOR_INTERVAL = 10
MM = 1e-3


def load() -> dict:
    return yaml.safe_load((DOC / "case.yaml").read_text(encoding="utf-8"))


def friction(cfg: dict) -> dict:
    """Shah and London f Re (Eq. 341) plus Steinke and Kandlikar K(inf).

    Require positive finite dimensions, flow, density and viscosity and a positive
    integer channel count. The short side defines the aspect ratio.
    """
    g, w = cfg["geometry_mm"], cfg["water"]
    width, height = positive("channel_width", g["channel_width"]), positive("fin_height", g["fin_height"])
    length = positive("length", g["length"])
    positive("channels", g["channels"])
    channels = operator.index(g["channels"])
    rho, mu = positive("rho", w["rho"]), positive("mu", w["mu"])
    a = min(width, height) / max(width, height)
    area = width * height * MM**2
    dh = 2 * area / ((width + height) * MM)
    v = positive("flow_l_min", cfg["flow_l_min"]) / 60000 / (channels * area)
    re = rho * v * dh / mu
    f_re = 24 * (1 - 1.3553 * a + 1.9467 * a**2 - 1.7012 * a**3 + 0.9564 * a**4 - 0.2537 * a**5)
    k_inf = 0.6796 + 1.2197 * a + 3.3089 * a**2 - 9.5921 * a**3 + 8.9089 * a**4 - 2.9959 * a**5
    head = 0.5 * rho * v**2
    developed = 4 * f_re / re * length * MM / dh * head
    return {"velocity_m_s": v, "reynolds": re, "dh_m": dh, "f_re": f_re, "k_inf": k_inf,
            "dp_developed_pa": developed, "dp_with_entrance_pa": developed + k_inf * head}


def strips(cfg: dict, n: dict) -> list[tuple[float, float, str, int]]:
    """(y0, y1, kind, cells) in mm across the half plate, from the middle of a fin outwards."""
    g = cfg["geometry_mm"]
    pitch, half = g["channel_width"] + g["fin_thickness"], g["fin_thickness"] / 2
    count = g["channels"] // 2
    out = [(0.0, half, "fin", n["half_fin"])]
    for i in range(count):
        y0 = i * pitch + half
        y1 = y0 + g["channel_width"]
        last = i == count - 1
        out.append((y0, y1, "channel", n["channel"]))
        out.append((y1, y1 + (half if last else 2 * half), "fin", n["half_fin"] if last else n["fin"]))
    return split_at(out, g["die"][1] / 2)


def split_at(parts: list[tuple[float, float, str, int]], edge: float) -> list[tuple[float, float, str, int]]:
    """Put a grid line on ``edge``: the strip it cuts becomes two, each rounded up to whole cells.

    The edge and increasing strip endpoints must be finite, with a positive integer cell count.
    Where the edge already lies on a grid line (coarse and medium) the mesh is unchanged; on the fine
    grid the die edge cut a channel of 9 cells in the middle of a cell, which made the die 0.2 % too wide.
    """
    edge = finite("edge", edge)
    out = []
    for y0, y1, kind, cells in parts:
        y0, y1 = finite("y0", y0), finite("y1", y1)
        if y1 <= y0:
            raise ValueError("strip endpoints must increase")
        positive("cells", cells)
        cells = operator.index(cells)
        if y0 + 1e-9 < edge < y1 - 1e-9:
            share = (edge - y0) / (y1 - y0) * cells
            out += [(y0, edge, kind, max(1, math.ceil(share - 1e-6))), (edge, y1, kind, max(1, math.ceil(cells - share - 1e-6)))]
        else:
            out.append((y0, y1, kind, cells))
    return out


def layers(cfg: dict, n: dict) -> list[tuple[str, float, int]]:
    g = cfg["geometry_mm"]
    return [("die", g["die"][2], n["die"]), ("tim", g["tim"], n["tim"]), ("base", g["base"], n["base"]),
            ("height", g["fin_height"], n["height"])]


def grade(parts: list[tuple[float, int]]) -> str:
    return "(" + " ".join(f"({size:.10g} {cells} 1)" for size, cells in parts) + ")"


def box(*corners: float) -> str:
    """boxToCell bounds in metres, opened by a hair so that cell centres decide."""
    lo, hi = corners[:3], corners[3:]
    return "(" + " ".join(f"{v * MM - 1e-7:.10g}" for v in lo) + ") (" + " ".join(f"{v * MM + 1e-7:.10g}" for v in hi) + ")"


def topo(actions: list[tuple[str, str, str, str]], kind: str = "cellSet") -> str:
    return "(" + " ".join(f"{{name {n}; type {kind}; action {a}; source {s}; {rest}}}" for n, a, s, rest in actions) + ")"


def write_mesh(case: Path, cfg: dict, n: dict) -> None:
    g, sysd = cfg["geometry_mm"], case / "system"
    ys, zs = strips(cfg, n), layers(cfg, n)
    length, width, height = g["length"], ys[-1][1], sum(t for _, t, _ in zs)
    cells = [n["x"], sum(s[3] for s in ys), sum(z[2] for z in zs)]
    corner = [f"({x} {y:.10g} {z:.10g})" for z in (0, height) for x, y in ((0, 0), (length, 0), (length, width), (0, width))]
    ht.write_dict(sysd / "blockMeshDict", {
        "scale": MM, "vertices": f"({' '.join(corner)})",
        "blocks": f"(hex (0 1 2 3 4 5 6 7) {ht._value(cells, '')} simpleGrading "
                  f"(1 {grade([(y1 - y0, c) for y0, y1, _, c in ys])} {grade([(t, c) for _, t, c in zs])}))",
        "boundary": "(front {type patch; faces ((0 4 7 3));} back {type patch; faces ((1 2 6 5));} "
                    "sym {type symmetryPlane; faces ((0 1 5 4));} side {type wall; faces ((3 7 6 2));} "
                    "bottom {type wall; faces ((0 3 2 1));} lid {type wall; faces ((4 5 6 7));} "
                    "adiabatic {type wall; faces ();})"})
    z_die, z_tim = g["die"][2], g["die"][2] + g["tim"]
    z_base = z_tim + g["base"]
    x0, x1, yd = (length - g["die"][0]) / 2, (length + g["die"][0]) / 2, g["die"][1] / 2
    ht.write_dict(sysd / "topoSetDict.void", {"actions": topo([
        ("low", "new", "boxToCell", f"box {box(0, 0, 0, length, width, z_tim)};"),
        ("low", "subtract", "boxToCell", f"box {box(x0, 0, 0, x1, yd, z_tim)};"),
        ("keep", "new", "cellToCell", "set low;"), ("keep", "invert", "cellToCell", "set low;")])})
    channels = " ".join(box(0, y0, z_base, length, y1, height) for y0, y1, kind, _ in ys if kind == "channel")
    sets = topo([("die", "new", "boxToCell", f"box {box(0, 0, 0, length, width, z_die)};"),
                 ("tim", "new", "boxToCell", f"box {box(0, 0, z_die, length, width, z_tim)};"),
                 ("water", "new", "boxToCell", f"boxes ({channels});"),
                 ("copper", "new", "boxToCell", f"box {box(0, 0, z_tim, length, width, height)};"),
                 ("copper", "subtract", "cellToCell", "set water;")])
    zones = topo([(r, "new", "setToCellZone", f"set {r};") for r in ("die", "tim", "copper", "water")], "cellZoneSet")
    ht.write_dict(sysd / "topoSetDict.zones", {"actions": sets[:-1] + " " + zones[1:]})


def functions(cfg: dict) -> dict:
    """Monitor settings for the HT-05 case, sampled every MONITOR_INTERVAL steps."""
    every = {"executeControl": "timeStep", "executeInterval": MONITOR_INTERVAL,
             "writeControl": "timeStep", "writeInterval": MONITOR_INTERVAL}

    def patch(region: str, name: str, operation: str, fields: str, **extra) -> dict:
        return {"type": "surfaceFieldValue", "libs": "(fieldFunctionObjects)", "region": region, "regionType": "patch",
                "name": name, "operation": operation, "fields": f"({fields})", "writeFields": False, **extra, **every}

    out = {
        "pIn": patch("water", "front", "areaAverage", "p_rgh"), "pOut": patch("water", "back", "areaAverage", "p_rgh"),
        "tOut": patch("water", "back", "weightedAverage", "T", weightField="phi"),
        "massOut": patch("water", "back", "sum", "phi"),
        "dieBottom": patch("die", "bottom", "areaAverage", "T"), "dieTop": patch("die", "die_to_tim", "areaAverage", "T"),
        "timTop": patch("copper", "copper_to_tim", "areaAverage", "T"),
        "wetted": patch("copper", "copper_to_water", "areaAverage", "T"),
        "dieMax": {"type": "volFieldValue", "libs": "(fieldFunctionObjects)", "region": "die", "regionType": "all",
                   "operation": "max", "fields": "(T)", "writeFields": False, **every}}
    for wall in ("water_to_copper", "lid"):
        out[f"drag_{wall}"] = {"type": "forces", "libs": "(forces)", "region": "water", "patches": f"({wall})",
                               "rho": "rho", "CofR": "(0 0 0)", **every}
    for region in REGIONS:
        out[f"heat_{region}"] = {"type": "wallHeatFlux", "libs": "(fieldFunctionObjects)", "region": region, **every}
    return out


def write_numerics(case: Path, cfg: dict) -> None:
    sysd, relax = case / "system", cfg["relaxation"]
    end = cfg["iterations"]
    ht.write_dict(sysd / "controlDict", {
        "application": cfg["solver"], "startFrom": "latestTime", "startTime": 0, "stopAt": "endTime", "endTime": end,
        "deltaT": 1, "writeControl": "timeStep", "writeInterval": cfg.get("write_interval", end), "purgeWrite": 1, "writeFormat": "ascii",
        "writePrecision": 8, "timePrecision": 8, "runTimeModifiable": False, "functions": functions(cfg)})
    ht.write_dict(sysd / "fvSchemes", {
        "ddtSchemes": {"default": "steadyState"}, "gradSchemes": {"default": "Gauss linear"},
        "divSchemes": {"default": "none"}, "laplacianSchemes": {"default": "Gauss linear corrected"},
        "interpolationSchemes": {"default": "linear"}, "snGradSchemes": {"default": "corrected"}})
    ht.write_dict(sysd / "fvSolution", {"PIMPLE": {"nOuterCorrectors": 1}})
    split = ht.decompose_dict(cfg["decomposition"])
    ht.write_dict(sysd / "decomposeParDict", split)
    base = {"ddtSchemes": {"default": "steadyState"}, "gradSchemes": {"default": "Gauss linear"}}
    tail = {"laplacianSchemes": {"default": "Gauss linear corrected"}, "interpolationSchemes": {"default": "linear"},
            "snGradSchemes": {"default": "corrected"}}
    ht.write_dict(sysd / "water/fvSchemes", base | {"divSchemes": {
        "default": "none", "div(phi,U)": "bounded Gauss linearUpwind grad(U)",
        "div(phi,h)": "bounded Gauss linearUpwind grad(h)", "div(phi,K)": "bounded Gauss linear",
        "div(((rho*nuEff)*dev2(T(grad(U)))))": "Gauss linear"}} | tail)
    ht.write_dict(sysd / "water/fvSolution", {
        "solvers": {"p_rgh": {"solver": "GAMG", "smoother": "GaussSeidel", "tolerance": 1e-9, "relTol": 0.01},
                    '"(U|h)"': {"solver": "PBiCGStab", "preconditioner": "DILU", "tolerance": 1e-10, "relTol": 0.1}},
        "SIMPLE": {"momentumPredictor": "yes", "nNonOrthogonalCorrectors": 0, "rhoMin": 900, "rhoMax": 1100},
        "relaxationFactors": {"fields": {"rho": 1, "p_rgh": relax["p_rgh"]},
                              "equations": {"U": relax["U"], "h": relax["h"]}}})
    for region in SOLIDS:
        ht.write_dict(sysd / region / "fvSchemes", base | {"divSchemes": {"default": "none"}} | tail)
        ht.write_dict(sysd / region / "fvSolution", {
            "solvers": {"h": {"solver": "PCG", "preconditioner": "DIC", "tolerance": 1e-10, "relTol": 0.01}},
            "SIMPLE": {"nNonOrthogonalCorrectors": 0}, "relaxationFactors": {"equations": {"h": 1}}})
    for region in REGIONS:
        ht.write_dict(sysd / region / "decomposeParDict", split)


def write_physics(case: Path, cfg: dict) -> None:
    con, zero, water = case / "constant", case / "0.orig", cfg["water"]
    ht.write_dict(con / "regionProperties", {"regions": f"(fluid (water) solid ({' '.join(SOLIDS)}))"})
    for folder in (con, con / "water"):
        ht.write_dict(folder / "g", {"dimensions": "[0 1 -2 0 0 0 0]", "value": "(0 0 -9.81)"},
                      "uniformDimensionedVectorField")
    ht.write_dict(con / "water/thermophysicalProperties", {
        "thermoType": {"type": "heRhoThermo", "mixture": "pureMixture", "transport": "const", "thermo": "hConst",
                       "equationOfState": "rhoConst", "specie": "specie", "energy": "sensibleEnthalpy"},
        "mixture": {"specie": {"molWeight": 18}, "equationOfState": {"rho": water["rho"]},
                    "thermodynamics": {"Cp": water["cp"], "Hf": 0},
                    "transport": {"mu": water["mu"], "Pr": water["mu"] * water["cp"] / water["k"]}}})
    ht.write_dict(con / "water/turbulenceProperties", {"simulationType": "laminar"})
    for region in REGIONS:
        ht.write_dict(con / region / "radiationProperties", {"radiation": "off", "radiationModel": "none"})
    for region, (k, rho, cp) in cfg["solids"].items():
        ht.write_dict(con / region / "thermophysicalProperties", {
            "thermoType": {"type": "heSolidThermo", "mixture": "pureMixture", "transport": "constIso",
                           "thermo": "hConst", "equationOfState": "rhoConst", "specie": "specie",
                           "energy": "sensibleEnthalpy"},
            "mixture": {"specie": {"molWeight": 50}, "transport": {"kappa": k}, "thermodynamics": {"Hf": 0, "Cp": cp},
                        "equationOfState": {"rho": rho}}})
    t0, p0 = f"uniform {cfg['inlet_c'] + 273.15}", "uniform 1e5"
    sym = {"sym": {"type": "symmetryPlane"}}
    flat, calc = {"type": "zeroGradient"}, {"type": "calculated", "value": p0}

    def coupled(side: str) -> dict:
        return {"type": "compressible::turbulentTemperatureCoupledBaffleMixed", "Tnbr": "T", "kappaMethod": side,
                "value": t0}

    solid_walls = '"(lid|side|adiabatic|water_to_.*)"'
    v = friction(cfg)["velocity_m_s"]
    ht.write_field(zero / "water/U", "vector", "[0 1 -1 0 0 0 0]", "uniform (0 0 0)", sym | {
        "front": {"type": "fixedValue", "value": f"uniform ({v:.8g} 0 0)"},
        "back": {"type": "inletOutlet", "inletValue": "uniform (0 0 0)", "value": "uniform (0 0 0)"},
        solid_walls: {"type": "noSlip"}})
    ht.write_field(zero / "water/T", "scalar", "[0 0 0 1 0 0 0]", t0, sym | {
        "front": {"type": "fixedValue", "value": t0}, "back": {"type": "inletOutlet", "inletValue": t0, "value": t0},
        '"(lid|side|adiabatic)"': flat, '"water_to_.*"': coupled("fluidThermo")})
    ht.write_field(zero / "water/p_rgh", "scalar", "[1 -1 -2 0 0 0 0]", p0, sym | {
        "back": {"type": "fixedValue", "value": p0},
        '"(front|lid|side|adiabatic|water_to_.*)"': {"type": "fixedFluxPressure", "value": p0}})
    ht.write_field(zero / "water/p", "scalar", "[1 -1 -2 0 0 0 0]", p0,
                   sym | {'"(front|back|lid|side|adiabatic|water_to_.*)"': calc})
    for region in SOLIDS:
        patches = sym | {'"(front|back|side|lid|adiabatic|bottom)"': flat, f'"{region}_to_.*"': coupled("solidThermo")}
        if region == "die":
            patches["bottom"] = {"type": "externalWallHeatFluxTemperature", "mode": "power",
                                 "Q": f"constant {cfg['power_w'] / 2}", "kappaMethod": "solidThermo", "qr": "none",
                                 "value": t0}
        ht.write_field(zero / region / "T", "scalar", "[0 0 0 1 0 0 0]", t0, patches)
        ht.write_field(zero / region / "p", "scalar", "[1 -1 -2 0 0 0 0]", p0, sym | {'".*"': calc})


def build(case: Path, cfg: dict, grid: str) -> None:
    write_mesh(case, cfg, cfg["grids"][grid])
    write_numerics(case, cfg)
    write_physics(case, cfg)
    (case / "case_setup.json").write_text(json.dumps({"grid": grid, "config": cfg}, indent=1) + "\n")


def mesh(root: Path, grid: str) -> Path:
    """Mesh an exact configured grid name under a run directory. Require every region to pass."""
    cfg = load()
    if not isinstance(grid, str) or grid not in cfg["grids"]:
        raise ValueError(f"unknown HT-05 grid: {grid!r}")
    case = root / "ht-05" / grid
    env = ht.foam_env()
    ht.fresh(case)
    build(case, cfg, grid)
    ht.sh(case, env, "blockMesh", ["blockMesh"])
    ht.sh(case, env, "topoSet.void", ["topoSet", "-dict", "system/topoSetDict.void"])
    ht.sh(case, env, "subsetMesh", ["subsetMesh", "keep", "-patch", "adiabatic", "-overwrite"])
    ht.sh(case, env, "topoSet.zones", ["topoSet", "-dict", "system/topoSetDict.zones"])
    ht.sh(case, env, "splitMeshRegions", ["splitMeshRegions", "-cellZonesOnly", "-overwrite"])
    (case / "0.orig").rename(case / "0.ready")
    ht.sh(case, env, "fields", ["cp", "-rT", "0.ready", "0"])
    for region in REGIONS:
        ht.sh(case, env, f"checkMesh.{region}", ["checkMesh", "-region", region])
        if not ht.mesh_quality(case / f"log.checkMesh.{region}")["mesh_ok"]:
            raise RuntimeError(f"checkMesh failed on {region} of {grid}")
    ht.sh(case, env, "decomposePar", ["decomposePar", "-allRegions", "-force"])
    return case


def solve(root: Path, grid: str) -> None:
    """Solve a case made by ``mesh`` on its stored partition and write its manifest."""
    cfg, env = load(), ht.foam_env()
    case, split = root / "ht-05" / grid, cfg["decomposition"]
    if not (case / "log.decomposePar").is_file():
        raise RuntimeError(f"{case} is not meshed; run the mesh action first")
    seconds = ht.solve(case, env, cfg["solver"], math.prod(split))
    cells = sum(ht.mesh_cells(case / f"log.checkMesh.{r}") for r in REGIONS)
    rec = ht.manifest(case, env, cfg["solver"], math.prod(split), split, seconds, cfg["iterations"], cells)
    print(grid, json.dumps(rec), flush=True)


def run(root: Path, grid: str) -> None:
    mesh(root, grid)
    solve(root, grid)


def monitor(case: Path, region: str, name: str, window: int, pattern: str = "*.dat") -> dict:
    """Read a named scalar, force or heat patch from a case region over two positive integer windows.

    Require finite time and scalar, first force vector or wall min, max and integral.
    Heat flow is signed in W, positive into the region.
    """
    positive("window", window)
    window = operator.index(window)
    if not isinstance(case, Path) or not isinstance(region, str) or region not in REGIONS:
        raise ValueError("expected an HT-05 case path and region")
    if not isinstance(name, str) or not name.isidentifier():
        raise ValueError("expected a monitor name")
    if not isinstance(pattern, str) or pattern not in ("*.dat", "force.dat", "wallHeatFlux.dat"):
        raise ValueError("unsupported monitor file pattern")
    wall = pattern == "wallHeatFlux.dat"
    if wall and name not in HEAT_PATCHES[region]:
        raise ValueError(f"unknown heat patch {region}/{name}")
    function = f"heat_{region}" if wall else name
    path = ht.latest(case, f"{region}/{function}", pattern)
    history = []
    for line in path.read_text(encoding="utf-8").splitlines():
        if not line.strip() or line.lstrip().startswith("#"):
            continue
        if wall:
            fields = line.split()
            if len(fields) != 5:
                raise ValueError(f"{path}: expected time, patch, min, max and integral")
            if fields.pop(1) != name:
                continue
        else:
            # The generic table reader drops text fields, which can shift a force component.
            fields = line.split(")", 1)[0].replace("(", " ").split()
            if len(fields) != (4 if pattern == "force.dat" else 2):
                raise ValueError(f"{path}: incomplete or malformed monitor row")
        try:
            sample = finite_values(name, [float(field) for field in fields])
        except ValueError as exc:
            raise ValueError(f"{path}: invalid numeric sample for {name}") from exc
        history.append((float(sample[0]), float(sample[-1 if wall else 1])))
    if not history:
        raise ValueError(f"{path}: empty monitor {name}")
    end = history[-1][0]
    times = [t for t, _ in history if t > end - 2 * window]
    if times != [end - step for step in reversed(range(0, 2 * window, MONITOR_INTERVAL))]:
        raise ValueError(f"{path}: incomplete monitor windows for {name}")
    previous = [v for t, v in history if end - 2 * window < t <= end - window]
    return ht.settled(history, window) | {"previous_mean": sum(previous) / len(previous), "last_iteration": end}


def reduce_case(case: Path, cfg: dict) -> dict:
    """Reduce a configured HT-05 case directory with matching recorded physics and grid.

    Require positive dimensions, material properties, power, flow and reference resistance,
    finite inlet temperature, positive integer counts, iterations and window, finite
    monitor samples and nonnegative drift. Only this grid's counts affect its identity.
    """
    if not isinstance(case, Path) or not isinstance(cfg, dict) or case.name not in cfg["grids"]:
        raise ValueError("expected a configured HT-05 case directory")
    setup = json.loads((case / "case_setup.json").read_text(encoding="utf-8"))
    recorded = setup.get("config") if isinstance(setup, dict) else None
    if not isinstance(recorded, dict) or setup.get("grid") != case.name:
        raise ValueError(f"{case}: case_setup.json must record grid {case.name!r}")
    # A previous run need not know about grids added later or changes to reporting.
    physics = ("solver", "power_w", "flow_l_min", "inlet_c", "geometry_mm", "water", "solids")
    for key in physics:
        if recorded.get(key) != cfg[key]:
            raise ValueError(f"{case}: case_setup.json disagrees with configured {key}")
    counts = cfg["grids"][case.name]
    if not isinstance(recorded.get("grids"), dict) or recorded["grids"].get(case.name) != counts:
        raise ValueError(f"{case}: case_setup.json disagrees with configured grid counts")
    positive("recorded power_w", recorded["power_w"])
    positive("recorded flow_l_min", recorded["flow_l_min"])
    finite("recorded inlet_c", recorded["inlet_c"])
    for config in (cfg, recorded):
        for key, count in config["grids"][case.name].items():
            positive(key, count)
            operator.index(count)
        geometry = config["geometry_mm"]
        for key, dimension in geometry.items():
            if key != "die":
                positive(key, dimension)
        operator.index(geometry["channels"])
        for key, prop in config["water"].items():
            positive(key, prop)
        for key, values in (("die dimensions", geometry["die"]), *config["solids"].items()):
            vector = finite_values(key, values)
            if vector.shape != (3,) or (vector <= 0).any():
                raise ValueError(f"{key} requires three positive values")
    win = cfg["monitor_window"]
    positive("iterations", cfg["iterations"])
    iterations = operator.index(cfg["iterations"])
    power = positive("power_w", cfg["power_w"])
    half = power / 2
    theory, g = friction(cfg), cfg["geometry_mm"]
    m = {n: monitor(case, r, n, win) for r, n in (
        ("water", "pIn"), ("water", "pOut"), ("water", "tOut"), ("water", "massOut"), ("die", "dieBottom"),
        ("die", "dieTop"), ("die", "dieMax"), ("copper", "timTop"), ("copper", "wetted"))}
    drag = {n: monitor(case, "water", n, win, "force.dat") for n in ("drag_water_to_copper", "drag_lid")}
    heat = {patch: monitor(case, region, patch, win, "wallHeatFlux.dat")
            for region, patches in HEAT_PATCHES.items() for patch in patches}
    signals = {**m, **drag, **heat}
    # The pass decision rests on the pressure difference, so settle that, not only each absolute pressure.
    dp_last, dp_prev = m["pIn"]["mean"] - m["pOut"]["mean"], m["pIn"]["previous_mean"] - m["pOut"]["previous_mean"]
    dp_drift = 100 * abs(dp_last - dp_prev) / abs(dp_last) if dp_last else math.nan
    drift = non_negative_values("drift_pct", [v["drift_pct"] for v in signals.values()] + [dp_drift])
    incomplete = {k: v["last_iteration"] for k, v in signals.items() if v["last_iteration"] != iterations}
    value = {k: finite(k, v["mean"]) for k, v in signals.items()}
    tin = finite("inlet_c", cfg["inlet_c"]) + 273.15
    dp = value["pIn"] - value["pOut"]
    carried = value["massOut"] * positive("cp", cfg["water"]["cp"]) * (value["tOut"] - tin)
    reference = positive("r_junction_to_inlet_k_w", cfg["reference"]["r_junction_to_inlet_k_w"])
    area = g["channels"] / 2 * g["channel_width"] * g["fin_height"] * MM**2
    parts = {"die": (value["dieBottom"] - value["dieTop"]) / power, "interface_layer": (value["dieTop"] - value["timTop"]) / power,
             "copper_base_and_fins": (value["timTop"] - value["wetted"]) / power, "wetted_wall_to_inlet": (value["wetted"] - tin) / power}
    total = (value["dieBottom"] - tin) / power
    return {"manifest": json.loads((case / "manifest.json").read_text()),
            "mesh": {r: ht.mesh_quality(case / f"log.checkMesh.{r}") for r in REGIONS},
            "pressure_drop_pa": dp, "pressure_drop_error_pct": 100 * (dp / theory["dp_with_entrance_pa"] - 1),
            "wall_friction_pa": sum(value[w] for w in drag) / area,
            "junction_mean_c": value["dieBottom"] - 273.15, "junction_max_c": value["dieMax"] - 273.15,
            "case_mean_c": value["dieTop"] - 273.15, "water_out_c": value["tOut"] - 273.15,
            "r_junction_to_inlet_k_w": total, "r_junction_max_to_inlet_k_w": (value["dieMax"] - tin) / power,
            "r_error_against_network_pct": 100 * (total / reference - 1),
            "resistance_parts_k_w": parts, "heat_carried_by_water_w_half": carried,
            "heat_balance_pct": 100 * abs(carried - half) / half,
            "heat_flow_w_half": {r: {p: value[p] for p in patches} for r, patches in HEAT_PATCHES.items()},
            "largest_drift_pct": float(max(drift)),
            **({"incomplete_monitors": incomplete} if incomplete else {})}


def expected_cells(cfg: dict, grid: str) -> int:
    """Cells of all four regions of a configured grid, counted from the geometry as the builder cuts it.

    Require an exact configured grid name, positive integer cell counts and a positive length.

    Fluid and copper fill every column over the base and fins; die and interface layer only the cells
    whose centres lie inside the die footprint (the builder opens its boxes by 1e-4 mm).
    """
    if not isinstance(grid, str) or grid not in cfg["grids"]:
        raise ValueError(f"unknown HT-05 grid: {grid!r}")
    n, g = dict(cfg["grids"][grid]), cfg["geometry_mm"]
    for key, count in n.items():
        positive(key, count)
        n[key] = operator.index(count)
    positive("length", g["length"])
    parts, stack = strips(cfg, n), layers(cfg, n)
    full = n["x"] * sum(s[3] for s in parts) * (n["base"] + n["height"])
    dx = g["length"] / n["x"]
    x0, x1 = (g["length"] - g["die"][0]) / 2, (g["length"] + g["die"][0]) / 2
    along = sum(x0 < (i + 0.5) * dx < x1 for i in range(n["x"]))
    across = sum(y0 + (j + 0.5) * (y1 - y0) / c < g["die"][1] / 2 + 1e-4 for y0, y1, _, c in parts for j in range(c))
    return full + along * across * (stack[0][2] + stack[1][2])


def study_grids(runs: dict) -> list[str]:
    """Select up to three finest grids by positive integer cell count, coarsest first."""
    counts = {}
    for name, run in runs.items():
        cells = run["manifest"]["cells"]
        positive("cells", cells)
        counts[name] = operator.index(cells)
    return sorted(runs, key=counts.__getitem__)[-3:]


def reduce(root: Path, dest: Path = DOC) -> None:
    """Report one or more HT-05 cases from a run directory to a results directory.

    Require positive integer counts, nonnegative times, drift, heat imbalance
    and resistance components, positive study values and finite signed errors.
    Each manifest's cell count must equal the configured grid's count.
    Only the declared, completed and settled triplet can pass.
    """
    cfg = load()
    runs = {g: reduce_case(root / "ht-05" / g, cfg) for g in cfg["grids"] if (root / "ht-05" / g / "manifest.json").is_file()}
    if not runs:
        raise ValueError(f"no HT-05 manifests in {root}")
    names = study_grids(runs)
    lim = {name: positive(name, threshold) for name, threshold in cfg["pass"].items()}
    positive("iterations", cfg["iterations"])
    iterations = operator.index(cfg["iterations"])
    settled = {}
    rows = []
    for grid, run in runs.items():
        manifest = run["manifest"]
        positive("iterations", manifest["iterations"])
        manifest["iterations"] = operator.index(manifest["iterations"])
        manifest["cells"] = operator.index(manifest["cells"])
        if manifest["cells"] != expected_cells(cfg, grid):
            raise ValueError(f"{grid}: manifest records {manifest['cells']} cells, the configured grid has "
                             f"{expected_cells(cfg, grid)}")
        drift = non_negative("largest_drift_pct", run["largest_drift_pct"])
        settled[grid] = (
            manifest["iterations"] == iterations
            and not run.get("incomplete_monitors")
            and drift < lim["drift_below_pct"]
            and all(run["mesh"][r]["mesh_ok"] is True for r in REGIONS)
        )
        rows.append([grid, manifest["cells"], non_negative("solver_wall_s", manifest["solver_wall_s"]),
                     positive("pressure_drop_pa", run["pressure_drop_pa"]),
                     finite("pressure_drop_error_pct", run["pressure_drop_error_pct"]),
                     positive("r_junction_to_inlet_k_w", run["r_junction_to_inlet_k_w"]),
                     finite("junction_max_c", run["junction_max_c"]),
                     non_negative("heat_balance_pct", run["heat_balance_pct"])])
    status = "diagnostic"
    if tuple(names) == DECIDING_GRIDS:
        status = "valid" if all(settled[g] for g in names) else "not settled"
    out = {"case": cfg["id"], "theory": friction(cfg), "grids": runs, "study_status": status}
    if len(names) == 3:
        cells = [runs[g]["manifest"]["cells"] for g in names]
        picks = {"r_junction_to_inlet": lambda r: r["r_junction_to_inlet_k_w"], "pressure_drop": lambda r: r["pressure_drop_pa"],
                 "junction_max_rise": lambda r: r["r_junction_max_to_inlet_k_w"],
                 "r_wetted_wall_to_inlet": lambda r: r["resistance_parts_k_w"]["wetted_wall_to_inlet"],
                 "r_copper": lambda r: r["resistance_parts_k_w"]["copper_base_and_fins"]}
        study = {n: ht.gci(cells, [positive(n, f(runs[g])) for g in names]) for n, f in picks.items()}
        # "fine" in the key names the finest grid of the study
        fine = runs[names[-1]]
        valid = status == "valid"
        unc = study["r_junction_to_inlet"]["uncertainty_pct"]
        out |= {"study_grids": names, "grid_study": study, "checks_on_fine_grid": {
            "grid_uncertainty_resistance": valid and unc is not None and unc <= lim["grid_uncertainty_resistance_pct"],
            "pressure_drop": valid and abs(fine["pressure_drop_error_pct"]) <= lim["pressure_drop_pct"],
            "heat_balance": valid and fine["heat_balance_pct"] <= lim["heat_balance_pct"]}}
    # Check serialisation and render the complete figure before replacing either data report.
    report = json.dumps(out, indent=1, allow_nan=False)
    dest.mkdir(parents=True, exist_ok=True)
    plot(cfg, out, dest)
    ht.write_json(dest / "results.json", out)
    ht.write_csv(dest / "summary.csv", ["grid", "cells", "wall_s", "dp_pa", "dp_error_pct", "r_ja_k_w",
                                        "junction_max_c", "heat_balance_pct"], rows)
    print(report)


def plot(cfg: dict, out: dict, dest: Path = DOC) -> None:
    """Plot a nonempty set of grids with positive counts and references and finite nonnegative results."""
    runs = out["grids"]
    if not runs:
        raise ValueError("no HT-05 grids to plot")
    names, spots = list(runs), range(len(runs))
    study_grids(runs)  # validate cell counts for all tick labels
    theory = positive("dp_with_entrance_pa", out["theory"]["dp_with_entrance_pa"])
    network = positive("r_junction_to_inlet_k_w", cfg["reference"]["r_junction_to_inlet_k_w"])
    pressures = non_negative_values("pressure_drop_pa", [r["pressure_drop_pa"] for r in runs.values()])
    labels = {"die": "Die", "interface_layer": "Interface layer", "copper_base_and_fins": "Copper base and fins",
              "wetted_wall_to_inlet": "Wetted wall to inlet water"}
    parts = {key: non_negative_values(key, [r["resistance_parts_k_w"][key] for r in runs.values()])
             for key in labels}

    import matplotlib
    matplotlib.use("Agg")
    import matplotlib.pyplot as plt

    fig, (left, right) = plt.subplots(1, 2, figsize=(11, 4.4), constrained_layout=True)
    left.plot(spots, pressures, "o-", color=ht.SERIES[0], label="CFD")
    left.axhline(theory, color=ht.TEXT, ls="--", lw=1.2, label="Duct friction + entrance loss")
    left.set_ylabel("Channel pressure drop (Pa)")
    left.set_ylim(0, None)
    left.legend(frameon=False, loc="lower right")
    floor = [0.0] * len(names)
    for color, (key, label) in zip(ht.SERIES, labels.items()):
        part = parts[key]
        right.bar(spots, part, 0.55, floor, color=color, label=label, edgecolor="white")
        floor = [a + b for a, b in zip(floor, part)]
    right.axhline(network, color=ht.TEXT, ls="--", lw=1.2, label="Hand network, total")
    right.set_ylabel("Resistance, junction to inlet (K/W)")
    right.set_ylim(0, 0.12)
    right.legend(frameon=False, fontsize=8, loc="upper left", ncols=2)
    for ax in (left, right):
        ax.set_xticks(spots, [f"{n}\n{runs[n]['manifest']['cells'] / 1e6:.2f} M cells" for n in names])
        ax.grid(axis="y", alpha=0.25)
    fig.savefig(dest / "grid_study.png", dpi=110)
    plt.close(fig)


def main() -> None:
    """Parse run directory paths and exact configured grid names before starting any case."""
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("action", choices=("run", "mesh", "solve", "reduce"))
    ap.add_argument("--grid", nargs="+", choices=list(load()["grids"]))
    ap.add_argument("--root", type=Path, default=ht.DEFAULT_RUN_ROOT)
    ap.add_argument("--out", type=Path, default=DOC, help="folder for results.json, summary.csv and the figure")
    a = ap.parse_args()
    if a.action == "reduce":
        reduce(a.root, a.out)
        return
    if a.action in ("mesh", "solve") and not a.grid:
        ap.error(f"{a.action} needs --grid (mesh starts the case afresh)")
    step = {"run": run, "mesh": mesh, "solve": solve}[a.action]
    for grid in a.grid or list(load()["grids"]):
        step(a.root, grid)


if __name__ == "__main__":
    main()
