"""HT-07: IEA Annex 20 two-dimensional ventilated room, four turbulence models on three grids.

Builds every case from ``docs/domains/cfd/runs/ht-07-annex20-room/case.yaml``,
runs it with OpenFOAM v2606 and compares it with the laser-Doppler data. The
data file is not copied into the repository: download it from the address in
the YAML to ``<root>/ref/annex20-2d-measurements.xls``; its checksum is tested.

usage: ht07_annex20_room.py run [--model NAME ...] [--grid NAME ...] [--root DIR]
       ht07_annex20_room.py extend --more 8000 [--heavy] [--model NAME ...] [--grid NAME ...]
       ht07_annex20_room.py reduce [--root DIR]      (needs xlrd)
"""

from __future__ import annotations

import argparse
import hashlib
import json
import math
import re
import shutil
from pathlib import Path

import htlib as ht
import yaml

DOC = ht.RUNS_DOC / "ht-07-annex20-room"
C_MU = 0.09
LINES = ("x=H", "x=2H", "ceiling", "floor")


def load() -> dict:
    return yaml.safe_load((DOC / "case.yaml").read_text(encoding="utf-8"))


def sections(spec: list, factor: float) -> list[tuple[float, int, float]]:
    return [(length, n if n == 1 else round(n * factor), ratio) for length, n, ratio in spec]


def grading(parts: list[tuple[float, int, float]]) -> str:
    if len(parts) == 1:
        return f"{parts[0][2]}"
    return "(" + " ".join(f"({a} {n} {r})" for a, n, r in parts) + ")"


def mesh_dict(cfg: dict, mesh: str, factor: float) -> tuple[dict, int]:
    """Three blocks stacked in y, so that both openings are whole patches."""
    geo = cfg["geometry_m"]
    sx, sy = (sections(cfg["meshes"][mesh][a], factor) for a in "xy")
    levels = [0.0, geo["outlet_slot"], geo["height"] - geo["inlet_slot"], geo["height"]]
    bands: list[list] = [[], [], []]
    y = 0.0
    for part in sy:
        middle = y + part[0] / 2
        bands[sum(middle > lv for lv in levels[1:3])].append(part)
        y += part[0]
    for band, lo, hi in zip(bands, levels, levels[1:]):
        if abs(sum(p[0] for p in band) - (hi - lo)) > 1e-9:
            raise ValueError("a mesh section crosses the edge of an opening")
    verts = [f"({x} {y} {z})" for z in (0, 0.1) for y in levels for x in (0, geo["length"])]
    blocks, nx = [], sum(p[1] for p in sx)
    for i, band in enumerate(bands):
        a, b = 2 * i, 2 * i + 2
        blocks.append(f"hex ({a} {a + 1} {b + 1} {b} {a + 8} {a + 9} {b + 9} {b + 8}) "
                      f"({nx} {sum(p[1] for p in band)} 1) simpleGrading ({grading(sx)} {grading(band)} 1)")

    def left(i):
        return f"({2 * i} {2 * i + 8} {2 * i + 10} {2 * i + 2})"

    def right(i):
        return f"({2 * i + 1} {2 * i + 3} {2 * i + 11} {2 * i + 9})"

    faces = {"inlet": ("patch", left(2)), "outlet": ("patch", right(0)), "floor": ("wall", "(0 1 9 8)"),
             "ceiling": ("wall", "(6 14 15 7)"), "walls": ("wall", f"{left(0)} {left(1)} {right(1)} {right(2)}")}
    boundary = " ".join(f"{n} {{type {t}; faces ({f});}}" for n, (t, f) in faces.items())
    body = {"scale": 1, "vertices": f"({' '.join(verts)})", "blocks": f"({' '.join(blocks)})",
            "defaultPatch": {"name": "sides", "type": "empty"}, "boundary": f"({boundary})"}
    return body, nx * sum(p[1] for p in sy)


def write_solution(case: Path, relax: dict) -> None:
    ht.write_dict(case / "system/fvSolution", {
        "solvers": {"p_rgh": {"solver": "GAMG", "tolerance": 1e-10, "relTol": 0.01, "smoother": "DICGaussSeidel",
                              "maxIter": 50},
                    '"(U|h|k|epsilon|omega|R)"': {"solver": "PBiCGStab", "preconditioner": "DILU",
                                                  "tolerance": 1e-11, "relTol": 0.05}},
        "SIMPLE": {"momentumPredictor": "yes", "nNonOrthogonalCorrectors": 0, "rhoMin": 1.1, "rhoMax": 1.3},
        "relaxationFactors": {"fields": {"rho": 1.0, "p_rgh": relax["p_rgh"]},
                              "equations": {"U": relax["U"], "h": 0.9, "R": relax["R"],
                                            '"(k|epsilon|omega)"': relax["turbulence"]}}})


def build(case: Path, cfg: dict, model: str, grid: str) -> None:
    geo, inlet, air = cfg["geometry_m"], cfg["inlet"], cfg["air"]
    spec = cfg["models"][model]
    relax = spec.get("relaxation", cfg["relaxation"])
    ras, resolved = spec["ras"], spec["mesh"] == "wall_resolved"
    sysd, con, zero = case / "system", case / "constant", case / "0"
    u0, height, slot = inlet["velocity_m_s"], geo["height"], geo["inlet_slot"]
    k0 = 1.5 * (inlet["turbulence_intensity"] * u0) ** 2
    eps0 = k0**1.5 / (inlet["length_scale_over_slot"] * slot)  # Nielsen (1990) eqs 5 to 7
    ht.write_dict(sysd / "blockMeshDict", mesh_dict(cfg, spec["mesh"], cfg["refinement"][grid])[0])
    ht.write_dict(sysd / "decomposeParDict", ht.decompose_dict(cfg["decomposition"]))
    lim = "bounded Gauss limitedLinear 1"
    ht.write_dict(sysd / "fvSchemes", {
        "ddtSchemes": {"default": "steadyState"}, "gradSchemes": {"default": "Gauss linear"},
        "divSchemes": {"default": "none", "div(phi,U)": "bounded Gauss linearUpwind grad(U)", "div(phi,K)": lim,
                       "div(phi,h)": lim, "div(phi,k)": lim, "div(phi,epsilon)": lim, "div(phi,omega)": lim,
                       "div(phi,R)": lim, "div((rho*R))": "Gauss linear", "div(R)": "Gauss linear",
                       "div(((rho*(thermo:mu|rho))*dev2(T(grad(U)))))": "Gauss linear",
                       "div(((rho*nuEff)*dev2(T(grad(U)))))": "Gauss linear"},
        "laplacianSchemes": {"default": "Gauss linear orthogonal"}, "interpolationSchemes": {"default": "linear"},
        "snGradSchemes": {"default": "orthogonal"}, "wallDist": {"method": "meshWave"}})
    write_solution(case, relax)
    z, tiny, length = 0.05, 1e-6, geo["length"]
    ends = {"x1H": ([height, tiny, z], [height, height - tiny, z], "y"),
            "x2H": ([2 * height, tiny, z], [2 * height, height - tiny, z], "y"),
            "ceiling": ([tiny, height - slot / 2, z], [length - tiny, height - slot / 2, z], "x"),
            "floor": ([tiny, slot / 2, z], [length - tiny, slot / 2, z], "x")}
    sets = {n: {"type": "uniform", "axis": ax, "start": a, "end": b, "nPoints": 901} for n, (a, b, ax) in ends.items()}
    every = {"executeControl": "timeStep", "executeInterval": 10, "writeControl": "timeStep", "writeInterval": 10}
    probes = f"(({height} {height - slot / 2} {z}) ({2 * height} {height - slot / 2} {z}) " \
             f"({height} {slot / 2} {z}) ({2 * height} {slot / 2} {z}))"

    def flux(patch: str) -> dict:
        return {"type": "surfaceFieldValue", "libs": "(fieldFunctionObjects)", "regionType": "patch", "name": patch,
                "operation": "sum", "fields": "(phi)", "writeFields": False, **every}

    def drag(patch: str) -> dict:
        return {"type": "forces", "libs": "(forces)", "patches": f"({patch})", "rho": "rho", "CofR": "(0 0 0)",
                **every}

    end = cfg["iterations"]
    ht.write_dict(sysd / "controlDict", {
        "application": cfg["solver"], "startFrom": "latestTime", "startTime": 0, "stopAt": "endTime", "endTime": end,
        "deltaT": 1, "writeControl": "timeStep", "writeInterval": end, "purgeWrite": 1, "writeFormat": "ascii",
        "writePrecision": 8, "timePrecision": 8, "runTimeModifiable": False,
        "functions": {
            "probes1": {"type": "probes", "libs": "(sampling)", "fields": "(U)", "probeLocations": probes, **every},
            "rangeT": {"type": "fieldMinMax", "libs": "(fieldFunctionObjects)", "fields": "(T)", "mode": "magnitude",
                       "location": False, **every},
            "fluxIn": flux("inlet"), "fluxOut": flux("outlet"),
            "forceCeiling": drag("ceiling"), "forceFloor": drag("floor"),
            "yPlus1": {"type": "yPlus", "libs": "(fieldFunctionObjects)", "executeControl": "writeTime",
                       "writeControl": "writeTime"},
            "turb1": {"type": "turbulenceFields", "libs": "(fieldFunctionObjects)", "fields": "(k)",
                      "executeControl": "writeTime", "writeControl": "none"},
            "profiles1": {"type": "sets", "libs": "(sampling)", "interpolationScheme": "cellPoint",
                          "setFormat": "raw", "fields": "(U k)", "writeControl": "writeTime", "sets": sets}}})
    # Case 2D1 is isothermal and leaves buoyancy out (Nielsen 1990), so gravity and expansion are zero.
    # The limits only stop start-up velocity spikes from upsetting the energy equation.
    t_in = inlet["temperature_k"]
    ht.write_dict(sysd / "fvOptions", {"limitT": {"type": "limitTemperature", "active": "yes", "selectionMode": "all",
                                                  "min": t_in - 2, "max": t_in + 2}})
    ht.write_dict(con / "g", {"dimensions": "[0 1 -2 0 0 0 0]", "value": "(0 0 0)"},
                  "uniformDimensionedVectorField")
    ht.write_dict(con / "turbulenceProperties", {"simulationType": "RAS", "RAS": {
        "RASModel": ras, "turbulence": "on", "printCoeffs": "on"}})
    ht.write_dict(con / "thermophysicalProperties", {
        "thermoType": {"type": "heRhoThermo", "mixture": "pureMixture", "transport": "const", "thermo": "hConst",
                       "equationOfState": "Boussinesq", "specie": "specie", "energy": "sensibleEnthalpy"},
        "mixture": {"specie": {"molWeight": air["mol_weight"]},
                    "equationOfState": {"rho0": air["rho"], "T0": inlet["temperature_k"], "beta": 0},
                    "thermodynamics": {"Cp": air["cp"], "Hf": 0},
                    "transport": {"mu": air["rho"] * air["nu"], "Pr": air["pr"]}}})
    solid = '"(floor|ceiling|walls)"'
    sides = {"sides": {"type": "empty"}}

    def put(name: str, kind: str, dims: str, value: str, wall: dict, outlet: dict | None = None,
            entry: dict | None = None, start: str | None = None) -> None:
        ht.write_field(zero / name, kind, dims, start or value, {
            "inlet": entry or {"type": "fixedValue", "value": value},
            "outlet": outlet or {"type": "inletOutlet", "inletValue": value, "value": value}, solid: wall, **sides})

    calc = {"type": "calculated", "value": "uniform 0"}
    p0 = f"uniform {air['pressure_pa']}"
    t0 = f"uniform {inlet['temperature_k']}"
    put("T", "scalar", "[0 0 0 1 0 0 0]", t0, {"type": "zeroGradient"})
    still = {"type": "pressureInletOutletVelocity", "value": "uniform (0 0 0)"}
    put("U", "vector", "[0 1 -1 0 0 0 0]", f"uniform ({u0} 0 0)", {"type": "noSlip"}, still, start="uniform (0 0 0)")
    pc = {"type": "calculated", "value": p0}
    put("p", "scalar", "[1 -1 -2 0 0 0 0]", p0, pc, pc, pc)
    pf = {"type": "fixedFluxPressure", "value": p0}
    put("p_rgh", "scalar", "[1 -1 -2 0 0 0 0]", p0, pf, {"type": "fixedValue", "value": p0}, pf)
    k = f"uniform {k0:.8g}"
    eps, omega = f"uniform {eps0:.8g}", f"uniform {eps0 / (C_MU * k0):.8g}"
    wall_k = {"type": "fixedValue", "value": "uniform 1e-12"} if resolved else {"type": "kqRWallFunction", "value": k}
    put("k", "scalar", "[0 2 -2 0 0 0 0]", k, wall_k)
    if ras == "kOmegaSST":
        put("omega", "scalar", "[0 0 -1 0 0 0 0]", omega, {"type": "omegaWallFunction", "value": omega})
    else:
        put("epsilon", "scalar", "[0 2 -3 0 0 0 0]", eps, {"type": "epsilonWallFunction", "value": eps})
    if ras in ("SSG", "LRR"):
        r = 2 * k0 / 3
        rr = f"uniform ({r:.8g} 0 0 {r:.8g} 0 {r:.8g})"
        put("R", "symmTensor", "[0 2 -2 0 0 0 0]", rr, {"type": "kqRWallFunction", "value": rr})
    nut_wall = "nutLowReWallFunction" if resolved else "nutkWallFunction"
    put("nut", "scalar", "[0 2 -1 0 0 0 0]", "uniform 0", {"type": nut_wall, "value": "uniform 0"}, calc, calc)
    put("alphat", "scalar", "[1 -1 -1 0 0 0 0]", "uniform 0",
        {"type": "compressible::alphatWallFunction", "Prt": 0.85, "value": "uniform 0"}, calc, calc)
    (case / "case_setup.json").write_text(json.dumps({"model": model, "grid": grid, "k0": k0, "epsilon0": eps0,
                                                      "config": cfg}, indent=1) + "\n")


def warm_start(case: Path, source: Path, reynolds_stress: bool) -> None:
    """Start from the last fields of another model on the same mesh; the Reynolds stress starts isotropic."""
    if (case / "system/blockMeshDict").read_bytes() != (source / "system/blockMeshDict").read_bytes():
        raise ValueError(f"{source.name} has another mesh")
    last = max((p for p in source.iterdir() if p.name.isdigit() and p.name != "0"), key=lambda p: int(p.name))
    for name in ("U", "p", "p_rgh", "k", "epsilon", "nut", "alphat", "T"):
        shutil.copy(last / name, case / "0" / name)
    if reynolds_stress:
        text = (last / "k").read_text()
        head = re.search(r"internalField\s+nonuniform\s+List<scalar>\s*(\d+)\s*\(", text)
        values = text[head.end():].split(None, int(head.group(1)))[:int(head.group(1))]
        rows = "\n".join(f"({v} 0 0 {v} 0 {v})" for v in (f"{float(k) * 2 / 3:.6g}" for k in values))
        path = case / "0/R"
        path.write_text(re.sub(r"internalField [^;]+;", lambda _: "internalField nonuniform List<symmTensor> "
                               f"{len(values)}\n(\n{rows}\n);", path.read_text(), count=1))


def run(root: Path, model: str, grid: str) -> None:
    cfg, env = load(), ht.foam_env()
    case = root / "ht-07" / f"{model}_{grid}"
    ht.fresh(case)
    build(case, cfg, model, grid)
    split = cfg["decomposition"]
    ht.sh(case, env, "blockMesh", ["blockMesh"])
    ht.sh(case, env, "checkMesh", ["checkMesh"])
    source = cfg["models"][model].get("start_from")
    if source:
        warm_start(case, root / "ht-07" / f"{source}_{grid}", cfg["models"][model]["ras"] in ("SSG", "LRR"))
    ht.sh(case, env, "decomposePar", ["decomposePar", "-force"])
    seconds = ht.solve(case, env, cfg["solver"], math.prod(split))
    ht.sh(case, env, "reconstructPar", ["reconstructPar", "-latestTime"])
    rec = ht.manifest(case, env, cfg["solver"], math.prod(split), split, seconds, cfg["iterations"],
                      ht.mesh_cells(case / "log.checkMesh"))
    print(model, grid, json.dumps(rec), flush=True)


def measurements(root: Path, cfg: dict) -> dict[str, list[tuple[float, float, float]]]:
    """(position over H, mean over u0, rms over u0). Vertical positions are distances below the ceiling."""
    import xlrd

    path = root / "ref" / "annex20-2d-measurements.xls"
    if hashlib.sha256(path.read_bytes()).hexdigest() != cfg["reference"]["sha256"]:
        raise RuntimeError("the measurement file is not the one this study used")
    sheet = xlrd.open_workbook(path).sheet_by_index(0)

    def block(first: int, last: int, col: int) -> list[tuple[float, float, float]]:
        return [tuple(sheet.cell_value(r, col + i) for i in range(3)) for r in range(first, last + 1)]

    return {"x=H": block(11, 35, 1), "x=2H": block(11, 35, 5), "ceiling": block(42, 69, 1), "floor": block(42, 69, 5)}


def profile(case: Path, cfg: dict, line: str) -> dict[str, list[float]]:
    """CFD line in the coordinates of the data: s over H, u over u0, and u rms over u0 from k."""
    name = {"x=H": "x1H", "x=2H": "x2H"}.get(line, line)
    rows = ht.read_table(ht.latest(case, "profiles1", f"{name}_*.xy"))
    fields = ht.latest(case, "profiles1", f"{name}_*.xy").stem.split("_")[1:]
    iu, ik = (2, 1) if fields.index("U") else (1, 4)
    h, u0 = cfg["geometry_m"]["height"], cfg["inlet"]["velocity_m_s"]
    vertical = line.startswith("x")
    out = sorted((1 - r[0] / h if vertical else r[0] / h, r[iu] / u0, math.sqrt(max(r[ik], 0) / 1.2) / u0) for r in rows)
    return dict(zip(("s", "u", "rms"), map(list, zip(*out))))


def compare(prof: dict, data: list, band: float) -> dict:
    err = [100 * (ht.interp(s, prof["s"], prof["u"]) - u) for s, u, _ in data]
    rms = [100 * (ht.interp(s, prof["s"], prof["rms"]) - r) for s, _, r in data]
    return {"points": len(err), "within_band_pct": 100 * sum(abs(e) <= band for e in err) / len(err),
            "mean_abs_error_pct_u0": sum(map(abs, err)) / len(err), "max_abs_error_pct_u0": max(map(abs, err)),
            "bias_pct_u0": sum(err) / len(err), "rms_fluctuation_mean_abs_error_pct_u0": sum(map(abs, rms)) / len(rms)}


def sign_changes(prof: dict) -> list[float]:
    """Where the near-floor and near-ceiling lines change sign (positions over H)."""
    s, u = prof["s"], prof["u"]
    return [round(s[i], 3) for i in range(1, len(s)) if u[i - 1] * u[i] < 0]


def reduce_case(case: Path, cfg: dict, data: dict) -> tuple[dict, dict]:
    window = cfg["monitor_window"]
    profs = {ln: profile(case, cfg, ln) for ln in LINES}
    table = ht.read_table(ht.latest(case, "probes1", "U"))
    names = ("jet_x1H", "jet_x2H", "floor_x1H", "floor_x2H")
    settling = {n: ht.settled([(r[0], r[1 + 3 * i]) for r in table], window) for i, n in enumerate(names)}
    for n in ("Ceiling", "Floor"):
        rows = ht.read_table(ht.latest(case, f"force{n}", "force.dat"))
        settling[f"drag_{n.lower()}_n"] = ht.settled([(r[0], r[1]) for r in rows], window)
    flux = [ht.read_table(ht.latest(case, f, "surfaceFieldValue.dat"))[-1][1] for f in ("fluxIn", "fluxOut")]
    yplus = {}
    for line in ht.latest(case, "yPlus1", "yPlus.dat").read_text().splitlines():
        if not line.startswith("#"):
            _, patch, _, top, mean = line.split()
            yplus[patch] = {"max": float(top), "mean": float(mean)}
    band = cfg["pass"]["band_of_supply_velocity_pct"]
    lines = {ln: compare(profs[ln], data[ln], band) for ln in LINES}
    n1, n2 = lines["x=H"]["points"], lines["x=2H"]["points"]
    share = (lines["x=H"]["within_band_pct"] * n1 + lines["x=2H"]["within_band_pct"] * n2) / (n1 + n2)
    t_low, t_high = ht.read_table(ht.latest(case, "rangeT", "fieldMinMax.dat"))[-1][-2:]
    return {"manifest": json.loads((case / "manifest.json").read_text()), "temperature_range_k": [t_low, t_high],
            "mesh": ht.mesh_quality(case / "log.checkMesh"),
            "y_plus": yplus, "mass_balance_pct": 100 * abs(sum(flux)) / abs(flux[0]), "settling": settling,
            "residuals": ht.final_residuals(case / f"log.{cfg['solver']}"), "lines": lines,
            "two_sections_within_band_pct": share,
            "peak_return_flow_x2H": min(profs["x=2H"]["u"]), "sign_changes": {
                ln: sign_changes(profs[ln]) for ln in ("ceiling", "floor")}}, profs


def reduce(root: Path) -> None:
    cfg = load()
    data = measurements(root, cfg)
    results, profs = {}, {}
    for model in cfg["models"]:
        for grid in cfg["refinement"]:
            case = root / "ht-07" / f"{model}_{grid}"
            if (case / "manifest.json").is_file():
                results[f"{model}/{grid}"], profs[model, grid] = reduce_case(case, cfg, data)
    study = {}
    for model in cfg["models"]:
        rows = [results[f"{model}/{g}"] for g in cfg["refinement"] if f"{model}/{g}" in results]
        if len(rows) == 3:
            cells = [r["manifest"]["cells"] for r in rows]
            study[model] = {name: ht.gci(cells, [pick(r) for r in rows], dim=2) for name, pick in {
                "jet_x2H": lambda r: r["settling"]["jet_x2H"]["mean"],
                "floor_x2H": lambda r: r["settling"]["floor_x2H"]["mean"],
                "drag_ceiling": lambda r: r["settling"]["drag_ceiling_n"]["mean"],
                "drag_floor": lambda r: r["settling"]["drag_floor_n"]["mean"]}.items()}
    ht.write_json(DOC / "results.json", {"case": cfg["id"], "runs": results, "grid_study": study,
                                         "pass_criteria": cfg["pass"]})
    ht.write_csv(DOC / "profiles.csv", ["model", "grid", "line", "position_over_H", "u_over_u0", "urms_over_u0"],
                 [[m, g, ln, p[ln]["s"][i], p[ln]["u"][i], p[ln]["rms"][i]]
                  for (m, g), p in profs.items() for ln in LINES for i in range(0, 901, 18)])
    plot(cfg, profs, data)
    for name, r in results.items():
        print(f"{name:26s} cells {r['manifest']['cells']:7d} {r['manifest']['solver_wall_s']:6.0f} s "
              f"two sections {r['two_sections_within_band_pct']:5.1f} %  "
              + "  ".join(f"{ln} {v['within_band_pct']:5.1f}/{v['mean_abs_error_pct_u0']:4.1f}" for ln, v in r["lines"].items())
              + f"  drift {max(v['drift_pct'] for v in r['settling'].values()):.3g} %"
              + f"  range {max(v['half_range_pct'] for v in r['settling'].values()):.3g} % y+ {r['y_plus']['ceiling']['mean']:.2g}")


def plot(cfg: dict, profs: dict, data: dict) -> None:
    import matplotlib
    matplotlib.use("Agg")
    import matplotlib.pyplot as plt

    titles = {"x=H": "One room height from the inlet", "x=2H": "Two room heights from the inlet",
              "ceiling": "Line through the supply slot", "floor": "Line near the floor"}
    fig, axes = plt.subplots(2, 2, figsize=(12, 9), constrained_layout=True)
    for ax, line in zip(axes.flat, LINES):
        vertical = line.startswith("x")
        for color, model in zip(ht.SERIES, cfg["models"]):
            grid = next((g for g in reversed(list(cfg["refinement"])) if (model, g) in profs), None)
            if grid:
                p = profs[model, grid][line]
                xy = (p["u"], [1 - s for s in p["s"]]) if vertical else (p["s"], p["u"])
                ax.plot(*xy, color=color, lw=1.7, label=f"{model}, {grid} grid")
        s, u = [d[0] for d in data[line]], [d[1] for d in data[line]]
        xy = (u, [1 - v for v in s]) if vertical else (s, u)
        ax.plot(*xy, "o", ms=4, mfc="none", color=ht.TEXT, label="Measured")
        ax.set_title(titles[line], fontsize=10)
        ax.grid(alpha=0.25)
        velocity, place = "Velocity along the room / supply velocity", "Height / room height"
        ax.set_xlabel(velocity if vertical else "Distance from the inlet wall / room height")
        ax.set_ylabel(place if vertical else velocity)
    axes[0][0].legend(frameon=False, fontsize=8)
    fig.savefig(DOC / "profiles.png", dpi=110)
    plt.close(fig)


def main() -> None:
    cfg = load()
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("action", choices=("run", "extend", "reduce"))
    ap.add_argument("--more", type=int, default=8000, help="extra iterations for extend")
    ap.add_argument("--heavy", action="store_true", help="extend with heavy_relaxation, to damp ripples")
    ap.add_argument("--model", nargs="+", default=list(cfg["models"]), choices=list(cfg["models"]))
    ap.add_argument("--grid", nargs="+", default=list(cfg["refinement"]), choices=list(cfg["refinement"]))
    ap.add_argument("--root", type=Path, default=ht.DEFAULT_RUN_ROOT)
    a = ap.parse_args()
    if a.action == "reduce":
        reduce(a.root)
        return
    for grid in a.grid:
        for model in a.model:
            if a.action == "extend":
                case = a.root / "ht-07" / f"{model}_{grid}"
                if a.heavy:
                    write_solution(case, cfg["heavy_relaxation"])
                rec = ht.extend(case, ht.foam_env(), a.more)
                print(model, grid, json.dumps(rec), flush=True)
            else:
                run(a.root, model, grid)


if __name__ == "__main__":
    main()
