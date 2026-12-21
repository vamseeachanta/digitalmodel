"""HT-01: turbulent natural convection in a tall air cavity, three grids.

Builds the case from ``docs/domains/cfd/runs/ht-01-tall-cavity/case.yaml``,
runs it with OpenFOAM v2606 and compares it with the Betts and Bokhari
measurements, which are read from the OpenFOAM installation.

usage: ht01_tall_cavity.py run [--grid coarse ...] [--model kOmegaSST] [--root DIR]
       ht01_tall_cavity.py reduce [--root DIR]
"""

from __future__ import annotations

import argparse
import json
import math
from pathlib import Path

import htlib as ht
import yaml

DOC = ht.RUNS_DOC / "ht-01-tall-cavity"
WALLS = ("hot", "cold", "topAndBottom", "frontAndBack")
DATA = "tutorials/heatTransfer/buoyantSimpleFoam/buoyantCavity/validation/exptData"


def load() -> dict:
    return yaml.safe_load((DOC / "case.yaml").read_text(encoding="utf-8"))


def both_ends(ratio: float) -> str:
    """blockMesh grading refined towards both ends; ratio is middle cell over end cell."""
    return f"((0.5 0.5 {ratio}) (0.5 0.5 {1 / ratio:.10g}))"


def rayleigh(cfg: dict) -> float:
    g, a, t = cfg["geometry_m"], cfg["air"], cfg["walls_k"]
    mean = 0.5 * (t["hot"] + t["cold"])
    nu = a["mu"] * 8314.46 / a["mol_weight"] * mean / a["pressure_pa"]
    return 9.81 / mean * (t["hot"] - t["cold"]) * g["width"] ** 3 * a["pr"] / nu**2


def conductivity(cfg: dict) -> float:
    return cfg["air"]["mu"] * cfg["air"]["cp"] / cfg["air"]["pr"]


def build(case: Path, cfg: dict, grid: str, model: str) -> None:
    geo, walls, air, turb = cfg["geometry_m"], cfg["walls_k"], cfg["air"], cfg["turbulence"]
    w, h, d = geo["width"], geo["height"], geo["depth"] / 2
    ratio = cfg["middle_to_wall_cell_ratio"]
    sysd, con, zero = case / "system", case / "constant", case / "0"
    n = cfg["grids"][grid]
    grading = " ".join(both_ends(ratio[k]) for k in ("width", "height", "depth"))
    ht.write_dict(sysd / "blockMeshDict", {
        "scale": 1,
        "vertices": f"((0 0 {-d}) ({w} 0 {-d}) ({w} {h} {-d}) (0 {h} {-d}) "
                    f"(0 0 {d}) ({w} 0 {d}) ({w} {h} {d}) (0 {h} {d}))",
        "blocks": f"(hex (0 1 2 3 4 5 6 7) {ht._value(n, '')} simpleGrading ({grading}))",
        "boundary": "(frontAndBack {type wall; faces ((0 3 2 1) (4 5 6 7));} "
                    "topAndBottom {type wall; faces ((0 1 5 4) (3 7 6 2));} "
                    "hot {type wall; faces ((1 2 6 5));} cold {type wall; faces ((0 4 7 3));})"})
    ht.write_dict(sysd / "decomposeParDict", ht.decompose_dict(cfg["decomposition"]))
    ht.write_dict(sysd / "fvSchemes", {
        "ddtSchemes": {"default": "steadyState"}, "gradSchemes": {"default": "Gauss linear"},
        "divSchemes": {"default": "none", "div(phi,U)": "bounded Gauss linearUpwind grad(U)",
                       "div(phi,K)": "bounded Gauss limitedLinear 1", "div(phi,h)": "bounded Gauss limitedLinear 1",
                       "div(phi,k)": "bounded Gauss limitedLinear 1", "div(phi,omega)": "bounded Gauss limitedLinear 1",
                       "div(phi,epsilon)": "bounded Gauss limitedLinear 1",
                       "div(phi,phit)": "bounded Gauss limitedLinear 1",
                       "div(phi,gammaInt)": "bounded Gauss limitedLinear 1",
                       "div(phi,ReThetat)": "bounded Gauss limitedLinear 1",
                       "div(((rho*nuEff)*dev2(T(grad(U)))))": "Gauss linear"},
        "laplacianSchemes": {"default": "Gauss linear orthogonal"}, "interpolationSchemes": {"default": "linear"},
        "snGradSchemes": {"default": "orthogonal"}, "wallDist": {"method": "meshWave"}})
    relax = cfg["relaxation"]
    ht.write_dict(sysd / "fvSolution", {
        "solvers": {"p_rgh": {"solver": "GAMG", "tolerance": 1e-9, "relTol": 0.01, "smoother": "DICGaussSeidel"},
                    "f": {"solver": "PCG", "preconditioner": "DIC", "tolerance": 1e-10, "relTol": 0.1},
                    '"(U|h|k|omega|epsilon|phit|gammaInt|ReThetat)"': {"solver": "PBiCGStab", "preconditioner": "DILU", "tolerance": 1e-10,
                                        "relTol": 0.1}},
        "SIMPLE": {"momentumPredictor": "no", "nNonOrthogonalCorrectors": 0, "pRefCell": 0, "pRefValue": 0},
        "relaxationFactors": {"fields": {"rho": 1.0, "p_rgh": relax["p_rgh"]},
                              "equations": {"U": relax["U"], "h": relax["h"], '"(k|omega|epsilon|phit|f|gammaInt|ReThetat)"': relax["turbulence"]}}})
    probes = " ".join(f"({x * w:.6g} {h / 2} 0)" for x in (0.05, 0.1, 0.5, 0.9, 0.95))
    lines = {f"y{f}": {"type": "uniform", "axis": "x", "start": [1e-6, f * h + 1e-6, 1e-6],
                       "end": [w - 1e-6, f * h + 1e-6, 1e-6], "nPoints": 400} for f in cfg["heights"]}
    end = cfg["iterations"]
    every = {"executeControl": "timeStep", "executeInterval": 10, "writeControl": "timeStep", "writeInterval": 10}
    ht.write_dict(sysd / "controlDict", {
        "application": cfg["solver"], "startFrom": "latestTime", "startTime": 0, "stopAt": "endTime", "endTime": end,
        "deltaT": 1, "writeControl": "timeStep", "writeInterval": end, "purgeWrite": 1, "writeFormat": "ascii",
        "writePrecision": 8, "timePrecision": 8, "runTimeModifiable": False,
        "functions": {
            "wallHeatFlux1": {"type": "wallHeatFlux", "libs": "(fieldFunctionObjects)", **every},
            "probes1": {"type": "probes", "libs": "(sampling)", "fields": "(T U)", "probeLocations": f"({probes})",
                        **every},
            "volAverage1": {"type": "volFieldValue", "libs": "(fieldFunctionObjects)", "regionType": "all",
                            "operation": "volAverage", "fields": "(k T)", "writeFields": False, **every},
            "yPlus1": {"type": "yPlus", "libs": "(fieldFunctionObjects)", "executeControl": "writeTime",
                       "writeControl": "writeTime"},
            "profiles1": {"type": "sets", "libs": "(sampling)", "interpolationScheme": "cellPointFace",
                          "setFormat": "raw", "fields": "(T U k)", "writeControl": "writeTime", "sets": lines}}})
    ht.write_dict(con / "g", {"dimensions": "[0 1 -2 0 0 0 0]", "value": "(0 -9.81 0)"},
                  "uniformDimensionedVectorField")
    ht.write_dict(con / "turbulenceProperties", {"simulationType": "RAS", "RAS": {
        "RASModel": model, "turbulence": "on", "printCoeffs": "on"}})
    ht.write_dict(con / "thermophysicalProperties", {
        "thermoType": {"type": "heRhoThermo", "mixture": "pureMixture", "transport": "const", "thermo": "hConst",
                       "equationOfState": "perfectGas", "specie": "specie", "energy": "sensibleEnthalpy"},
        "mixture": {"specie": {"molWeight": air["mol_weight"]}, "thermodynamics": {"Cp": air["cp"], "Hf": 0},
                    "transport": {"mu": air["mu"], "Pr": air["pr"]}}})
    tm = 0.5 * (walls["hot"] + walls["cold"])
    every_wall = '"(hot|cold|topAndBottom|frontAndBack)"'

    def same(entry: dict) -> dict:
        return {every_wall: entry}

    ht.write_field(zero / "T", "scalar", "[0 0 0 1 0 0 0]", f"uniform {tm}", {
        "hot": {"type": "fixedValue", "value": f"uniform {walls['hot']}"},
        "cold": {"type": "fixedValue", "value": f"uniform {walls['cold']}"},
        '"(topAndBottom|frontAndBack)"': {"type": "zeroGradient"}})
    p = f"uniform {air['pressure_pa']}"
    ht.write_field(zero / "U", "vector", "[0 1 -1 0 0 0 0]", "uniform (0 0 0)", same({"type": "noSlip"}))
    ht.write_field(zero / "p", "scalar", "[1 -1 -2 0 0 0 0]", p, same({"type": "calculated", "value": p}))
    ht.write_field(zero / "p_rgh", "scalar", "[1 -1 -2 0 0 0 0]", p, same({"type": "fixedFluxPressure", "value": p}))
    ht.write_field(zero / "k", "scalar", "[0 2 -2 0 0 0 0]", f"uniform {turb['k0']}",
                   same({"type": "fixedValue", "value": "uniform 1e-12"}))
    eps = f"uniform {turb['epsilon0']}"
    if model in ("kOmegaSST", "kOmegaSSTLM", "GEKO"):
        ht.write_field(zero / "omega", "scalar", "[0 0 -1 0 0 0 0]", f"uniform {turb['omega0']}",
                       same({"type": "omegaWallFunction", "value": f"uniform {turb['omega0']}"}))
        if model == "kOmegaSSTLM":  # transition model: intermittency and transition Reynolds number, no wall flux
            for name, start in (("gammaInt", turb["gamma_int0"]), ("ReThetat", turb["re_thetat0"])):
                ht.write_field(zero / name, "scalar", "[0 0 0 0 0 0 0]", f"uniform {start}", same({"type": "zeroGradient"}))
    elif model == "LaunderSharmaKE":  # solves for the part of epsilon that vanishes at the wall
        ht.write_field(zero / "epsilon", "scalar", "[0 2 -3 0 0 0 0]", eps,
                       same({"type": "fixedValue", "value": "uniform 1e-12"}))
    elif model == "kEpsilonPhitF":
        ht.write_field(zero / "epsilon", "scalar", "[0 2 -3 0 0 0 0]", eps,
                       same({"type": "epsilonWallFunction", "lowReCorrection": "on", "value": eps}))
        ht.write_field(zero / "phit", "scalar", "[0 0 0 0 0 0 0]", "uniform 0.66",
                       same({"type": "fixedValue", "value": "uniform 1e-10"}))
        ht.write_field(zero / "f", "scalar", "[0 0 -1 0 0 0 0]", "uniform 1",
                       same({"type": "fixedValue", "value": "uniform 0"}))
    else:
        raise ValueError(f"no wall treatment written for {model}")
    ht.write_field(zero / "nut", "scalar", "[0 2 -1 0 0 0 0]", "uniform 0",
                   same({"type": "nutLowReWallFunction", "value": "uniform 0"}))
    ht.write_field(zero / "alphat", "scalar", "[1 -1 -1 0 0 0 0]", "uniform 0",
                   same({"type": "compressible::alphatWallFunction", "Prt": turb["prt"], "value": "uniform 0"}))
    (case / "case_setup.json").write_text(json.dumps({"grid": grid, "model": model, "config": cfg}, indent=1) + "\n")


def case_name(cfg: dict, model: str, grid: str) -> str:
    return grid if model == cfg["turbulence"]["model"] else f"{model}_{grid}"


def run(root: Path, grid: str, model: str) -> None:
    cfg, env = load(), ht.foam_env()
    case = root / "ht-01" / case_name(cfg, model, grid)
    ht.fresh(case)
    build(case, cfg, grid, model)
    split = cfg["decomposition"]
    ranks = math.prod(split)
    ht.sh(case, env, "blockMesh", ["blockMesh"])
    ht.sh(case, env, "checkMesh", ["checkMesh"])
    ht.sh(case, env, "decomposePar", ["decomposePar", "-force"])
    seconds = ht.solve(case, env, cfg["solver"], ranks)
    ht.sh(case, env, "reconstructPar", ["reconstructPar", "-latestTime"])
    rec = ht.manifest(case, env, cfg["solver"], ranks, split, seconds, cfg["iterations"],
                      ht.mesh_cells(case / "log.checkMesh"))
    print(model, grid, json.dumps(rec), flush=True)


def profile(case: Path, frac: float) -> dict[str, list[float]]:
    """x in mm, T in degC, vertical velocity in m/s and k along one measured line."""
    rows = ht.read_table(ht.latest(case, "profiles1", f"y{frac}_T_k_U.xy"))
    return {"x": [r[0] * 1e3 for r in rows], "T": [r[1] - 273.15 for r in rows],
            "k": [r[2] for r in rows], "V": [r[4] for r in rows]}


def measured(env: dict, frac: float) -> dict[str, list[list[float]]]:
    base = Path(env["WM_PROJECT_DIR"]) / DATA
    tag = f"z0_{round(frac * 100)}_lo.dat"
    return {"T": ht.read_table(base / f"mt_{tag}"), "V": ht.read_table(base / f"mv_{tag}")}


def compare(prof: dict, data: dict, dt: float) -> dict:
    """Errors at one height: temperature over the plate difference, velocity peaks side by side."""
    err = [100 * (ht.interp(x, prof["x"], prof["T"]) - t) / dt for x, t in data["T"]]
    down, up = min(data["V"], key=lambda r: r[1]), max(data["V"], key=lambda r: r[1])
    lo, hi = min(prof["V"]), max(prof["V"])
    dv = [ht.interp(x, prof["x"], prof["V"]) - v for x, v in data["V"]]
    return {"temperature_mean_abs_pct": sum(map(abs, err)) / len(err), "temperature_max_abs_pct": max(map(abs, err)),
            "temperature_points_within_5pct": sum(abs(e) <= 5 for e in err) / len(err),
            "down_peak_measured": down[1], "down_peak_cfd": lo, "down_peak_error_pct": 100 * (lo / down[1] - 1),
            "up_peak_measured": up[1], "up_peak_cfd": hi, "up_peak_error_pct": 100 * (hi / up[1] - 1),
            "velocity_rms_error_m_s": math.sqrt(sum(e * e for e in dv) / len(dv))}


def reduce_case(case: Path, cfg: dict, env: dict) -> tuple[dict, dict]:
    geo, dt = cfg["geometry_m"], cfg["walls_k"]["hot"] - cfg["walls_k"]["cold"]
    window = cfg["monitor_window"]
    q = ht.wall_heat(case)
    hot, cold = ht.settled(q["hot"], window), ht.settled(q["cold"], window)
    per_nu = conductivity(cfg) * dt / geo["width"] * geo["height"] * geo["depth"]
    probes = ht.read_table(ht.latest(case, "probes1", "U"))
    peak = ht.settled([(r[0], r[1 + 3 * 1 + 1]) for r in probes], window)
    tcore = ht.settled([(r[0], r[3]) for r in ht.read_table(ht.latest(case, "probes1", "T"))], window)
    tke = ht.settled([(r[0], r[1]) for r in ht.read_table(ht.latest(case, "volAverage1", "volFieldValue.dat"))], window)
    yplus = {}
    for line in ht.latest(case, "yPlus1", "yPlus.dat").read_text().splitlines():
        if not line.startswith("#"):
            _, patch, _, top, mean = line.split()
            yplus[patch] = {"max": float(top), "mean": float(mean)}
    profs = {f: profile(case, f) for f in cfg["heights"]}
    out = {"manifest": json.loads((case / "manifest.json").read_text()),
           "mesh": ht.mesh_quality(case / "log.checkMesh"), "y_plus": yplus,
           "heat_hot_w": hot["mean"], "heat_cold_w": cold["mean"],
           "heat_balance_pct": 100 * abs(hot["mean"] + cold["mean"]) / abs(hot["mean"]),
           "nusselt": abs(hot["mean"]) / per_nu,
           "settling": {"heat_hot": hot, "heat_cold": cold, "velocity_near_cold_wall": peak,
                        "temperature_core_k": tcore, "volume_mean_k": tke},
           "residuals": ht.final_residuals(case / f"log.{cfg['solver']}"),
           "heights": {str(f): compare(profs[f], measured(env, f), dt) for f in cfg["heights"]}}
    return out, profs


def measured_nusselt(env: dict, cfg: dict) -> dict[str, float]:
    """Mid-height Nusselt number from the straight part of the measured profile at each wall (x < 1.2 mm)."""
    rows, g, t = measured(env, 0.5)["T"], cfg["geometry_m"], cfg["walls_k"]
    dt = t["hot"] - t["cold"]
    cold = [(x / 1e3, v + 273.15 - t["cold"]) for x, v in rows if x < 1.2]
    hot = [(g["width"] - x / 1e3, t["hot"] - v - 273.15) for x, v in rows if g["width"] * 1e3 - x < 1.2]
    return {n: sum(a * b for a, b in s) / sum(a * a for a, _ in s) * g["width"] / dt
            for n, s in (("cold", cold), ("hot", hot))}


def judge(result: dict, limits: dict) -> dict[str, bool]:
    """The pass criteria for one run, at mid-height."""
    mid = result["heights"]["0.5"]
    return {
        "temperature_mean": mid["temperature_mean_abs_pct"] <= limits["temperature_pct_of_plate_difference"],
        "temperature_every_point": mid["temperature_max_abs_pct"] <= limits["temperature_pct_of_plate_difference"],
        "peak_velocity": max(abs(mid["down_peak_error_pct"]), abs(mid["up_peak_error_pct"])) <= limits["peak_velocity_pct"],
        "heat_balance": result["heat_balance_pct"] <= limits["heat_balance_pct"]}


def reduce(root: Path) -> None:
    cfg, env = load(), ht.foam_env()
    grids, profs = {}, {}
    for name in cfg["grids"]:
        grids[name], profs[name] = reduce_case(root / "ht-01" / name, cfg, env)
    cells = [grids[g]["manifest"]["cells"] for g in grids]

    def family(pick) -> dict:
        return ht.gci(cells, [pick(grids[g]) for g in grids])

    study = {"nusselt": family(lambda r: r["nusselt"]),
             "down_peak_mid_height": family(lambda r: r["heights"]["0.5"]["down_peak_cfd"]),
             "up_peak_mid_height": family(lambda r: r["heights"]["0.5"]["up_peak_cfd"]),
             "mean_k": family(lambda r: r["settling"]["volume_mean_k"]["mean"])}
    checks = judge(grids["fine"], cfg["pass"]) | {"grid_uncertainty_stated": study["nusselt"]["uncertainty_pct"] is not None}
    models = {cfg["turbulence"]["model"]: "coarse"} | {m: f"{m}_coarse" for m in cfg["model_checks"]}
    by_model = {}
    for model, folder in models.items():
        if (root / "ht-01" / folder / "manifest.json").is_file():
            full, lines = reduce_case(root / "ht-01" / folder, cfg, env)
            if model != cfg["turbulence"]["model"]:
                by_model[model] = full
                profs[model] = lines
    second, second_runs = cfg["second_model"], {}
    for grid in second["grids"]:
        label = case_name(cfg, second["name"], grid)
        second_runs[grid], profs[label] = reduce_case(root / "ht-01" / label, cfg, env)
    ht.write_json(DOC / "results.json", {
        "second_model": {"name": second["name"], "grids": second_runs,
                         "checks": {g: judge(r, cfg["pass"]) for g, r in second_runs.items()}},
        "model_checks_coarse_grid": by_model,
        "case": cfg["id"], "rayleigh_cfd": rayleigh(cfg), "nusselt_reference": cfg["reference"]["nusselt_mean"],
        "nusselt_mid_height_from_measured_profile": measured_nusselt(env, cfg),
        "grids": grids, "grid_study": study, "checks_on_fine_grid": checks})
    rows = [[g, f, p["x"][i], p["T"][i], p["V"][i], p["k"][i]] for g in profs for f, p in profs[g].items()
            for i in range(0, 400, 7)]
    ht.write_csv(DOC / "profiles.csv", ["run", "height_fraction", "x_mm", "T_degC", "V_m_s", "k_m2_s2"], rows)
    seen = {f: measured(env, f) for f in cfg["heights"]}
    plot({f"{g} grid": profs[g] for g in grids}, seen, "profiles.png")
    first = {cfg["turbulence"]["model"]: profs["coarse"]}
    shown = {second["name"]: profs[case_name(cfg, second["name"], "coarse")]}
    plot(first | shown | {m: profs[m] for m in by_model}, seen, "models.png")
    named = {case_name(cfg, second["name"], g): r for g, r in second_runs.items()}
    for name, res in (grids | by_model | named).items():
        c = res["heights"]["0.5"]
        print(f"{name:16s} Nu {res['nusselt']:.3f}  T {c['temperature_mean_abs_pct']:.2f}/{c['temperature_max_abs_pct']:.2f} %"
              f"  peaks {c['down_peak_error_pct']:+.1f} {c['up_peak_error_pct']:+.1f} %  balance {res['heat_balance_pct']:.3f} %"
              f"  drift {max(v['drift_pct'] for v in res['settling'].values()):.3g} %")
    print(json.dumps({"checks": checks, "study": study}, indent=1))


def plot(profs: dict, data: dict, name: str) -> None:
    import matplotlib
    matplotlib.use("Agg")
    import matplotlib.pyplot as plt

    fig, axes = plt.subplots(2, 3, figsize=(12, 7), constrained_layout=True, sharex=True, sharey="row")
    for col, frac in enumerate((0.1, 0.5, 0.9)):
        for row, (key, label) in enumerate((("T", "Temperature (°C)"), ("V", "Upward velocity (m/s)"))):
            ax = axes[row][col]
            for color, (grid, p) in zip(ht.SERIES, profs.items()):
                ax.plot(p[frac]["x"], p[frac][key], color=color, lw=1.6, label=f"CFD, {grid}")
            ax.plot(*zip(*data[frac][key]), "o", ms=3.5, mfc="none", color=ht.TEXT, label="Measured")
            ax.grid(alpha=0.25)
            if col == 0:
                ax.set_ylabel(label)
            if row == 0:
                ax.set_title(f"{frac:g} of the height", fontsize=10)
            else:
                ax.set_xlabel("Distance from the cold wall (mm)")
    axes[0][0].legend(frameon=False, fontsize=8)
    fig.savefig(DOC / name, dpi=110)
    plt.close(fig)


def main() -> None:
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("action", choices=("run", "reduce"))
    ap.add_argument("--grid", nargs="+", default=None)
    ap.add_argument("--model", default=None)
    ap.add_argument("--root", type=Path, default=ht.DEFAULT_RUN_ROOT)
    a = ap.parse_args()
    if a.action == "reduce":
        reduce(a.root)
        return
    cfg = load()
    for grid in a.grid or list(cfg["grids"]):
        run(a.root, grid, a.model or cfg["turbulence"]["model"])


if __name__ == "__main__":
    main()
