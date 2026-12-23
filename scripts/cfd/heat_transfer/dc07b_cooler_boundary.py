"""DC-07b: does the cooler boundary explain the rung-7 (DC-07) miss? Two variants on the DC-07 grids.

DC-07 removes the 1 999 W Table 1 load with 0.812 m3/s of cooler air, so its return air is about 2.1 K
above the supply; the cooler log shows 4.62 K. This script sets the cooler boundary from the log in two
ways and reruns the DC-07 grids with everything else unchanged:

- ``cooler_balance``: Table 1 heat, cooler flow from the energy balance on the logged supply and return.
- ``log_load``: DC-07 cooler flow, heat load implied by the logged rise at that flow (all servers scaled).

usage: dc07b_cooler_boundary.py run    --root DIR --variant V --grid coarse|medium|fine
       dc07b_cooler_boundary.py extend --root DIR --variant V --grid G --iterations N
       dc07b_cooler_boundary.py reduce --root DIR
       dc07b_cooler_boundary.py retable                 (tables and figure from the stored record; no decision redone)

``DIR`` is a DC-07 root that already holds ``ref`` (``dc07_data_centre.py fetch``) and ``mesh-<grid>``
(``dc07_data_centre.py geometry`` and ``mesh``). Each variant runs in ``DIR/<variant>``, which links to
them. The DC-07 numbers are read from its results.json and are not changed. A run or extension that
stops before its end is run again from its start (``run`` and ``extend`` replace their own folder); there
is no in-place restart (cut in review round 5).
"""

from __future__ import annotations

import argparse
import copy
import json
import math
import re
import shutil
from pathlib import Path

import dc07_data_centre as dc07
import htlib as ht
import numpy as np
import yaml

DOC = ht.RUNS_DOC / "dc-07b-cooler-boundary"
VARIANTS = ("cooler_balance", "log_load")
GRIDS = ("coarse", "medium", "fine")
SOLVER_LOG = "log.buoyantSimpleFoam"
R_UNIVERSAL = 8314.47        # J/(kmol K), as OpenFOAM's specie library


def load() -> tuple[dict, dict]:
    return dc07.load(), yaml.safe_load((DOC / "case.yaml").read_text(encoding="utf-8"))


def cooler_terms(base: dict, log: dict) -> dict:
    """Energy balance on the logged supply and return (2-hour means)."""
    air, cool = base["air"], base["cooler"]
    t_sup = log["supply_c"] + 273.15
    rise = log["return_c"] - log["supply_c"]
    rho = float(air["p_abs"]) * float(air["mol_weight"]) / (R_UNIVERSAL * t_sup)
    power = sum(row[3] for row in base["table1"])
    return {"supply_k": t_sup, "rise_k": rise, "rho_supply_kg_m3": rho, "table1_power_w": float(power),
            "dc07_flow_m3_s": cool["flow_m3_s"],
            "dc07_rise_k": power / (rho * cool["flow_m3_s"] * air["cp"]),
            "balance_flow_m3_s": power / (rho * air["cp"] * rise),
            "log_load_w": rho * cool["flow_m3_s"] * air["cp"] * rise,
            "logged_cool_output": log.get("cool_output"), "logged_flow_metric": log.get("flow_metric")}


def variant_cfg(base: dict, variant: str, terms: dict) -> dict:
    cfg = copy.deepcopy(base)
    if variant == "cooler_balance":
        cfg["cooler"] = {"flow_m3_s": terms["balance_flow_m3_s"], "supply_k": terms["supply_k"]}
    elif variant == "log_load":
        scale = terms["log_load_w"] / terms["table1_power_w"]
        cfg["table1"] = [[r, row, h, w * scale, q] for r, row, h, w, q in base["table1"]]
    else:
        raise ValueError(variant)
    return cfg


def variant_root(root: Path, variant: str) -> Path:
    """DIR/<variant> with links to the shared downloads and meshes."""
    vroot = root / variant
    if vroot.is_symlink():
        raise RuntimeError(f"{vroot} is a link; runs are written only into a real folder")
    vroot.mkdir(parents=True, exist_ok=True)
    for name in ["ref"] + [f"mesh-{g}" for g in ("coarse", "medium", "fine")]:
        link = vroot / name
        if not link.exists() and (root / name).exists():
            link.symlink_to((root / name).resolve())
    return vroot


def identity(variant: str) -> dict:
    """The keys that mark a case_setup.json as one of this driver's runs of ``variant``."""
    return {"variant": "table1", "dc07b_variant": variant}


def terms_for(root: Path, base: dict) -> dict:
    return cooler_terms(base, dc07.cooler_log(root / "ref" / dc07.COOLER_LOG))


def run(root: Path, variant: str, grid: str, iterations: int | None = None) -> dict:
    base, _ = load()
    cfg = variant_cfg(base, variant, terms_for(root, base))
    if iterations:
        cfg["iterations"] = {g: iterations for g in cfg["iterations"]}
    case = dc07.setup(variant_root(root, variant), cfg, grid, "table1", identity(variant))
    _periodic_writes(case / "system/controlDict", cfg["iterations"][grid])
    env = ht.foam_env()
    split = cfg["decomposition"]
    ranks = split[0] * split[1] * split[2]
    ht.sh(case, env, "decomposePar", ["decomposePar", "-force"])
    seconds = ht.solve(case, env, "buoyantSimpleFoam", ranks)
    ht.sh(case, env, "reconstructPar", ["reconstructPar", "-latestTime"])
    cells = json.loads((case / "case_setup.json").read_text(encoding="utf-8"))["mesh"]["cells"]
    return ht.manifest(case, env, "buoyantSimpleFoam", ranks, split, seconds, cfg["iterations"][grid], cells)


def _periodic_writes(ctrl: Path, end: int, every: int = 1000) -> None:
    """Write the fields every ``every`` iterations (last two kept), as for the stored DC-07b runs.

    Writing does not change a steady SIMPLE solution; DC-07 itself writes only at the end.
    """
    text = ctrl.read_text(encoding="utf-8")
    text = re.sub(r"\bwriteInterval\s+\d+;", f"writeInterval {min(every, end)};", text, count=1)
    text = re.sub(r"\bpurgeWrite\s+\d+;", "purgeWrite 2;", text)
    ctrl.write_text(text, encoding="utf-8")


def _restart_fields(case: Path, time: int) -> list[str]:
    """Fields of the case's ``0`` folder that its ``time`` folder lacks (all of them if it has none).

    A field counts only when its file opens with an OpenFOAM ``FoamFile`` header (written in ASCII for
    binary fields too); an empty or truncated file is lacking (review round 6, point 1).
    """
    zero, folder = case / "0", case / str(time)
    fields = [f.name for f in zero.iterdir() if f.is_file() and not f.name.startswith(".")] if zero.is_dir() else []
    if not fields:
        return ["0"]
    return [f for f in fields if not _foam_file(folder / f)]


def _foam_file(path: Path) -> bool:
    if path.is_symlink() or not path.is_file():
        return False
    with open(path, "rb") as fh:
        return b"FoamFile" in fh.read(4096)


def _first_manifest(src: Path) -> dict:
    """The first run's manifest, checked for every value the extension's manifest needs."""
    try:
        first = json.loads((src / "manifest.json").read_text(encoding="utf-8"))
    except ValueError as err:
        raise RuntimeError(f"{src}/manifest.json is not JSON; not extended") from err
    wall = first.get("solver_wall_s") if isinstance(first, dict) else None
    if not (_finite(wall) and wall >= 0 and isinstance(first.get("iterations"), int)):
        raise RuntimeError(f"{src}/manifest.json lacks a whole iteration count or a finite solver_wall_s; "
                           "not extended")
    return first


def extend(root: Path, variant: str, grid: str, end: int) -> dict:
    """Continue a finished run to ``end`` iterations in DIR/<variant>-ext, keeping the original run.

    The copy restarts from the first run's final fields, so the probe history runs on from it. Everything
    is checked before anything is touched: the first run is this driver's first run (not an extension),
    finished (manifest iterations equal to its set-up's), with a finite wall time, a restart folder with
    an OpenFOAM file for every field, and ends before ``end``; an existing destination must be this
    driver's extension of the same run. The copy is built, decomposed, solved, reconstructed and given
    its manifest in a staging folder; only then does it replace the previous extension. A failure at any
    step leaves the previous extension untouched and the staging folder in place as a failed diagnostic
    (review round 6, point 1). Links in the first run are copied as files, so no later write reaches
    outside the extension.
    """
    src = root / variant / f"table1-{grid}"
    dst = root / f"{variant}-ext" / f"table1-{grid}"
    stage, old = dst.with_name(f".{dst.name}.staging"), dst.with_name(f".{dst.name}.old")
    own = identity(variant) | {"grid": grid}
    for folder in (src.parent, dst.parent):
        if folder.is_symlink():
            raise RuntimeError(f"{folder} is a link; runs and extensions are read and written only in real folders")
    if not dc07.owned_case(src, own):
        raise RuntimeError(f"{src} is not this script's {variant} {grid} run")
    if not finished(src) or (src / "manifest.json").is_symlink():
        raise RuntimeError(f"{src} is not finished (no manifest with its set-up's iterations); not extended")
    first = _first_manifest(src)
    start = first["iterations"]
    if end <= start:
        raise RuntimeError(f"the extension must end later than the first run's {start} iterations, not at {end}")
    lacking = _restart_fields(src, start)
    if lacking:
        raise RuntimeError(f"{src}: the restart folder {start} lacks fields {lacking}; not extended")
    if (dst.exists() or dst.is_symlink()) and not dc07.owned_case(dst, own, extension=True):
        raise RuntimeError(f"{dst} exists and is not this script's extension of {src}; remove it by hand")
    for leftover in (stage, old):
        if leftover.exists() or leftover.is_symlink():
            raise RuntimeError(f"{leftover} is left from an earlier extension (a failed run is kept there as a "
                               "diagnostic); remove it by hand")
    split = dc07.load()["decomposition"]
    ranks = split[0] * split[1] * split[2]
    env = ht.foam_env()
    dst.parent.mkdir(parents=True, exist_ok=True)
    shutil.copytree(src, stage, ignore=shutil.ignore_patterns("processor*"))
    # the first run's log: its time is in its manifest, so it is kept under another name
    (stage / SOLVER_LOG).rename(stage / f"{SOLVER_LOG}.first")
    ctrl = stage / "system/controlDict"
    text = ctrl.read_text(encoding="utf-8")
    text = re.sub(r"\bstartFrom\s+\w+;", "startFrom latestTime;", text)
    text = re.sub(r"\bendTime\s+\d+;", f"endTime {end};", text)
    ctrl.write_text(text, encoding="utf-8")
    _periodic_writes(ctrl, end)
    setup_rec = json.loads((stage / "case_setup.json").read_text(encoding="utf-8"))
    setup_rec |= {"iterations": end, dc07.EXTENSION_KEY: start}
    (stage / "case_setup.json").write_text(json.dumps(setup_rec, indent=2), encoding="utf-8")
    ht.sh(stage, env, "decomposePar", ["decomposePar", "-force", "-latestTime"])
    seconds = ht.solve(stage, env, "buoyantSimpleFoam", ranks)
    ht.sh(stage, env, "reconstructPar", ["reconstructPar", "-latestTime"])
    record = ht.manifest(stage, env, "buoyantSimpleFoam", ranks, split, first["solver_wall_s"] + seconds, end,
                         setup_rec["mesh"]["cells"])
    if dst.exists():
        dst.rename(old)
    stage.rename(dst)
    if old.exists():
        shutil.rmtree(old)
    return record


# ---------------------------------------------------------------- reduce ---
def finished(case: Path) -> bool:
    """A run is finished when its manifest records the iterations its set-up asked for.

    An extended run carries the manifest of the run it was copied from until it finishes.
    """
    if not (case / "manifest.json").is_file() or not (case / "case_setup.json").is_file():
        return False
    try:
        done = json.loads((case / "manifest.json").read_text(encoding="utf-8"))
        asked = json.loads((case / "case_setup.json").read_text(encoding="utf-8"))
    except ValueError:
        return False
    if not (isinstance(done, dict) and isinstance(asked, dict)):
        return False
    return isinstance(done.get("iterations"), int) and done.get("iterations") == asked.get("iterations")


def assess(base: dict, band: dict, meas: dict, runs: dict[str, dict], supply_c: float) -> dict:
    """The rung-7 interval rule on one set of three grids (coarse, medium, fine)."""
    grids = list(base["grid"]["levels"])
    cells = [runs[g]["cells"] for g in grids]
    k = band["coverage_k"]
    rows = []
    for i, unit in enumerate(meas["unit"]):
        vals = [runs[g]["sensor_c"][i] for g in grids]
        num = dc07.numerical_uncertainty(cells, [v - supply_c for v in vals])
        # DC-07 gives no u_num where the grids show no order; DC-07b keeps half the 3 x spread there
        u_k = num["u_num_k"] if num["u_num_k"] is not None else num["U_num_screening_k"] / 2
        u_num = math.hypot(u_k, runs[grids[-1]]["sensor_half_range_k"][i])
        se = meas["std_c"][i] / math.sqrt(meas["samples"])
        u_d = math.hypot(band["sensor_accuracy_k"] / math.sqrt(3), se)
        u_d_alt = math.hypot(band["sensor_accuracy_alt_k"] / math.sqrt(3), se)
        err = vals[-1] - meas["mean_c"][i]
        rows.append({"unit": unit, "cfd_c": vals, "E_k": err, "numerical": num,
                     "check": dc07.interval_check(err, u_num, u_d, band["per_sensor_k"], k),
                     "check_alt_accuracy": dc07.interval_check(err, u_num, u_d_alt, band["per_sensor_k"], k)})
    e = np.array([r["E_k"] for r in rows])
    u_num_mean = float(np.mean([r["check"]["u_num"] for r in rows]))
    bias = dc07.interval_check(float(e.mean()), u_num_mean, band["sensor_accuracy_k"] / math.sqrt(3),
                               band["mean_bias_k"], k)
    return dc07.apply_grid_requirement(
        {"rows": rows, "mean_bias": bias, "mean_abs_error_k": float(np.abs(e).mean()),
         "max_abs_error_k": float(np.abs(e).max()), "rms_error_k": float(np.sqrt((e ** 2).mean())),
         "within_band_before_uncertainty": int((np.abs(e) <= band["per_sensor_k"]).sum())}, cells)


def _finite(x) -> bool:
    """A finite real number, NumPy scalars (int32, float32, ...) included; never a bool."""
    return dc07._number(x) and math.isfinite(x)


def _sensor_list(values, n: int, unset: bool = False) -> bool:
    """One finite value for each of the ``n`` configured sensors (and no probe's unset marker)."""
    return (isinstance(values, list) and len(values) == n and all(_finite(x) for x in values)
            and not (unset and any(abs(x) > dc07.UNSET_C for x in values)))


def run_checks(run: dict, terms: dict, acc: dict, n_sensors: int) -> dict:
    """The three run checks of case.yaml ``run_acceptance``; ``failed`` names the ones a run misses.

    A missing or non-finite input (NaN compares false, so it would pass a plain limit test) fails the run
    as "missing data", and a check that cannot be formed records None, never a pass. The rack sensors
    need one temperature, half-range and drift each for all ``n_sensors`` configured sensors; a short
    list, or a temperature that is the probes' unset marker (-1e300), is missing data.
    """
    missing = [k for k in ("cooler_heat_w", "power_w", "return_c") if not _finite(run.get(k))]
    if "power_w" not in missing and run["power_w"] <= 0:
        missing.append("power_w")
    drifts = run.get("sensor_drift_k")
    missing += [key for key in ("sensor_c", "sensor_half_range_k", "sensor_drift_k")
                if not _sensor_list(run.get(key), n_sensors, unset=key == "sensor_c")]
    balance = (100 * (run["cooler_heat_w"] / run["power_w"] - 1)
               if not {"cooler_heat_w", "power_w"} & set(missing) else None)
    ret = run["return_c"] - (terms["supply_k"] - 273.15 + terms["rise_k"]) if "return_c" not in missing else None
    drift = max(abs(x) for x in drifts) if "sensor_drift_k" not in missing else None
    failed = ["missing data"] if missing else []
    failed += [name for name, value, limit in (("heat balance", balance, acc["heat_balance_pct"]),
                                               ("return", ret, acc["return_k"]),
                                               ("drift", drift, acc["max_drift_k"]))
               if value is not None and not abs(value) <= limit]
    return {"heat_balance_pct": balance, "return_minus_log_k": ret, "max_drift_k": drift, "missing": missing,
            "failed": failed, "status": "failed diagnostic" if failed else "accepted"}


def accepted(run: dict) -> bool:
    return not run["checks"]["failed"]


def evaluate(base: dict, own: dict, out: dict) -> dict:
    """Check every run, then form each three-grid comparison only from runs that pass every check.

    A comparison that needs a failed run is withheld and the failing runs are recorded in its place.
    """
    band, acc, terms, meas = own["band"], own["run_acceptance"], out["cooler_terms"], out["measured"]
    grids = list(base["grid"]["levels"])
    out["band"], out["run_acceptance"] = band, acc
    for variant, entry in out["variants"].items():
        for key in ("comparison", "comparison_first_runs", "comparison_withheld", "comparison_first_runs_withheld"):
            entry.pop(key, None)
        for runs in [entry["runs"], *entry["other_runs"].values()]:
            for r in runs.values():
                r["checks"] = run_checks(r, terms, acc, len(meas["unit"]))
        sets = [("comparison", entry["runs"])]
        if entry["iterations"] == "extended":
            sets.append(("comparison_first_runs", entry["other_runs"].get(variant, {})))
        for key, runs in sets:
            if len(runs) != len(grids):
                continue
            bad = {f"{variant}-{g}, {runs[g]['iterations']} it": runs[g]["checks"] for g in grids
                   if not accepted(runs[g])}
            if bad:
                entry[key + "_withheld"] = {"reason": "a run fails the run checks (case.yaml run_acceptance)",
                                            "failed_runs": bad}
            else:
                entry[key] = assess(base, band, meas, runs, entry["cooler"]["supply_k"] - 273.15)
    every = [r for e in out["variants"].values() for runs in [e["runs"], *e["other_runs"].values()]
             for r in runs.values()]
    out["status"] = {"runs": len(every), "failed_runs": sum(not accepted(r) for r in every),
                     "comparisons": [v for v, e in out["variants"].items() if "comparison" in e],
                     "comparisons_withheld": [v for v, e in out["variants"].items() if "comparison_withheld" in e]}
    return out


POWER_REL_TOL = 1e-5     # set-up total power against the variant's configured load (4432.47 W: 0.044 W)
FLOW_REL_TOL = 1e-6      # cooler flow in 0/U against the variant's configured flow


def _configured_flow(case: Path) -> float | None:
    """The inrowOutlet volumetricFlowRate (m3/s) written into the case's 0/U, or None."""
    try:
        text = (case / "0" / "U").read_text(encoding="utf-8", errors="replace")
    except OSError:
        return None
    found = re.findall(r"\bvolumetricFlowRate\s+([-+0-9.eE]+)\s*;", text)
    try:
        return float(found[0]) if len(found) == 1 else None
    except ValueError:
        return None


def case_problems(case: Path, variant: str, grid: str, cfg: dict, cells: int, extension: bool) -> list[str]:
    """Why ``case`` cannot stand in its slot (variant, grid, first run or extension) of a benchmark reduce.

    The folder name is not trusted (review round 7, point 3): the set-up record must be this driver's run of
    ``variant`` on ``grid`` and of the right kind; it, the manifest and the DC-07 grid must agree on the cells;
    its total power and the cooler flow in 0/U must be the variant's configured load and flow; a first run
    must have the benchmark iteration count of case.yaml (a smoke run never replaces the benchmark, point 2),
    and an extension must continue a benchmark first run to a later end.
    """
    bench = dc07.benchmark_iterations()[grid]
    name = f"{case.parent.name}/{case.name}"
    if not dc07.owned_case(case, identity(variant) | {"grid": grid}, extension=extension):
        return [f"{name}: not this driver's {variant} {grid} {'extension' if extension else 'first run'}"]
    if not finished(case):
        return [f"{name}: not finished (no manifest with its set-up's iterations)"]
    setup_rec = json.loads((case / "case_setup.json").read_text(encoding="utf-8"))
    man = json.loads((case / "manifest.json").read_text(encoding="utf-8"))
    problems = []
    its = setup_rec.get("iterations")
    if extension:
        if setup_rec.get(dc07.EXTENSION_KEY) != bench or not (dc07._whole(its) and its > bench):
            problems.append(f"{name}: extends {setup_rec.get(dc07.EXTENSION_KEY)!r} to {its!r} iterations; an "
                            f"extension continues the {bench}-iteration benchmark run to a later end")
    elif its != bench:
        problems.append(f"{name}: {its!r} iterations, benchmark {bench} (a smoke or partial run)")
    mesh_cells = setup_rec.get("mesh", {}).get("cells") if isinstance(setup_rec.get("mesh"), dict) else None
    if not (mesh_cells == man.get("cells") == cells):
        problems.append(f"{name}: cells set-up {mesh_cells!r}, manifest {man.get('cells')!r}, DC-07 {grid} grid {cells}")
    wall = man.get("solver_wall_s")      # Table 2 reads it (review round 8, point 4: a KeyError after the write)
    if not (_finite(wall) and wall >= 0):
        problems.append(f"{name}: manifest has no finite solver_wall_s ({wall!r})")
    load_w = sum(r[3] for r in cfg["table1"])
    power = setup_rec.get("total_power_w")
    if not (_finite(power) and abs(power - load_w) <= POWER_REL_TOL * load_w):
        problems.append(f"{name}: set-up power {power!r} W, {variant} load {load_w:.4f} W")
    flow, want = _configured_flow(case), cfg["cooler"]["flow_m3_s"]
    if flow is None or abs(flow - want) > FLOW_REL_TOL * want:
        problems.append(f"{name}: cooler flow {flow!r} m3/s in 0/U, {variant} flow {want:.6f} m3/s")
    return problems


def reduce(root: Path) -> dict:
    """Reduce the eight-run benchmark into DOC; refuse anything less.

    Each variant needs its three first runs at the benchmark iteration count (case.yaml), each passing
    ``case_problems``; extensions are optional, and each found must pass ``case_problems`` as an extension.
    With any problem (a run missing, unfinished, misfiled, a smoke run or a probe history ``run_record``
    refuses) nothing under DOC is touched: the runs found and the problems go to
    ``root/results.partial.json`` and the call fails (review round 7, point 2).
    """
    base, own = load()
    meas = dc07.sensor_log(root / "ref" / dc07.SENSOR_FILE)
    terms = terms_for(root, base)
    dc07_res = json.loads((dc07.DOC / "results.json").read_text(encoding="utf-8"))
    baseline = {g: dc07_res["runs"][f"table1-{g}"] for g in base["grid"]["levels"]}
    out: dict = {"cooler_terms": terms, "measured": meas, "variants": {}, "cooler_heat_basis": dc07.HEAT_PAIRED}
    grids = list(base["grid"]["levels"])
    # the CFD temperatures are in case.yaml order, so the log must hold exactly those units (review round 8, point 2)
    problems: list[str] = dc07.measured_problems(meas, base)
    for variant in VARIANTS:
        cfg = variant_cfg(base, variant, terms)
        sets = {}
        for folder in (variant, f"{variant}-ext"):
            extension = folder != variant
            runs = {}
            for g in grids:
                case = root / folder / f"table1-{g}"
                if extension and not (case.exists() or case.is_symlink()):
                    continue                               # extensions are optional
                if not (case.exists() or case.is_symlink()):
                    problems.append(f"{folder}/{case.name}: missing (the benchmark needs every first run)")
                    continue
                found = case_problems(case, variant, g, cfg, baseline[g]["cells"], extension)
                if found:
                    problems += found
                    continue
                try:
                    rec = dc07.run_record(case, cfg, refuse_unset=False)   # an unset probe fails the run below
                except (ValueError, KeyError) as exc:
                    problems.append(f"{folder}/{case.name}: {exc}")
                    continue
                rec["iterations"] = json.loads((case / "case_setup.json").read_text(encoding="utf-8"))["iterations"]
                rec["sensitivity_k"] = (np.array(rec["sensor_c"]) - baseline[g]["sensor_c"]).tolist()
                runs[g] = rec
            if runs:
                sets[folder] = runs
        # the extended runs replace the first ones only when every grid has been extended
        main = f"{variant}-ext" if len(sets.get(f"{variant}-ext", {})) == len(grids) else variant
        out["variants"][variant] = {"cooler": cfg["cooler"], "power_w": sum(r[3] for r in cfg["table1"]),
                                    "runs": sets.get(main, {}),
                                    "iterations": "extended" if main != variant else "as DC-07",
                                    "other_runs": {k: v for k, v in sets.items() if k != main}}
    if problems:
        ht.write_json(root / "results.partial.json", dc07.json_safe({"variants": out["variants"], "problems": problems}))
        raise RuntimeError(f"{len(problems)} problem(s): {'; '.join(problems)}; partial output in "
                           f"{root / 'results.partial.json'}, stored results unchanged")
    out["dc07_fine"] = {"sensor_c": baseline["fine"]["sensor_c"],
                        "line_c": baseline["fine"]["line_c"], "return_c": baseline["fine"]["return_c"]}
    return finish(base, own, out)


def _as_stored(v):
    """``v`` at the 6 significant figures ``htlib.write_json`` stores: decisions use the full values, the
    tables show the stored ones, so reduce and retable write the same results.md."""
    if isinstance(v, float):
        return float(f"{v:.6g}")
    if isinstance(v, dict):
        return {k: _as_stored(x) for k, x in v.items()}
    return [_as_stored(x) for x in v] if isinstance(v, (list, tuple)) else v


def _measured_ok(base: dict, out: dict) -> None:
    problems = dc07.measured_problems(out.get("measured"), base)
    if problems:
        raise RuntimeError(f"{'; '.join(problems)}; stored results unchanged")


def finish(base: dict, own: dict, out: dict) -> dict:
    """Check every run, form the comparisons and write the report from full-precision inputs.

    The tables are formed and the figure drawn before results.json and results.md are replaced, so a failure
    there leaves the stored report as it was (review round 8, point 4).
    """
    _measured_ok(base, out)
    evaluate(base, own, out)
    out = dc07.json_safe(out)     # a missing value is null, never a NaN token (RFC 8259); run_checks reads it as missing
    text = tables_text(base, _as_stored(out))     # the same text retable draws from results.json
    plot(base, out)
    ht.write_json(DOC / "results.json", out)
    (DOC / "results.md").write_text(text, encoding="utf-8")
    return out


def retable() -> dict:
    """Redraw results.md and profiles.png from the stored results.json; no solver, and no decision is redone.

    results.json keeps 6 significant figures, so the run checks and comparisons are never recomputed from it:
    a return 0.100005 K from the log (a failure) reads back as 0.09997 K (review round 8, point 3). The stored
    checks, withheld comparisons and status are shown as reduced, and results.json is not rewritten.
    """
    base, _ = load()
    out = json.loads((DOC / "results.json").read_text(encoding="utf-8"))
    _measured_ok(base, out)
    text = tables_text(base, out)
    plot(base, out)
    (DOC / "results.md").write_text(text, encoding="utf-8")
    return out


def _f(x: float | None, n: int = 2) -> str:
    return f"{x:.{n}f}" if _finite(x) else "n/a"


def _all_runs(entry: dict) -> list[tuple[str, dict]]:
    every = list(entry["runs"].items()) + [(g, r) for runs in entry["other_runs"].values() for g, r in runs.items()]
    return sorted(every, key=lambda x: (x[1]["iterations"], GRIDS.index(x[0])))


def status_text(out: dict) -> str:
    st, acc = out["status"], out["run_acceptance"]
    rule = (f"heat balance within {acc['heat_balance_pct']} %, return air within {acc['return_k']} K of the "
            f"logged value and probe drift at most {acc['max_drift_k']} K")
    if not st["failed_runs"]:
        return f"**Status.** All {st['runs']} runs pass the run checks ({rule})."
    withheld = " and ".join(st["comparisons_withheld"]) or "no variant"
    return (f"**Status.** {st['failed_runs']} of {st['runs']} runs fail the run checks ({rule}; Table 2). "
            "They are kept as failed diagnostics. Every comparison with the measurements that needs one of them "
            f"is withheld: the interval-rule assessment of {withheld}, the failed runs' rows of the error summary "
            "and their lines in profiles.png. Tables 3 and 4 show the failed runs as diagnostics only. "
            + ("DC-07b therefore neither confirms nor rules out the cooler boundary as the cause of the rung-7 miss."
               if not st["comparisons"] else f"Comparisons formed: {', '.join(st['comparisons'])}."))


def tables_text(base: dict, out: dict) -> str:
    """The text of results.md; writes nothing."""
    t, meas = out["cooler_terms"], out["measured"]
    lines = ["# DC-07b results (generated by `dc07b_cooler_boundary.py reduce`; do not edit)", "",
             status_text(out), "",
             "| Quantity | Value |", "|---|---:|",
             f"| Logged supply, 2 h mean (degC) | {_f(t['supply_k'] - 273.15, 3)} |",
             f"| Logged return minus supply (K) | {_f(t['rise_k'], 3)} |",
             f"| Supply air density (kg/m3) | {_f(t['rho_supply_kg_m3'], 4)} |",
             f"| DC-07 rise, 1 999 W at {_f(t['dc07_flow_m3_s'], 3)} m3/s (K) | {_f(t['dc07_rise_k'], 3)} |",
             f"| cooler_balance: cooler flow (m3/s) | {_f(t['balance_flow_m3_s'], 4)} |",
             f"| log_load: heat load (W) | {_f(t['log_load_w'], 1)} |",
             f"| Logged CoolOutput, 2 h mean (labelled kWh) | {_f(t['logged_cool_output'], 2)} |", "",
             "Table 1. Cooler terms from the log (data.tar.xz, inrow_cooler_sensor_door_closed.txt).", ""]
    lines += ["| Run | Cells | Power (W) | Cooler flow (m3/s) | Cooler heat (W) | Balance (%) | Return (degC) | "
              "Return minus log (K) | Max probe drift (K) | Solver wall time (s) | Status |",
              "|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|---|"]
    for v, entry in out["variants"].items():
        for g, r in _all_runs(entry):
            ch = r["checks"]
            status = "accepted" if not ch["failed"] else "failed: " + ", ".join(ch["failed"])
            lines.append(f"| {v}-{g}, {r['iterations']} it | {r['cells']} | {_f(r['power_w'], 1)} | "
                         f"{_f(entry['cooler']['flow_m3_s'], 4)} | {_f(r['cooler_heat_w'], 1)} | "
                         f"{_f(ch['heat_balance_pct'])} | {_f(r['return_c'])} | {_f(ch['return_minus_log_k'], 3)} | "
                         f"{_f(ch['max_drift_k'], 3)} | {_f(r['manifest']['solver_wall_s'], 0)} | {status} |")
    acc = out["run_acceptance"]
    lines += ["", "Table 2. Runs and run checks (it: iterations; balance: cooler heat against server heat, walls "
              f"adiabatic, limit {acc['heat_balance_pct']} %; return against the logged "
              f"{_f(t['supply_k'] - 273.15 + t['rise_k'], 3)} degC, limit {acc['return_k']} K; drift: the change "
              f"between the last two 1 000-iteration windows, limit {acc['max_drift_k']} K; wall time includes the "
              "first 4 000 iterations of an extended run). " + dc07.heat_basis(out), ""]
    cols = [(v, g) for v, e in out["variants"].items() for g in e["runs"]]

    def label(v: str, g: str) -> str:
        return f"{v}-{g}" + ("" if accepted(out["variants"][v]["runs"][g]) else " (failed)")

    head = ["U", "DC-07 fine (degC)"] + [label(v, g) for v, g in cols]
    lines += ["| " + " | ".join(head) + " |", "|" + "---:|" * len(head)]
    for i, u in enumerate(meas["unit"]):
        row = [str(u), _f(out["dc07_fine"]["sensor_c"][i])]
        row += [_f(out["variants"][v]["runs"][g]["sensor_c"][i]) for v, g in cols]
        lines.append("| " + " | ".join(row) + " |")
    lines += ["", "Table 3. Rack-3 rear temperatures (mean of the last 1 000 iterations). A run marked failed is a "
              "diagnostic and is not compared with the measurements.", ""]
    head = ["U"] + [label(v, g) for v, g in cols]
    lines += ["| " + " | ".join(head) + " |", "|" + "---:|" * len(head)]
    for i, u in enumerate(meas["unit"]):
        lines.append("| " + " | ".join([str(u)] + [_f(out["variants"][v]["runs"][g]["sensitivity_k"][i])
                                                    for v, g in cols]) + " |")
    lines += ["", "Table 4. Sensitivity: variant minus DC-07 (Table 1 inputs) on the same grid (K). Columns marked "
              "failed are diagnostics, not a measured sensitivity.", ""]
    n_table = 5
    for v, entry in out["variants"].items():
        held = entry.get("comparison_withheld")
        if held:
            lines += [f"Comparison withheld for {v}: "
                      + "; ".join(f"{name} fails {', '.join(ch['failed'])}" for name, ch in held["failed_runs"].items())
                      + ".", ""]
            continue
        c = entry.get("comparison")
        if not c:
            continue
        lines += ["| U | E fine (K) | Grid status | R | U_num (K) | k u_val (K) | abs(E) + k u_val (K) | "
                  "Verdict (1 K sensor) | Monotone-grid diagnostic | Spread diagnostic | Verdict (2 K sensor) |",
                  "|---:|---:|---|---:|---:|---:|---:|---|---|---|---|"]
        for r in c["rows"]:
            ch = r["check"]
            lines.append(f"| {r['unit']} | {_f(r['E_k'])} | {r['numerical']['status'].split(':')[0]} | "
                         f"{_f(r['convergence_ratio'], 3)} | "
                         f"{_f(r['numerical']['U_num_k'])} | {_f(ch['k_u_val'])} | {_f(abs(ch['E']) + ch['k_u_val'])} | "
                         f"{ch['verdict']} | {ch['monotone_verdict']} | {ch['local_verdict']} | "
                         f"{r['check_alt_accuracy']['verdict']} |")
        b = c["mean_bias"]
        vc, mc, lc = c["verdict_counts"], c["monotone_verdict_counts"], c["local_verdict_counts"]
        lines += ["", f"Table {n_table}. {v}: fine-grid error against the 1.5 K band, "
                  f"k = {out['band']['coverage_k']}. Mean bias {_f(b['E'])} K against 0.5 K: k u_val = "
                  f"{_f(b['k_u_val'])} K, {b['verdict']}. Mean |E| {_f(c['mean_abs_error_k'])} K, max |E| "
                  f"{_f(c['max_abs_error_k'])} K, {c['within_band_before_uncertainty']} of 12 within 1.5 K before "
                  f"uncertainty. Sensors: {vc['pass']} pass, {vc['fail']} fail, {vc['unresolved']} unresolved "
                  "(ladder; always unresolved here: the order check, the GCI conversion and the input and placement "
                  f"uncertainties are not supplied; ratio condition met: {c['grid_set']['met']}); "
                  f"monotone-grid diagnostic: {mc['pass']} pass, {mc['fail']} fail, {mc['unresolved']} unresolved; "
                  f"spread diagnostic with 3 x the grid spread: {lc['pass']} pass, {lc['fail']} fail, "
                  f"{lc['unresolved']} unresolved. |E| beyond 1.5 K + k u_val (ladder): "
                  f"{', '.join(f'{u}U' for u in c['outside_band_beyond_uncertainty']) or 'none'}. Rung: {c['rung']}.",
                  ""]
        n_table += 1
    meas_c = np.array(meas["mean_c"])
    sets = [("DC-07 fine (Table 1 heat, 0.812 m3/s)", out["dc07_fine"]["sensor_c"])]
    left_out = []
    for v, entry in out["variants"].items():
        for g, r in _all_runs(entry):
            name = f"{v}-{g}, {r['iterations']} it"
            if accepted(r):
                sets.append((name, r["sensor_c"]))
            else:
                left_out.append(name)
    lines += ["| Temperature set | Bias (K) | Mean abs error (K) | Max abs error (K) | Sensors within 1.5 K |",
              "|---|---:|---:|---:|---:|"]
    for name, vals in sets:
        e = np.array(vals) - meas_c
        lines.append(f"| {name} | {_f(e.mean())} | {_f(np.abs(e).mean())} | {_f(np.abs(e).max())} | "
                     f"{int((np.abs(e) <= out['band']['per_sensor_k']).sum())} of 12 |")
    lines += ["", f"Table {n_table}. Temperature sets against the 2-hour measured means (error only; no uncertainty)."
              + (f" Withheld, failed run checks: {'; '.join(left_out)}." if left_out else ""), ""]
    return "\n".join(lines) + "\n"


def plot(base: dict, out: dict) -> None:
    import matplotlib

    matplotlib.use("Agg")
    import matplotlib.pyplot as plt

    z0 = base["sensors"]["z0_m"]
    zs = np.array(base["sensors"]["Z_m"]) + z0
    zl = z0 + 0.01 * (np.arange(dc07.LINE_N) + 0.5)
    fig, ax = plt.subplots(figsize=(6.0, 5.0))
    ax.errorbar(out["measured"]["mean_c"], zs, xerr=out["band"]["per_sensor_k"], fmt="ks", ms=4,
                label="measured, 2 h mean (bar: 1.5 K band)")
    lines = [("DC-07 fine (Table 1, 0.812 m3/s)", out["dc07_fine"]["line_c"])]
    lines += [(f"{v} fine", e["runs"]["fine"]["line_c"]) for v, e in out["variants"].items()
              if "fine" in e["runs"] and accepted(e["runs"]["fine"])]     # failed runs are not compared
    for (name, vals), colour in zip(lines, ht.SERIES):
        ax.plot([np.nan if x is None else x for x in vals], zl, color=colour, lw=1.2, label=name)
    if out["status"]["failed_runs"]:
        ax.set_title("DC-07b runs that fail the run checks are not shown", fontsize=8)
    ax.set_xlabel("Temperature (degC)")
    ax.set_ylabel("z (m), line x = -10.81 m, y = 9.80 m")
    ax.set_ylim(0.9, 2.35)
    ax.set_xlim(19, 45)
    ax.grid(alpha=0.3)
    ax.legend(fontsize=7, loc="lower right")
    fig.tight_layout()
    fig.savefig(DOC / "profiles.png", dpi=110)
    plt.close(fig)


def main() -> None:
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("command", choices=["run", "extend", "reduce", "retable"])
    ap.add_argument("--root", type=Path, default=ht.DEFAULT_RUN_ROOT / "dc-07")
    ap.add_argument("--variant", choices=VARIANTS)
    ap.add_argument("--grid", choices=["coarse", "medium", "fine"])
    ap.add_argument("--iterations", type=int, help="override case.yaml (smoke runs); for extend, the new end")
    a = ap.parse_args()
    if a.command == "run":
        print(json.dumps(run(a.root, a.variant, a.grid, a.iterations), indent=1))
    elif a.command == "extend":
        print(json.dumps(extend(a.root, a.variant, a.grid, a.iterations), indent=1))
    elif a.command == "retable":
        retable()
    else:
        reduce(a.root)


if __name__ == "__main__":
    main()
