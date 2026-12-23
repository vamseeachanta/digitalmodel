"""DC-07b: does the cooler boundary explain the rung-7 (DC-07) miss? Two variants on the DC-07 grids.

DC-07 removes the 1 999 W Table 1 load with 0.812 m3/s of cooler air, so its return air is about 2.1 K
above the supply; the cooler log shows 4.62 K. This script sets the cooler boundary from the log in two
ways and reruns the DC-07 grids with everything else unchanged:

- ``cooler_balance``: Table 1 heat, cooler flow from the energy balance on the logged supply and return.
- ``log_load``: DC-07 cooler flow, heat load implied by the logged rise at that flow (all servers scaled).

usage: dc07b_cooler_boundary.py run    --root DIR --variant V --grid coarse|medium|fine
       dc07b_cooler_boundary.py extend --root DIR --variant V --grid G --iterations N
       dc07b_cooler_boundary.py resume --root DIR --variant V --grid G [--extended]   (after a stop)
       dc07b_cooler_boundary.py reduce --root DIR
       dc07b_cooler_boundary.py retable                 (stored runs, checks and tables again; no solver)

``DIR`` is a DC-07 root that already holds ``ref`` (``dc07_data_centre.py fetch``) and ``mesh-<grid>``
(``dc07_data_centre.py geometry`` and ``mesh``). Each variant runs in ``DIR/<variant>``, which links to
them. The DC-07 numbers are read from its results.json and are not changed.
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
# the history files the DC-07 set-up's function objects write; resume edits no other file
DRIVER_HISTORIES = {"sensors": ("T", "U"), **{f"inrow{side}{kind}": ("surfaceFieldValue.dat",)
                                              for side in ("Inlet", "Outlet") for kind in ("Flow", "T")}}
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
    cells = json.loads((case / "case_setup.json").read_text())["mesh"]["cells"]
    return ht.manifest(case, env, "buoyantSimpleFoam", ranks, split, seconds, cfg["iterations"][grid], cells)


def _clock(log: Path) -> float:
    """Last ClockTime (s) of a solver log; 0 when the log has none."""
    m = re.findall(r"ClockTime = ([\d.]+) s", log.read_text(errors="replace"))
    return float(m[-1]) if m else 0.0


def _own_parts(case: Path) -> list[Path]:
    """Stopped parts of this case's own solve (an extension's inherited logs are named differently)."""
    return sorted(case.glob(f"{SOLVER_LOG}.part*"), key=lambda p: int(re.sub(r"\D", "", p.name.split("part")[-1]) or 0))


def _time_name(name: str) -> bool:
    return re.fullmatch(r"\d+(\.\d+)?", name) is not None


def _real_dir(path: Path, case: Path) -> bool:
    """A directory that is not a link and lies inside ``case``."""
    return path.is_dir() and not path.is_symlink() and path.resolve().is_relative_to(case.resolve())


def _real_file(path: Path, case: Path) -> bool:
    """A regular file that is not a link, in a folder that resolves inside ``case``."""
    return path.is_file() and not path.is_symlink() and path.resolve().is_relative_to(case.resolve())


FOAM_HEADER = re.compile(rb"FoamFile\s*\{")
FOAM_END = re.compile(rb"//\s*\*{20,}\s*//\s*$")       # the divider OpenFOAM writes after every field


def _complete_field(path: Path) -> bool:
    """A field file with OpenFOAM's header and its closing divider, so not empty and not cut short.

    This cannot prove that the solver reads the data between them; a resume that fails is undone (resume).
    """
    data = path.read_bytes()
    return FOAM_HEADER.search(data[:4096]) is not None and FOAM_END.search(data[-512:]) is not None


def _trimmed(path: Path, start: float) -> str:
    """The text of a history file without its rows after ``start``; raises on a row it cannot read."""
    keep = []
    for ln in path.read_text().splitlines(keepends=True):
        if ln.startswith("#") or not ln.strip():
            keep.append(ln)
            continue
        try:
            t = float(ln.split()[0])
        except ValueError as exc:
            raise RuntimeError(f"{path}: unreadable row {ln.strip()[:40]!r}") from exc
        if t <= start:
            keep.append(ln)
    return "".join(keep)


def resume_plan(case: Path) -> dict:
    """Check that ``case`` is a stopped run of this driver with a usable checkpoint; changes nothing.

    The checkpoint is the newest time that every processor of the full decomposition wrote with every
    field of the case's ``0`` directory. A processor set that is incomplete, or a processor holding a
    newer time than the others (a partial write), is refused. Returns the restart time, the end
    iteration, the set-up record, the new text of each driver history to trim and the driver history
    files written after the restart.
    """
    setup_path = case / "case_setup.json"
    if not setup_path.is_file():
        raise RuntimeError(f"{case} has no case_setup.json: not a run written by this driver")
    setup_rec = json.loads(setup_path.read_text())
    if "mesh" not in setup_rec or "iterations" not in setup_rec:
        raise RuntimeError(f"{setup_path} is not a DC-07 set-up record")
    ctrl = case / "system/controlDict"
    if not _real_dir(case / "system", case) or not _real_file(ctrl, case):
        raise RuntimeError(f"{ctrl} is a link, outside the case or missing; not edited")
    for name in ("manifest.json", SOLVER_LOG):
        if (case / name).is_symlink():
            raise RuntimeError(f"{case / name} is a link; not edited")
    split = dc07.load()["decomposition"]
    ranks = split[0] * split[1] * split[2]
    want = {f"processor{i}" for i in range(ranks)}
    have = {p.name for p in case.glob("processor*") if re.fullmatch(r"processor\d+", p.name)}
    if have != want:
        raise RuntimeError(f"{case}: processor set {sorted(have)} is not the {ranks}-rank decomposition "
                           f"(missing {sorted(want - have)}, extra {sorted(have - want)})")
    procs = [case / f"processor{i}" for i in range(ranks)]
    if not all(_real_dir(p, case) for p in procs):
        raise RuntimeError(f"{case}: a processor directory is a link or not a directory")
    zero = case / "0"
    fields = sorted(f.name for f in zero.iterdir() if f.is_file() and not f.name.startswith(".")) \
        if _real_dir(zero, case) else []
    if not fields:
        raise RuntimeError(f"{case} has no 0 directory naming the fields a checkpoint needs")
    latest = []
    for proc in procs:
        stamps = [p.name for p in proc.iterdir() if p.is_dir() and _time_name(p.name) and float(p.name) > 0]
        if not stamps:
            raise RuntimeError(f"{proc} holds no written time")
        latest.append(max(stamps, key=float))
    if len({float(t) for t in latest}) != 1:
        raise RuntimeError(f"{case}: processors end at different times {sorted(set(latest), key=float)} "
                           "(a partial write); not resumed")
    start_name = latest[0]
    start = float(start_name)
    for proc in procs:
        missing = [f for f in fields if not _real_file(proc / start_name / f, case)]
        if not _real_dir(proc / start_name, case) or missing:
            raise RuntimeError(f"{proc / start_name} lacks fields {missing}")
        cut = [f for f in fields if not _complete_field(proc / start_name / f)]
        if cut:
            raise RuntimeError(f"{proc / start_name}: fields {cut} lack the OpenFOAM header or end divider "
                               "(empty or cut short); not resumed")
    text = ctrl.read_text()
    end = int(re.search(r"\bendTime\s+(\d+);", text).group(1))
    if end != setup_rec["iterations"]:
        raise RuntimeError(f"{case}: endTime {end} differs from the set-up's {setup_rec['iterations']} iterations")
    if start >= end:
        raise RuntimeError(f"{case.name} already at {start}")
    if not (case / SOLVER_LOG).is_file():
        raise RuntimeError(f"{case} has no {SOLVER_LOG} from the stopped solve")
    post = case / "postProcessing"
    trim, drop = {}, []
    if post.exists() or post.is_symlink():
        if not _real_dir(post, case):
            raise RuntimeError(f"{post} is a link or not a directory")
        for func, names in DRIVER_HISTORIES.items():
            fdir = post / func
            if not (fdir.exists() or fdir.is_symlink()):
                continue
            if not _real_dir(fdir, case):
                raise RuntimeError(f"{fdir} is a link or not a directory")
            for folder in sorted(fdir.iterdir()):
                if not _time_name(folder.name):
                    continue
                if not _real_dir(folder, case):
                    raise RuntimeError(f"{folder} is a link or not a directory")
                for name in names:
                    path = folder / name
                    if path.is_symlink():
                        raise RuntimeError(f"{path} is a link; not edited")
                    if not path.is_file():
                        continue
                    if float(folder.name) >= start:      # written by a stopped resume of this same start
                        drop.append(path)
                    else:
                        trim[path] = _trimmed(path, start)
    return {"start": start, "start_name": start_name, "end": end, "setup": setup_rec, "trim": trim,
            "drop": drop, "ranks": ranks, "split": split}


def _restart_at(text: str, start_name: str) -> str:
    """controlDict text that restarts at the validated time, not at whatever time is newest."""
    text = re.sub(r"\bstartFrom\s+\w+;", "startFrom startTime;", text)
    if re.search(r"\bstartTime\s+[^;]+;", text):
        return re.sub(r"\bstartTime\s+[^;]+;", f"startTime {start_name};", text, count=1)
    return text.replace("startFrom startTime;", f"startFrom startTime;\nstartTime {start_name};", 1)


def resume(case: Path) -> dict:
    """Continue a stopped run in place from its validated checkpoint to the end time in its controlDict.

    Ownership, the processor set, the checkpoint's field files (header and end divider) and the files to
    be edited (no links, nothing outside the case) are checked before anything is changed; the restart
    time is written into controlDict explicitly. If the solve or the reconstruction then fails, controlDict,
    the histories and the log name are put back as they were, so a failed restart loses no history. Only the driver's own history files (DRIVER_HISTORIES)
    are edited: their rows after the restart are dropped, so the history has no repeated iterations, and
    the same files written after the restart are removed. Other files are left alone. The wall time adds
    the last ClockTime of each stopped part of this case's own solve; for an extension, the time of the
    run it was copied from enters once, through its manifest.
    """
    plan = resume_plan(case)
    end, setup_rec = plan["end"], plan["setup"]
    ctrl = case / "system/controlDict"
    prior = json.loads((case / "manifest.json").read_text())["solver_wall_s"] if "extended_from" in setup_rec else 0.0
    saved = {p: p.read_bytes() for p in [ctrl, *plan["drop"], *plan["trim"]]}
    part = case / f"{SOLVER_LOG}.part{len(_own_parts(case)) + 1}"
    try:
        ctrl.write_text(_restart_at(ctrl.read_text(), plan["start_name"]))
        for path in plan["drop"]:
            path.unlink()
        for path, text in plan["trim"].items():
            path.write_text(text)
        (case / SOLVER_LOG).rename(part)
        before = sum(_clock(p) for p in _own_parts(case))
        env = ht.foam_env()
        split, ranks = plan["split"], plan["ranks"]
        seconds = ht.solve(case, env, "buoyantSimpleFoam", ranks)
        ht.sh(case, env, "reconstructPar", ["reconstructPar", "-latestTime"])
    except BaseException:
        for path, data in saved.items():
            path.write_bytes(data)
        if part.is_file() and not (case / SOLVER_LOG).exists():      # the solver never started
            part.rename(case / SOLVER_LOG)
        raise
    return ht.manifest(case, env, "buoyantSimpleFoam", ranks, split, prior + before + seconds, end,
                       setup_rec["mesh"]["cells"])


def _periodic_writes(ctrl: Path, end: int, every: int = 1000) -> None:
    """Write the fields every ``every`` iterations (last two kept) so that a stopped run can be continued.

    Writing does not change a steady SIMPLE solution; DC-07 itself writes only at the end.
    """
    text = ctrl.read_text()
    text = re.sub(r"\bwriteInterval\s+\d+;", f"writeInterval {min(every, end)};", text, count=1)
    text = re.sub(r"\bpurgeWrite\s+\d+;", "purgeWrite 2;", text)
    ctrl.write_text(text)


def extend(root: Path, variant: str, grid: str, end: int) -> dict:
    """Continue a finished run to ``end`` iterations in DIR/<variant>-ext, keeping the original run.

    The copy restarts from the last written fields, so the probe history runs on from the first run.
    """
    src = root / variant / f"table1-{grid}"
    dst = root / f"{variant}-ext" / f"table1-{grid}"
    own = identity(variant) | {"grid": grid}
    if not dc07.owned_case(src, own):
        raise RuntimeError(f"{src} is not this script's {variant} {grid} run")
    if dst.parent.is_symlink():
        raise RuntimeError(f"{dst.parent} is a link; extensions are written only into a real folder")
    if dst.exists() or dst.is_symlink():
        if not (dc07.owned_case(dst, own) and "extended_from" in json.loads((dst / "case_setup.json").read_text())):
            raise RuntimeError(f"{dst} exists and is not this script's extension of {src}; remove it by hand")
        shutil.rmtree(dst)
    first = json.loads((src / "manifest.json").read_text())
    dst.parent.mkdir(parents=True, exist_ok=True)
    shutil.copytree(src, dst, ignore=shutil.ignore_patterns("processor*"))
    # the first run's logs: its time is in its manifest, so resume must not count its parts again
    (dst / SOLVER_LOG).rename(dst / f"{SOLVER_LOG}.first")
    for part in _own_parts(dst):
        part.rename(dst / part.name.replace(f"{SOLVER_LOG}.part", f"{SOLVER_LOG}.first.part"))
    ctrl = dst / "system/controlDict"
    text = ctrl.read_text()
    text = re.sub(r"\bstartFrom\s+\w+;", "startFrom latestTime;", text)
    text = re.sub(r"\bendTime\s+\d+;", f"endTime {end};", text)
    ctrl.write_text(text)
    _periodic_writes(ctrl, end)
    setup_rec = json.loads((dst / "case_setup.json").read_text())
    setup_rec |= {"iterations": end, "extended_from": first["iterations"]}
    (dst / "case_setup.json").write_text(json.dumps(setup_rec, indent=2))
    env = ht.foam_env()
    split = dc07.load()["decomposition"]
    ranks = split[0] * split[1] * split[2]
    ht.sh(dst, env, "decomposePar", ["decomposePar", "-force", "-latestTime"])
    seconds = ht.solve(dst, env, "buoyantSimpleFoam", ranks)
    ht.sh(dst, env, "reconstructPar", ["reconstructPar", "-latestTime"])
    return ht.manifest(dst, env, "buoyantSimpleFoam", ranks, split, first["solver_wall_s"] + seconds, end,
                       setup_rec["mesh"]["cells"])


# ---------------------------------------------------------------- reduce ---
def finished(case: Path) -> bool:
    """A run is finished when its manifest records the iterations its set-up asked for.

    An extended run carries the manifest of the run it was copied from until it finishes.
    """
    if not (case / "manifest.json").is_file() or not (case / "case_setup.json").is_file():
        return False
    return (json.loads((case / "manifest.json").read_text())["iterations"]
            == json.loads((case / "case_setup.json").read_text())["iterations"])


def assess(base: dict, band: dict, meas: dict, runs: dict[str, dict], supply_c: float) -> dict:
    """The rung-7 interval rule on one set of three grids (coarse, medium, fine)."""
    grids = list(base["grid"]["levels"])
    cells = [runs[g]["cells"] for g in grids]
    k = band["coverage_k"]
    rows = []
    for i, unit in enumerate(meas["unit"]):
        vals = [runs[g]["sensor_c"][i] for g in grids]
        num = dc07.numerical_uncertainty(cells, [v - supply_c for v in vals])
        u_num = math.hypot(num["u_num_k"], runs[grids[-1]]["sensor_half_range_k"][i])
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
    return isinstance(x, (int, float)) and not isinstance(x, bool) and math.isfinite(x)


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


def reduce(root: Path) -> dict:
    base, own = load()
    meas = dc07.sensor_log(root / "ref" / dc07.SENSOR_FILE)
    terms = terms_for(root, base)
    dc07_res = json.loads((dc07.DOC / "results.json").read_text())
    baseline = {g: dc07_res["runs"][f"table1-{g}"] for g in base["grid"]["levels"]}
    out: dict = {"cooler_terms": terms, "measured": meas, "variants": {}}
    grids = list(base["grid"]["levels"])
    for variant in VARIANTS:
        cfg = variant_cfg(base, variant, terms)
        sets = {}
        for folder in (variant, f"{variant}-ext"):
            runs = {}
            for g in grids:
                case = root / folder / f"table1-{g}"
                if finished(case):
                    rec = dc07.run_record(case, cfg)
                    rec["iterations"] = json.loads((case / "case_setup.json").read_text())["iterations"]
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
    out["dc07_fine"] = {"sensor_c": baseline["fine"]["sensor_c"],
                        "line_c": baseline["fine"]["line_c"], "return_c": baseline["fine"]["return_c"]}
    return finish(base, own, out)


def finish(base: dict, own: dict, out: dict) -> dict:
    evaluate(base, own, out)
    ht.write_json(DOC / "results.json", out)
    write_tables(base, out)
    plot(base, out)
    return out


def retable() -> dict:
    """Check the stored runs again and rewrite results.json, results.md and profiles.png (no solver)."""
    base, own = load()
    return finish(base, own, json.loads((DOC / "results.json").read_text()))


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


def write_tables(base: dict, out: dict) -> None:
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
              "first 4 000 iterations of an extended run).", ""]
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
                  "(ladder; unresolved unless the grid set has a constant refinement ratio of at least 1.3 and the "
                  f"grids converge monotonically, 0 < R < 1; ratio condition met: {c['grid_set']['met']}); "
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
    (DOC / "results.md").write_text("\n".join(lines) + "\n", encoding="utf-8")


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
    ap.add_argument("command", choices=["run", "extend", "resume", "reduce", "retable"])
    ap.add_argument("--root", type=Path, default=ht.DEFAULT_RUN_ROOT / "dc-07")
    ap.add_argument("--variant", choices=VARIANTS)
    ap.add_argument("--grid", choices=["coarse", "medium", "fine"])
    ap.add_argument("--iterations", type=int, help="override case.yaml (smoke runs); for extend, the new end")
    ap.add_argument("--extended", action="store_true", help="resume: the run in DIR/<variant>-ext")
    a = ap.parse_args()
    if a.command == "run":
        print(json.dumps(run(a.root, a.variant, a.grid, a.iterations), indent=1))
    elif a.command == "resume":
        folder = a.variant + ("-ext" if a.extended else "")
        print(json.dumps(resume(a.root / folder / f"table1-{a.grid}"), indent=1))
    elif a.command == "extend":
        print(json.dumps(extend(a.root, a.variant, a.grid, a.iterations), indent=1))
    elif a.command == "retable":
        retable()
    else:
        reduce(a.root)


if __name__ == "__main__":
    main()
