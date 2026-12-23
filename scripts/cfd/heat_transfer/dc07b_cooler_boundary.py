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
    vroot.mkdir(parents=True, exist_ok=True)
    for name in ["ref"] + [f"mesh-{g}" for g in ("coarse", "medium", "fine")]:
        link = vroot / name
        if not link.exists() and (root / name).exists():
            link.symlink_to((root / name).resolve())
    return vroot


def terms_for(root: Path, base: dict) -> dict:
    return cooler_terms(base, dc07.cooler_log(root / "ref" / dc07.COOLER_LOG))


def run(root: Path, variant: str, grid: str, iterations: int | None = None) -> dict:
    base, _ = load()
    cfg = variant_cfg(base, variant, terms_for(root, base))
    if iterations:
        cfg["iterations"] = {g: iterations for g in cfg["iterations"]}
    case = dc07.setup(variant_root(root, variant), cfg, grid, "table1")
    _periodic_writes(case / "system/controlDict", cfg["iterations"][grid])
    env = ht.foam_env()
    split = cfg["decomposition"]
    ranks = split[0] * split[1] * split[2]
    ht.sh(case, env, "decomposePar", ["decomposePar", "-force"])
    seconds = ht.solve(case, env, "buoyantSimpleFoam", ranks)
    ht.sh(case, env, "reconstructPar", ["reconstructPar", "-latestTime"])
    cells = json.loads((case / "case_setup.json").read_text())["mesh"]["cells"]
    return ht.manifest(case, env, "buoyantSimpleFoam", ranks, split, seconds, cfg["iterations"][grid], cells)


def resume(case: Path) -> dict:
    """Continue a stopped run in place from its last decomposed write to the end time in its controlDict.

    Probe and patch rows written after that write are dropped, so the history has no repeated iterations.
    The wall time adds the last ClockTime of each stopped part. Only ``--root`` scratch files are removed.
    """
    times = [float(p.name) for p in (case / "processor0").iterdir() if re.fullmatch(r"\d+(\.\d+)?", p.name)]
    start = max(times)
    ctrl = case / "system/controlDict"
    text = ctrl.read_text()
    end = int(re.search(r"\bendTime\s+(\d+);", text).group(1))
    if start >= end:
        raise RuntimeError(f"{case.name} already at {start}")
    ctrl.write_text(re.sub(r"\bstartFrom\s+\w+;", "startFrom latestTime;", text))
    for folder in (case / "postProcessing").glob("*/*"):
        if float(folder.name) >= start:          # written by a stopped resume of this same start
            shutil.rmtree(folder)
            continue
        for dat in folder.iterdir():
            lines = dat.read_text().splitlines(keepends=True)
            dat.write_text("".join(ln for ln in lines if ln.startswith("#") or not ln.strip()
                                   or float(ln.split()[0]) <= start))
    log = case / "log.buoyantSimpleFoam"
    parts = sorted(case.glob("log.buoyantSimpleFoam.part*"))
    log.rename(case / f"log.buoyantSimpleFoam.part{len(parts) + 1}")
    before = sum(float(m[-1]) for p in case.glob("log.buoyantSimpleFoam.part*")
                 if (m := re.findall(r"ClockTime = ([\d.]+) s", p.read_text(errors="replace"))))
    setup_rec = json.loads((case / "case_setup.json").read_text())
    prior = json.loads((case / "manifest.json").read_text())["solver_wall_s"] if "extended_from" in setup_rec else 0.0
    env = ht.foam_env()
    split = dc07.load()["decomposition"]
    ranks = split[0] * split[1] * split[2]
    seconds = ht.solve(case, env, "buoyantSimpleFoam", ranks)
    ht.sh(case, env, "reconstructPar", ["reconstructPar", "-latestTime"])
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
    first = json.loads((src / "manifest.json").read_text())
    ht.fresh(dst)
    dst.rmdir()
    shutil.copytree(src, dst, ignore=shutil.ignore_patterns("processor*"))
    (dst / "log.buoyantSimpleFoam").rename(dst / "log.buoyantSimpleFoam.first")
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
    verdicts = [r["check"]["verdict"] for r in rows]
    return {"rows": rows, "mean_bias": bias, "mean_abs_error_k": float(np.abs(e).mean()),
            "max_abs_error_k": float(np.abs(e).max()), "rms_error_k": float(np.sqrt((e ** 2).mean())),
            "within_band_before_uncertainty": int((np.abs(e) <= band["per_sensor_k"]).sum()),
            "outside_band_beyond_uncertainty": [r["unit"] for r in rows
                                                if abs(r["E_k"]) - r["check"]["k_u_val"] > band["per_sensor_k"]],
            "verdict_counts": {v: verdicts.count(v) for v in ("pass", "fail", "unresolved")},
            "rung": "pass" if all(v == "pass" for v in verdicts) and bias["verdict"] == "pass" else
                    ("fail" if "fail" in verdicts or bias["verdict"] == "fail" else "unresolved")}


def reduce(root: Path) -> dict:
    base, own = load()
    band = own["band"]
    meas = dc07.sensor_log(root / "ref" / dc07.SENSOR_FILE)
    terms = terms_for(root, base)
    dc07_res = json.loads((dc07.DOC / "results.json").read_text())
    baseline = {g: dc07_res["runs"][f"table1-{g}"] for g in base["grid"]["levels"]}
    out: dict = {"cooler_terms": terms, "measured": meas, "band": band, "variants": {}}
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
        entry: dict = {"cooler": cfg["cooler"], "power_w": sum(r[3] for r in cfg["table1"]),
                       "runs": sets.get(main, {}), "iterations": "extended" if main != variant else "as DC-07",
                       "other_runs": {k: v for k, v in sets.items() if k != main}}
        if len(entry["runs"]) == len(grids):
            entry["comparison"] = assess(base, band, meas, entry["runs"], cfg["cooler"]["supply_k"] - 273.15)
        first = sets.get(variant, {})
        if main != variant and len(first) == len(grids):
            entry["comparison_first_runs"] = assess(base, band, meas, first, cfg["cooler"]["supply_k"] - 273.15)
        out["variants"][variant] = entry
    out["dc07_fine"] = {"sensor_c": baseline["fine"]["sensor_c"],
                        "line_c": baseline["fine"]["line_c"], "return_c": baseline["fine"]["return_c"]}
    ht.write_json(DOC / "results.json", out)
    write_tables(base, out)
    plot(base, out)
    return out


def _f(x: float, n: int = 2) -> str:
    return f"{x:.{n}f}"


def write_tables(base: dict, out: dict) -> None:
    t, meas = out["cooler_terms"], out["measured"]
    lines = ["# DC-07b results (generated by `dc07b_cooler_boundary.py reduce`; do not edit)", "",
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
              "Max probe drift (K) | Solver wall time (s) |", "|---|---:|---:|---:|---:|---:|---:|---:|---:|"]
    for v, entry in out["variants"].items():
        every = [(g, r) for g, r in entry["runs"].items()]
        every += [(g, r) for runs in entry["other_runs"].values() for g, r in runs.items()]
        for g, r in sorted(every, key=lambda x: (x[1]["iterations"], GRIDS.index(x[0]))):
            bal = 100 * (r["cooler_heat_w"] - r["power_w"]) / r["power_w"]
            lines.append(f"| {v}-{g}, {r['iterations']} it | {r['cells']} | {_f(r['power_w'], 1)} | {_f(entry['cooler']['flow_m3_s'], 4)} | "
                         f"{_f(r['cooler_heat_w'], 1)} | {_f(bal)} | {_f(r['return_c'])} | "
                         f"{_f(max(abs(x) for x in r['sensor_drift_k']), 3)} | "
                         f"{_f(r['manifest']['solver_wall_s'], 0)} |")
    lines += ["", "Table 2. Runs (it: iterations; drift is the change between the last two 1 000-iteration "
              "windows; wall time includes the first 4 000 iterations of an extended run).", ""]
    cols = [(v, g) for v, e in out["variants"].items() for g in e["runs"]]
    head = ["U", "Measured (degC)", "DC-07 fine (degC)"] + [f"{v}-{g}" for v, g in cols]
    lines += ["| " + " | ".join(head) + " |", "|" + "---:|" * len(head)]
    for i, u in enumerate(meas["unit"]):
        row = [str(u), _f(meas["mean_c"][i]), _f(out["dc07_fine"]["sensor_c"][i])]
        row += [_f(out["variants"][v]["runs"][g]["sensor_c"][i]) for v, g in cols]
        lines.append("| " + " | ".join(row) + " |")
    lines += ["", "Table 3. Rack-3 rear temperatures (mean of the last 1 000 iterations).", ""]
    head = ["U"] + [f"{v}-{g}" for v, g in cols]
    lines += ["| " + " | ".join(head) + " |", "|" + "---:|" * len(head)]
    for i, u in enumerate(meas["unit"]):
        lines.append("| " + " | ".join([str(u)] + [_f(out["variants"][v]["runs"][g]["sensitivity_k"][i])
                                                    for v, g in cols]) + " |")
    lines += ["", "Table 4. Sensitivity: variant minus DC-07 (Table 1 inputs) on the same grid (K).", ""]
    for v, entry in out["variants"].items():
        c = entry.get("comparison")
        if not c:
            continue
        lines += ["| U | E fine (K) | Grid status | U_num (K) | k u_val (K) | |E| + k u_val (K) | "
                  "Verdict (1 K sensor) | Verdict (2 K sensor) |", "|---:|---:|---|---:|---:|---:|---|---|"]
        for r in c["rows"]:
            ch = r["check"]
            lines.append(f"| {r['unit']} | {_f(r['E_k'])} | {r['numerical']['status'].split(':')[0]} | "
                         f"{_f(r['numerical']['U_num_k'])} | {_f(ch['k_u_val'])} | {_f(abs(ch['E']) + ch['k_u_val'])} | "
                         f"{ch['verdict']} | {r['check_alt_accuracy']['verdict']} |")
        b = c["mean_bias"]
        vc = c["verdict_counts"]
        lines += ["", f"Table {5 if v == VARIANTS[0] else 6}. {v}: fine-grid error against the 1.5 K band, "
                  f"k = {out['band']['coverage_k']}. Mean bias {_f(b['E'])} K against 0.5 K: k u_val = "
                  f"{_f(b['k_u_val'])} K, {b['verdict']}. Mean |E| {_f(c['mean_abs_error_k'])} K, max |E| "
                  f"{_f(c['max_abs_error_k'])} K, {c['within_band_before_uncertainty']} of 12 within 1.5 K before "
                  f"uncertainty. Sensors: {vc['pass']} pass, {vc['fail']} fail, {vc['unresolved']} unresolved. "
                  f"|E| beyond 1.5 K + k u_val: "
                  f"{', '.join(f'{u}U' for u in c['outside_band_beyond_uncertainty']) or 'none'}. Rung: {c['rung']}.",
                  ""]
    meas_c = np.array(meas["mean_c"])
    sets = [("DC-07 fine (Table 1 heat, 0.812 m3/s)", out["dc07_fine"]["sensor_c"])]
    for v, entry in out["variants"].items():
        sets += [(f"{v}-{g}, {r['iterations']} it", r["sensor_c"]) for g, r in entry["runs"].items()]
        sets += [(f"{v}-{g}, {r['iterations']} it", r["sensor_c"]) for runs in entry["other_runs"].values()
                 for g, r in runs.items()]
    lines += ["| Temperature set | Bias (K) | Mean abs error (K) | Max abs error (K) | Sensors within 1.5 K |",
              "|---|---:|---:|---:|---:|"]
    for name, vals in sets:
        e = np.array(vals) - meas_c
        lines.append(f"| {name} | {_f(e.mean())} | {_f(np.abs(e).mean())} | {_f(np.abs(e).max())} | "
                     f"{int((np.abs(e) <= out['band']['per_sensor_k']).sum())} of 12 |")
    lines += ["", "Table 7. Every temperature set against the 2-hour measured means (error only; no uncertainty).", ""]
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
    lines += [(f"{v} fine", e["runs"]["fine"]["line_c"]) for v, e in out["variants"].items() if "fine" in e["runs"]]
    for (name, vals), colour in zip(lines, ht.SERIES):
        ax.plot([np.nan if x is None else x for x in vals], zl, color=colour, lw=1.2, label=name)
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
    ap.add_argument("command", choices=["run", "extend", "resume", "reduce"])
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
    else:
        reduce(a.root)


if __name__ == "__main__":
    main()
