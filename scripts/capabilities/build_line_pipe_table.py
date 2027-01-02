"""Build the compact line pipe wall table, test its load grid, or run one direct case.

    python scripts/capabilities/build_line_pipe_table.py            # build and grid test
    python scripts/capabilities/build_line_pipe_table.py --direct --od-mm 300 \
        --grade X65 --pressure-mpa 15 --depth-m 500                  # one direct case

The calculation is ``build_line_pipe_sweep.evaluate`` (twelve checks, same
basis). For every catalogue size from NPS 2 to 48, grade and check the table
stores the required wall on a pressure or depth grid and, for every catalogue
wall, the utilisation per unit load. The builder confirms that utilisation is
linear in load to 1e-12, which makes ``load * k`` exact. The grid test solves
each interval directly at its quarter, half and three-quarter points and
reports the largest error of :func:`line_pipe_table.interpolate_load`.
Workers use low priority where supported. Use ``--workers`` to set their count.
"""

from __future__ import annotations

import argparse
import gzip
import json
import math
import os
import sys
import time
import warnings
from concurrent.futures import ProcessPoolExecutor
from pathlib import Path

import yaml

ROOT = Path(__file__).resolve().parents[2]
if __name__ == "__main__":
    sys.path.insert(0, str(ROOT))
    sys.path.insert(0, str(ROOT / "src"))

from digitalmodel import materials as catalog  # noqa: E402
from digitalmodel.common import validate  # noqa: E402
from digitalmodel.code_checks.dnv_os_f101 import PropagationValidityWarning  # noqa: E402
from digitalmodel.structural.analysis import line_pipe_table as lpt  # noqa: E402
from digitalmodel.structural.analysis.wall_thickness import PipeMaterial  # noqa: E402
from scripts.capabilities import build_line_pipe_sweep as sweep  # noqa: E402

INPUT = Path(__file__).with_name("line_pipe_table.yaml")
SCALE = 1e7  # required walls stored in units of 1e-7 mm (the sweep's rounding)
LINEARITY_TOL = 1e-12
FRACTIONS = (0.25, 0.5, 0.75)
# D/t values where a check's equation switches or stops being valid. The
# lookup never interpolates across them. API RP 1111 Sec. 4.3.1 changes burst
# equation at D/t = 15; DNV propagation is stated for 15 < D/t2 < 45.
BOUNDARIES = {
    ("API-RP-1111", "pressure"): [15.0],
    ("DNV-ST-F101", "propagation"): list(map(float, sweep.DNV_PROPAGATION_D_OVER_T2)),
}


def axis(spec):
    """Geometric grid from min to max through the anchors, 4 significant figures."""
    knots = sorted({spec["min"], spec["max"], *spec.get("anchors", [])})
    nodes = []
    for a, b in zip(knots, knots[1:]):
        n = math.ceil(math.log(b / a) / math.log(spec["max_ratio"]) - 1e-9)
        nodes += [float(f"{a * (b / a) ** (k / n):.4g}") for k in range(n)]
    return [float(x) for x in nodes + [knots[-1]]]


def sizes(spec):
    out = []
    for nps in catalog.list_nps():
        if not spec["min"] <= nps <= spec["max"]:
            continue
        labels = {}
        for label in catalog.available_schedules(nps):
            mm = round(catalog.wt_for_schedule(nps, label) * 25.4, 4)
            labels.setdefault(mm, []).append(label)
        walls = sorted({round(w * 25.4, 4) for w in catalog.available_walls(nps)})
        out.append(
            {
                "nps": nps if nps % 1 else int(nps),
                "od_mm": round(catalog.od_for_nps(nps) * 25.4, 4),
                "walls": [{"mm": mm, "labels": labels.get(mm, [])} for mm in walls],
            }
        )
    return out


def profiles(config):
    every = sweep.materials()
    names = list(config["grades"]) + (
        [sweep.EXAMPLE] if config["include_worked_example"] else []
    )
    return {
        name: every[name]
        if name in every
        else {
            "smys_mpa": catalog.get(name).smys_mpa,
            "smts_mpa": catalog.get(name).smts_mpa,
        }
        for name in names
    }


def _steel(name, strengths):
    return PipeMaterial(
        name.split()[0], strengths["smys_mpa"] * 1e6, strengths["smts_mpa"] * 1e6
    )


def _code(required, outside, errors):
    if required is not None:
        return round(round(required, 7) * SCALE)
    return lpt.UNSUPPORTED if outside and not errors else lpt.FAILED


def series(task):
    """One (size, profile, check): required walls at the loads, k per wall."""
    size, name, strengths, c, loads, probe = task
    warnings.simplefilter("ignore")
    steel, check = _steel(name, strengths), sweep.CHECKS[task[3]]
    bare = {"od_mm": size["od_mm"], "walls": []}
    codes, errors = [], []
    for load in loads:
        required, _, failed, outside = sweep.evaluate(bare, steel, check, load)
        codes.append(_code(required, outside, failed))
        errors += [f"{load:g}: {e['error']}" for e in failed]
    if probe:
        return codes, errors
    _, unit, _, _ = sweep.evaluate(size, steel, check, 1.0)
    # Linearity proof at the largest load: u(L) == L * u(1).
    _, top, _, _ = sweep.evaluate(size, steel, check, loads[-1])
    worst = max(
        (abs(b / (loads[-1] * a) - 1) for a, b in zip(unit, top) if a and b), default=0
    )
    if worst > LINEARITY_TOL:
        raise AssertionError(
            f"utilisation not linear in load ({worst:.3g}) for {task[:4]}"
        )
    return codes, errors, unit


def _nice():
    """Lower worker priority where the OS permits it."""
    try:
        os.nice(10)
    except (AttributeError, OSError):
        pass


def workers_default():
    """Reserve two cores when load is known, otherwise use one worker."""
    try:
        busy = math.ceil(os.getloadavg()[0])
    except (AttributeError, OSError):
        return 1
    cpus = os.cpu_count() or 2
    return max(1, min(cpus - 2, cpus - busy - 2))


def _run(tasks, workers):
    with ProcessPoolExecutor(workers, initializer=_nice) as pool:
        return list(pool.map(series, tasks, chunksize=4))


def build(config, workers):
    grid = {
        "pressure_mpa": axis(config["pressure_mpa"]),
        "depth_m": axis(config["depth_m"]),
    }
    pipes, grades = sizes(config["nps"]), profiles(config)
    checks = [
        dict(
            ch,
            load="pressure_mpa" if ch["state"] == "pressure" else "depth_m",
            d_over_t_boundaries=BOUNDARIES.get((ch["code"], ch["state"]), []),
        )
        for ch in sweep.CHECKS
    ]
    keys = [
        (s, g, c)
        for c in range(len(checks))
        for s in range(len(pipes))
        for g in range(len(grades))
    ]
    names = list(grades)
    tasks = [
        (pipes[s], names[g], grades[names[g]], c, grid[checks[c]["load"]], False)
        for s, g, c in keys
    ]
    started = time.perf_counter()
    results = _run(tasks, workers)
    seconds = time.perf_counter() - started
    required = [[[None] * len(grades) for _ in pipes] for _ in checks]
    k = [[[None] * len(grades) for _ in pipes] for _ in checks]
    errors = []
    for (s, g, c), (codes, failed, unit) in zip(keys, results):
        required[c][s][g] = codes
        k[c][s][g] = unit
        errors += [
            {"check": c, "nps": pipes[s]["nps"], "grade": names[g], "message": m}
            for m in failed
        ]
    # A check whose results equal an earlier check exactly is stored once.
    for c in range(len(checks)):
        for j in range(c):
            if (
                "same_as" not in checks[j]
                and required[j] == required[c]
                and k[j] == k[c]
            ):
                checks[c]["same_as"] = j
                required[c] = k[c] = None
                break
    table = {
        "format": "line-pipe-table/1",
        "built_by": "scripts/capabilities/build_line_pipe_table.py",
        "basis": sweep.BASIS,
        "units": {
            "od_mm": "mm",
            "required": "1e-7 mm; -1 unsupported, -2 failed",
            "k_per_unit_load": "utilisation per MPa (pressure) or per m (depth)",
        },
        "required_scale": SCALE,
        "checks": checks,
        "grades": grades,
        "sizes": pipes,
        "pressures_mpa": grid["pressure_mpa"],
        "depths_m": grid["depth_m"],
        "required": required,
        "k_per_unit_load": k,
        "errors": errors,
    }
    return table, seconds


def grid_test(table, workers):
    """Direct solves inside every load interval; largest interpolation error."""
    pipes, names = table["sizes"], list(table["grades"])
    tasks, where = [], []
    for c, check in enumerate(table["checks"]):
        if "same_as" in check:
            continue
        nodes = table[
            "pressures_mpa" if check["load"] == "pressure_mpa" else "depths_m"
        ]
        inner = [
            float(f"{a * (b / a) ** f:.6g}")
            for a, b in zip(nodes, nodes[1:])
            for f in FRACTIONS
        ]
        for s, size in enumerate(pipes):
            for g, name in enumerate(names):
                tasks.append((size, name, table["grades"][name], c, inner, True))
                where.append((c, s, g, nodes, inner))
    started = time.perf_counter()
    results = _run(tasks, workers)
    seconds = time.perf_counter() - started
    worst, refused, withheld, wrong_null = {"error": 0.0}, 0, 0, []
    for (c, s, g, nodes, inner), (codes, _) in zip(where, results):
        series_codes = table["required"][c][s][g]
        od = pipes[s]["od_mm"]
        bounds = table["checks"][c]["d_over_t_boundaries"]
        for load, code in zip(inner, codes):
            got, reason, _ = lpt.interpolate_load(
                nodes, series_codes, load, SCALE, od, bounds
            )
            exact = None if code < 0 else code / SCALE
            if got is None:
                refused += 1
                withheld += exact is not None
                continue
            if exact is None:
                wrong_null.append((c, pipes[s]["nps"], names[g], load))
                continue
            error = abs(got / exact - 1)
            if error > worst["error"]:
                worst = {
                    "error": error,
                    "check": c,
                    "nps": pipes[s]["nps"],
                    "grade": names[g],
                    "load": load,
                    "direct_mm": exact,
                    "table_mm": got,
                }
    return {
        "points": sum(len(w[4]) for w in where),
        "refused": refused,
        "refused_where_direct_answers": withheld,
        "answered_where_direct_has_none": len(wrong_null),
        "largest": worst,
        "seconds": round(seconds, 1),
    }


def direct(od_mm, grade, pressure_mpa, depth_m, config=None):
    """Solve for positive finite real OD, pressure and depth without grid limits.

    Grade must name a profile in the optional builder configuration dictionary
    or the default YAML. Each row identifies whether its check is an API proxy.
    The basis is the table's: seamless pipe only, no corrosion allowance.
    """
    od_mm = validate.positive("od_mm", od_mm)
    pressure_mpa = validate.positive("pressure_mpa", pressure_mpa)
    depth_m = validate.positive("depth_m", depth_m)
    if config is None:
        config = yaml.safe_load(INPUT.read_text())
    elif not isinstance(config, dict):
        raise TypeError("config must be a builder configuration dictionary")
    available = profiles(config)
    if not isinstance(grade, str) or grade not in available:
        raise ValueError("grade must name a configured material profile")
    strengths = available[grade]
    steel, pipe = _steel(grade, strengths), {"od_mm": od_mm, "walls": []}
    out = []
    for check in sweep.CHECKS:
        load = pressure_mpa if check["state"] == "pressure" else depth_m
        # Bisection probes outside the propagation limits. The sweep checks
        # the solved wall and reports an unsupported result where applicable.
        with warnings.catch_warnings():
            warnings.simplefilter("ignore", PropagationValidityWarning)
            required, _, failed, outside = sweep.evaluate(pipe, steel, check, load)
        out.append(
            {
                "code": check["code"],
                "state": check["state"],
                "api_proxy": check["api_proxy"],
                "required_mm": required,
                "reason": None
                if required is not None
                else ("unsupported" if outside and not failed else "failed"),
            }
        )
    return out


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--input", type=Path, default=INPUT)
    parser.add_argument("--workers", type=int, default=None)
    parser.add_argument("--no-grid-test", action="store_true")
    parser.add_argument("--direct", action="store_true")
    parser.add_argument("--od-mm", type=float)
    parser.add_argument("--grade")
    parser.add_argument("--pressure-mpa", type=float)
    parser.add_argument("--depth-m", type=float)
    args = parser.parse_args(argv)
    config = yaml.safe_load(args.input.read_text())
    if args.direct:
        for row in direct(
            args.od_mm, args.grade, args.pressure_mpa, args.depth_m, config
        ):
            print(json.dumps(row))
        return 0
    workers = args.workers or workers_default()
    table, seconds = build(config, workers)
    table["build"] = {"workers": workers, "seconds": round(seconds, 1)}
    status = 0
    if not args.no_grid_test:
        report = grid_test(table, workers)
        table["grid_test"] = report
        status = int(
            report["largest"]["error"] > config["tolerance"]
            or report["answered_where_direct_has_none"] > 0
        )
    out = ROOT / config["output"]
    out.parent.mkdir(parents=True, exist_ok=True)
    blob = json.dumps(table, allow_nan=False, separators=(",", ":")).encode()
    out.write_bytes(gzip.compress(blob, 9, mtime=0))
    walls = sum(len(s["walls"]) for s in table["sizes"])
    print(
        json.dumps(
            {
                "sizes": len(table["sizes"]),
                "walls": walls,
                "grades": len(table["grades"]),
                "pressures": len(table["pressures_mpa"]),
                "depths": len(table["depths_m"]),
                "errors": len(table["errors"]),
                "workers": workers,
                "build_seconds": round(seconds, 1),
                "bytes_gz": out.stat().st_size,
                "bytes_json": len(blob),
                "grid_test": table.get("grid_test"),
            },
            indent=1,
        )
    )
    return status


if __name__ == "__main__":
    sys.exit(main())
