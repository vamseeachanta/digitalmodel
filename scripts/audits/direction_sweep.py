#!/usr/bin/env python3
"""Offline, opt-in direction audit of valid inputs to public digitalmodel functions.

The input sweep (#5364) replaced one input with a bad value. This sweep keeps
every input valid: it scales one load-like or strength-like input at a time
over a realistic range and records whether utilisations, lives, capacities,
safety factors and verdicts move the way the physics requires. It reuses the
discovery, test-call parsing and process isolation of ``input_sweep.py``.

Run with Python 3.12 on Linux. Only the controller writes the CSV.
"""

from __future__ import annotations

import argparse
import csv
import importlib
import importlib.util
import inspect
import math
import multiprocessing as mp
import os
import re
import sys
import warnings
from collections import Counter
from concurrent.futures import ProcessPoolExecutor
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CSV = ROOT / "docs/audits/direction-sweep-2026-12-20.csv"
_spec = importlib.util.spec_from_file_location(
    "input_sweep", Path(__file__).with_name("input_sweep.py")
)
sweep = importlib.util.module_from_spec(_spec)
sys.modules["input_sweep"] = sweep  # records must pickle across processes
_spec.loader.exec_module(sweep)

COLUMNS = (
    "module",
    "function",
    "input",
    "output",
    "expected",
    "observed",
    "effect",
    "size",
    "status",
)
# One input at a time, from 70 % to 130 % of the test value; --dense widens
# this to 16 geometric steps from 50 % to 200 %, plus the test value.
FACTORS = (0.7, 0.85, 1.0, 1.15, 1.3)
DENSE = tuple(sorted({1.0, *(round(0.5 * 4 ** (i / 15), 4) for i in range(16))}))

# Inputs whose increase must not make a design safer.
LOAD = re.compile(
    r"(?:^|_)(?:load|loads|force|tension|moment|torque|shear|pressure|press|p_?i|"
    r"p_?e|p_?int|p_?ext|dp|depth|wd|water_depth|stress|stress_range|range|"
    r"delta_?s|cycles|n_?cycles|corrosion|corr|metal_loss|loss|defect_depth|"
    r"d_?defect|hs|h_?s|wave_height|velocity|speed|weight|mass|"
    r"demand|bending|axial|deflection|strain|offset|displacement)(?:_|$)",
    re.I,
)
# Inputs whose increase must not make a design weaker.
STRENGTH = re.compile(
    r"(?:^|_)(?:thickness|wall|yield|smys|smts|uts|strength|grade|sigma_?y|f_?y|f_?u)"
    r"(?:_|$)|^(?:t|wt|fy|fu|t_?nom|t_?wall|t_?measured|t_?actual|t_?mm|t_?in|t_?m)$",
    re.I,
)
# Single letters and unit suffixes (_t, _n, _v) are not used: they name tonnes,
# newtons and volts as often as a thickness, a cycle count or a velocity.
NOT_LOAD = re.compile(
    r"allow|limit|capacity|resist|rated|factor|ultimate|available|max|^f_?r", re.I
)
# A required or minimum thickness is a demand: more of it leaves less margin.
REQUIRED = re.compile(
    r"(?:^|_)(?:min|minimum|req|required|retire|retirement)(?:_|$)", re.I
)

# A bare "ratio" can be demand over capacity or the reverse, so it is not used.
UTIL = re.compile(
    r"util|unity|(?:^|_)uc(?:_|$)|damage|usage|demand_to|demand_capacity", re.I
)
LIFE = re.compile(
    r"life|years|cycles_to_failure|endurance|allowable_cycles|^n_allow", re.I
)
CAPACITY = re.compile(
    r"capacity|resistance|allowable|burst|collapse|strength|mawp|maop|max_pressure",
    re.I,
)
SAFETY = re.compile(
    r"safety_factor|(?:^|_)sf(?:_|$)|margin|reserve|(?:^|_)fos(?:_|$)", re.I
)

EXPECT = {
    # (input class, output class): +1 non-decreasing, -1 non-increasing
    ("load", "util"): 1,
    ("load", "life"): -1,
    ("load", "safety"): -1,
    ("strength", "util"): -1,
    ("strength", "life"): 1,
    ("strength", "safety"): 1,
    ("strength", "capacity"): 1,
}


def classify_input(name: str) -> str | None:
    if STRENGTH.search(name) and REQUIRED.search(name):
        return "load"
    if STRENGTH.search(name):
        return "strength"
    if LOAD.search(name) and not NOT_LOAD.search(name):
        return "load"
    return None


def classify_output(name: str) -> str | None:
    for kind, pattern in (
        ("safety", SAFETY),
        ("life", LIFE),
        ("capacity", CAPACITY),
        ("util", UTIL),
    ):
        if pattern.search(name):
            return kind
    return None


def last_name(path) -> str:
    names = [k for k in path if isinstance(k, str)]
    return names[-1] if names else ""


def direction(values, sign, base_index):
    """Largest step against *sign*, relative to the baseline, and the jump ratio."""
    base = abs(values[base_index]) or 1.0
    steps = [b - a for a, b in zip(values, values[1:])]
    wrong = max((-sign * s for s in steps), default=0.0)
    size = wrong / base if wrong > 1e-9 * base else 0.0
    moves = [abs(s) for s in steps]
    # A jump is one step at least 10 times each neighbouring step and over 5 %
    # of the baseline; a steep but smooth curve is not one.
    jump = 0.0
    for i, move in enumerate(moves):
        if move <= 0.05 * base:
            continue
        near = [moves[j] for j in (i - 1, i + 1) if 0 <= j < len(moves)]
        ratio = move / max(near) if near and max(near) > 0 else math.inf
        jump = max(jump, ratio)
    return size, jump


def verdict_flip(verdicts, kind):
    """A larger load must not turn a fail into a pass; strength the reverse."""
    seq = list(verdicts)
    for a, b in zip(seq, seq[1:]):
        if kind == "load" and a is False and b is True:
            return True
        if kind == "strength" and a is True and b is False:
            return True
    return False


def probe(fn, samples, seconds, counts):
    baseline = None
    for source, bound in sweep.inputs(fn, samples):
        numbers = {
            p: x for p, x in sweep.leaves(bound.arguments) if type(x) in (int, float)
        }
        if not 1 <= len(numbers) <= 40 or not sweep.finite(numbers.values()):
            continue
        valid = sweep.isolated(seconds, sweep.invoke, fn, bound)
        if isinstance(valid, str) or not valid or not sweep.finite(valid.values()):
            if isinstance(valid, str) and valid in (
                "timeout",
                "crash",
                "PermissionError",
            ):
                break
            continue
        baseline = source, bound, numbers, valid
        break
    if baseline is None:
        return []
    source, bound, numbers, valid = baseline
    counts["baselines"] += 1
    outputs = {
        p: classify_output(last_name(p) or "result")
        for p, v in valid.items()
        if isinstance(v, float) or isinstance(v, int)
    }
    verdict_paths = [p for p, v in valid.items() if sweep.verdict(p, v) is not None]
    if not any(outputs.values()) and not verdict_paths:
        counts["no classified output"] += 1
        return []
    rows = []
    for path, x in numbers.items():
        kind = classify_input(last_name(path))
        if kind is None or x == 0:
            continue
        # An integer input is rounded; a value that rounds onto another is
        # dropped, not the whole series.
        samples = []
        for factor in FACTORS:
            value = round(x * factor) if type(x) is int else x * factor
            if value not in samples:
                samples.append(value)
        if len(samples) < 3:
            counts["too few distinct values"] += 1
            continue
        series = []
        for value in samples:
            result = (
                valid
                if value == x
                else sweep.isolated(seconds, sweep.invoke, fn, bound, path, value)
            )
            counts["calls"] += 1
            if isinstance(result, str):
                break
            series.append(result)
        if len(series) != len(samples):
            counts["incomplete series"] += 1
            continue
        base_index = samples.index(x)
        for out, out_kind in outputs.items():
            sign = EXPECT.get((kind, out_kind))
            if sign is None:
                continue
            values = [r.get(out) for r in series]
            if not all(
                isinstance(v, (int, float)) and math.isfinite(v) for v in values
            ):
                continue
            size, jump = direction(values, sign, base_index)
            observed = " ".join(f"{v:.6g}" for v in values)
            expected = ("rises" if sign > 0 else "falls") + " or holds"
            name = sweep.label(out) or "result"
            if size > 0:
                rows.append(
                    (
                        sweep.label(path),
                        name,
                        expected,
                        observed,
                        "wrong direction",
                        f"{size:.4g}",
                    )
                )
            elif jump >= 10:
                rows.append(
                    (sweep.label(path), name, expected, observed, "jump", f"{jump:.3g}")
                )
        for out in verdict_paths:
            verdicts = [sweep.verdict(out, r.get(out)) for r in series]
            if None in verdicts:
                continue
            if verdict_flip(verdicts, kind):
                expected = "fail stays fail" if kind == "load" else "pass stays pass"
                observed = " ".join("pass" if v else "fail" for v in verdicts)
                rows.append(
                    (
                        sweep.label(path),
                        sweep.label(out) or "result",
                        expected,
                        observed,
                        "verdict reversed",
                        "",
                    )
                )
    counts["functions with findings"] += bool(rows)
    return rows


def audit_module(module, cases, seconds):
    with open(os.devnull, "w", encoding="utf-8") as sink:
        os.dup2(sink.fileno(), 1)
        os.dup2(sink.fileno(), 2)
    sys.dont_write_bytecode = True
    sys.addaudithook(sweep.guard)
    warnings.simplefilter("ignore")
    mod = importlib.import_module(module)
    rows, counts = [], Counter()
    for name, samples in cases.items():
        fn = vars(mod).get(name)
        if not inspect.isfunction(fn) or fn.__module__ != module:
            continue
        try:
            for row in probe(fn, samples, seconds, counts):
                rows.append((module, name, *row, "open"))
        except Exception as exc:
            counts["unsupported " + type(exc).__name__] += 1
    return rows, counts


def audit(job):
    module, cases, seconds = job
    outcome = sweep.isolated(
        30 + len(cases) * seconds * 12, audit_module, module, cases, seconds
    )
    if isinstance(outcome, str):
        return [], Counter({"module " + outcome: 1})
    return outcome


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output", type=Path, default=CSV)
    parser.add_argument("--timeout", type=float, default=3.0, help="seconds per call")
    parser.add_argument("--workers", type=int, default=4)
    parser.add_argument("--module", default="digitalmodel", help="dotted module prefix")
    parser.add_argument(
        "--dense",
        action="store_true",
        help="16 geometric steps from 50 %% to 200 %%, plus the test value",
    )
    args = parser.parse_args()
    if args.dense:
        global FACTORS
        FACTORS = DENSE
    if args.module != "digitalmodel" and args.output.resolve() == CSV:
        parser.error("choose --output for a partial run to preserve the full audit")
    if args.timeout <= 0 or not math.isfinite(args.timeout):
        parser.error("timeout must be finite and positive")
    sys.path.insert(0, str(ROOT / "src"))
    modules = {
        m: names
        for m, names in sweep.discover(ROOT / "src/digitalmodel")
        if m == args.module or m.startswith(args.module + ".")
    }
    if not modules:
        parser.error("no matching modules")
    cases = sweep.examples(ROOT / "tests", modules)
    jobs = [
        (m, {n: cases[m, n] for n in names}, args.timeout)
        for m, names in modules.items()
    ]
    for key in (
        "OPENBLAS_NUM_THREADS",
        "MKL_NUM_THREADS",
        "OMP_NUM_THREADS",
        "NUMEXPR_NUM_THREADS",
    ):
        os.environ[key] = "1"
    for dependency in ("numpy", "scipy.optimize", "scipy.stats", "pandas"):
        try:
            importlib.import_module(dependency)
        except ImportError:
            pass
    counts, rows = Counter(), []
    with ProcessPoolExecutor(args.workers, mp_context=mp.get_context("fork")) as pool:
        for found, stats in pool.map(audit, jobs):
            counts.update(stats)
            rows.extend(found)
    with args.output.open("w", encoding="utf-8", newline="") as file:
        writer = csv.writer(file, lineterminator="\n")
        writer.writerow(COLUMNS)
        writer.writerows(sorted(rows))
    print(dict(counts))
    effects = Counter(r[6] for r in rows)
    print(
        f"{counts['baselines']} baselines, {len({r[:2] for r in rows})} functions "
        f"with {len(rows)} findings: {dict(effects)}"
    )


if __name__ == "__main__":
    main()
