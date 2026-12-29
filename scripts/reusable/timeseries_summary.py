#!/usr/bin/env python3
"""Summarize one numeric time history per CSV, with one envelope per channel.

Generalizes the per-column CSV workflow of process_fatigue_simplified_rainflow.py.
Use matching units across cases. Column names, values and times retain input
units. Reject gaps and short steps outside 0.5 to 1.5 times the nominal step.
Spike and start-up flags are advisory. No samples are repaired or interpolated.
JSON goes to stdout only. A Rayleigh most probable maximum needs at least
two mean upcrossings and assumes a stationary narrow-band Gaussian response.
It is the exact mode of the largest of N independent Rayleigh peaks, not the
large-N approximation sqrt(2 ln N), which is low for short records.
"""

import argparse
import csv
import json
import math
import os
import sys
from bisect import bisect_left
from itertools import pairwise
from pathlib import Path
from statistics import mean, median_low, pstdev

# Use the checkout's shared ASTM kernel even without an editable installation.
if __name__ == "__main__":
    sys.dont_write_bytecode = True
    sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "src"))

from digitalmodel.common import validate
from digitalmodel.structural.rainflow_cycles import count_cycles

EXAMPLE = (
    "python scripts/reusable/timeseries_summary.py --time t --column Cl "
    "docs/domains/cfd/runs/vs-01-cylinder-re100/results/history_coarse.csv "
    "docs/domains/cfd/runs/vs-01-cylinder-re100/results/history_fine.csv"
)

METHODS = {
    "statistics": "Sample-weighted mean and population standard deviation (ddof=0)",
    "mpm": (
        "Rayleigh narrow-band approximation for the observed window, assuming "
        "stationary Gaussian response and independent peaks. "
        "mean + std * x, x = mode of the largest of N Rayleigh peaks: "
        "(N - 1) x^2 / (exp(x^2 / 2) - 1) = x^2 - 1, N = observed upcrossings "
        "of the mean (sqrt(2 ln N) is its large-N limit)"
    ),
    "rainflow": "ASTM E1049-85 section 5.4.4, full ranges with residual half cycles",
    "governing": "Largest absolute observed value per channel, first case name on ties",
    "gap": "Refuse intervals outside 0.5 to 1.5 times the nominal step",
    "spike": "Isolated reversal with both jumps over 6 times the lower median absolute step change",
    "startup": "First 10% of samples outside the remaining mean +/- 3 population standard deviations",
    "notice": "Screening result. Verify with a qualified engineer before use.",
}


def number(text: str, label: str) -> float:
    try:
        value = float(text)
        if math.isfinite(value):
            return value
    except ValueError:
        pass
    raise ValueError(f"{label} requires a finite number")


def read_csv(path, time, columns):
    if not path.is_file():
        raise ValueError("missing or not a regular file")
    with path.open(encoding="utf-8-sig", newline="") as stream:
        reader = csv.reader(stream, strict=True)
        header = [name.strip() for name in next(reader, [])]
        if not header or not all(header) or len(set(header)) != len(header):
            raise ValueError("expected a nonempty header with unique, nonblank names")
        selected = columns or [name for name in header if name != time]
        if not selected or time in selected or len(set(selected)) != len(selected):
            raise ValueError("select distinct response columns separate from time")
        data = {}
        for name in [time, *selected]:
            if name not in header:
                raise ValueError(f"missing column {name!r}")
            data[name] = []
        indices = {name: header.index(name) for name in data}
        for row in reader:
            if len(row) != len(header):
                raise ValueError(f"line {reader.line_num} has wrong field count")
            for name, index in indices.items():
                data[name].append(
                    number(row[index], f"line {reader.line_num}, {name!r}")
                )
    return data.pop(time), data


def check_time(times, step):
    if len(times) < 3:
        raise ValueError("need at least three samples")
    intervals = [b - a for a, b in pairwise(times)]
    if min(intervals) <= 0 or not math.isfinite(times[-1] - times[0]):
        raise ValueError("time must increase strictly over a finite duration")
    nominal = median_low(intervals) if step is None else step
    for i, interval in enumerate(intervals):
        if interval / nominal > 1.5:
            raise ValueError(
                f"time gap after {times[i]} (interval {interval}, step {nominal})"
            )
        if interval / nominal < 0.5:
            raise ValueError(
                f"short time step after {times[i]} (interval {interval}, step {nominal})"
            )
    return nominal


def quality(times, values):
    jumps = [b - a for a, b in pairwise(values)]
    threshold = 6 * median_low(map(abs, jumps))
    spikes = [
        times[i]
        for i, (left, right) in enumerate(pairwise(jumps), 1)
        if (left < 0 < right or right < 0 < left)
        and min(abs(left), abs(right)) > threshold
    ]
    prefix = math.ceil(len(values) / 10)
    rest = values[prefix:]
    center, limit = mean(rest), 3 * pstdev(rest)
    startup = [times[i] for i in range(prefix) if abs(values[i] - center) > limit]
    return {"spike_times": spikes, "startup_transient_times": startup}


def rayleigh_mpm_factor(n):
    """Mode x, in standard deviations, of the largest of n Rayleigh peaks.

    Accepted domain: a whole number of peaks n >= 2 that fits in a float.
    Booleans, NaN, None, complex, timedelta and text are refused by validate.
    The density of the largest peak is n F^(n-1) f with F = 1 - exp(-x^2/2)
    and f = x exp(-x^2/2). Setting the derivative of its logarithm to zero,
    with u = x^2/2, gives (n - 1) 2u / (exp(u) - 1) = 2u - 1. The left side
    decreases and the right side increases on u > 1/2, so the root is unique.
    It rearranges to MARIN report 33327-1-SHIPS, Appendix A3, eq. 7
    (after Longuet-Higgins 1952): u = ln n - ln(1 - (1 - exp(-u)) / (2u)).
    """
    count = validate.in_range("mean upcrossings", n, 2, sys.float_info.max)
    if not count.is_integer():
        raise ValueError(f"mean upcrossings must be a whole number, got {n!r}")

    def excess(u):
        # Logarithm of the left side over the right side, overflow free.
        return (
            math.log(count - 1)
            + math.log(2 * u)
            - u
            - math.log1p(-math.exp(-u))
            - math.log(2 * u - 1)
        )

    low, high = 0.5, 1.0
    while excess(high) > 0:
        low, high = high, 2 * high
    for _ in range(200):
        middle = low + (high - low) / 2
        if middle in (low, high):
            break
        low, high = (middle, high) if excess(middle) > 0 else (low, middle)
    return math.sqrt(2 * (low + (high - low) / 2))


def summarize(times, values):
    """Statistics, MPM and cycles of finite times and values of equal length."""
    validate.finite_values("times", times)
    validate.finite_values("values", values)
    if len(times) != len(values):
        raise ValueError("times and values must have equal length")
    average, sigma = mean(values), pstdev(values)
    low, high = min(values), max(values)
    # Skip exact mean plateaux. A touch followed by a return is not a crossing.
    sides = (v > average for v in values if v != average)
    n = sum(not before and after for before, after in pairwise(sides))
    mpm = {"mean_upcrossings": n}
    if n >= 2:
        mpm["value"] = average + sigma * rayleigh_mpm_factor(n)
    else:
        mpm["reason"] = "not established, fewer than two mean upcrossings"

    cycles = count_cycles(values)
    return {
        "min": low,
        "min_time": times[values.index(low)],
        "max": high,
        "max_time": times[values.index(high)],
        "mean": average,
        "std": sigma,
        "mpm": mpm,
        "rainflow_count": sum(c.count for c in cycles),
        "rainflow": [
            {
                "range": c.range_value,
                "mean": c.mean_value,
                "count": c.count,
                "start": times[c.start_index],
                "end": times[c.end_index],
            }
            for c in cycles
        ],
    }


def envelope(cases, channel):
    records = {name: case["channels"][channel] for name, case in cases.items()}
    result = {}
    for key, choose in (("min", min), ("max", max)):
        name = choose(records, key=lambda case: records[case][key])
        row = records[name]
        result[key] = {"case": name, "value": row[key], "time": row[key + "_time"]}
    result["governing_case"] = max(
        records, key=lambda case: max(abs(records[case][k]) for k in ("min", "max"))
    )
    return result


def report(args):
    paths = [path.resolve() for path in args.files]
    root = Path(os.path.commonpath([p.parent for p in paths]))
    cases = {}
    expected = None
    for path in sorted(paths):
        name = path.relative_to(root).as_posix()
        if name in cases:
            raise ValueError(f"duplicate case {name}")
        try:
            times, data = read_csv(path, args.time, args.column)
            step = check_time(times, args.step)
            first = 0 if args.start is None else bisect_left(times, args.start)
            window = times[first:]
            if len(window) < 3:
                raise ValueError("need at least three samples from --start")
            if expected is None:
                expected = set(data)
            elif expected != data.keys():
                raise ValueError(
                    "inconsistent channels across files, select matching columns"
                )
            channels = {
                key: {
                    **summarize(window, values[first:]),
                    "quality": quality(times, values),
                }
                for key, values in data.items()
            }
            cases[name] = {
                "samples": len(window),
                "excluded": first,
                "start": window[0],
                "end": window[-1],
                "nominal_step": step,
                "channels": channels,
            }
        except (ValueError, ArithmeticError, csv.Error, OSError) as exc:
            raise ValueError(f"{name}: {exc}") from exc
    return {
        "time_column": args.time,
        "methods": METHODS,
        "cases": cases,
        "envelope": {key: envelope(cases, key) for key in channels},
    }


def main():
    parser = argparse.ArgumentParser(
        description=__doc__,
        epilog="Example\n  " + EXAMPLE,
        formatter_class=argparse.RawDescriptionHelpFormatter,
        allow_abbrev=False,
    )
    parser.add_argument(
        "files", type=Path, nargs="+", help="UTF-8 CSV files with headers"
    )
    parser.add_argument(
        "--time", default="time", help="numeric time column (default time)"
    )
    parser.add_argument(
        "--column", action="append", help="response name, repeat or omit for all"
    )
    parser.add_argument(
        "--step", type=float, help="expected time step (default lower median interval)"
    )
    parser.add_argument(
        "--start", type=float, help="include times >= this value, screen full input"
    )
    parser.add_argument(
        "--dry", action="store_true", help="check and compute without emitting JSON"
    )
    args = parser.parse_args()
    if args.step is not None and (not math.isfinite(args.step) or args.step <= 0):
        parser.error("--step must be finite and positive")
    if args.start is not None and not math.isfinite(args.start):
        parser.error("--start must be finite")
    try:
        output = json.dumps(report(args), sort_keys=True, allow_nan=False)
    except (ValueError, OSError, ArithmeticError) as exc:
        parser.error(str(exc))
    if not args.dry:
        print(output)


if __name__ == "__main__":
    main()
