#!/usr/bin/env python3
"""Offline, opt-in audit: registry workflow inputs that change nothing (#5415).

For each offline row under docs/registry/workflows/ the example input is run
through the in-process workflow runner. Then a misspelled key is added (at the
top level and inside each top-level section), and each numeric or Boolean leaf
is changed in turn. The result is everything the engine derives: the leaves
of the returned cfg that the input did not hold, and the files it writes. A
changed leaf whose derived result equals the baseline has no effect; an added key that runs without an error or a
warning that names it is accepted silently.

Run with Python 3.12 on Linux. Every run is forked, has a deadline and writes
only below a temporary directory (the runner's own contract; relative
``output:`` paths are rebased there too, #1142). Results go to the CSV named by
--output; nothing in the repository is changed.
"""

from __future__ import annotations

import argparse
import copy
import csv
import math
import multiprocessing as mp
import os
import sys
import time
from concurrent.futures import ProcessPoolExecutor
from pathlib import Path

import yaml

ROOT = Path(__file__).resolve().parents[2]
CSV = ROOT / "docs/audits/unused-inputs-2026-12-20.csv"
COLUMNS = ("workflow", "version", "input", "change", "effect", "status")
TYPO = "zz_misspelled_key"


def leaves(value, path=()):
    """Numeric and Boolean leaves of a YAML document, with their key paths."""
    if isinstance(value, dict):
        for key, item in value.items():
            yield from leaves(item, path + (key,))
    elif isinstance(value, list):
        if value and all(isinstance(v, (int, float)) and not isinstance(v, bool) for v in value):
            yield path, value
        else:
            for i, item in enumerate(value):
                yield from leaves(item, path + (i,))
    elif isinstance(value, bool) or isinstance(value, (int, float)):
        yield path, value


def changed(value):
    """A different value of the same kind: never zero, never a sign change."""
    if isinstance(value, bool):
        return not value
    if isinstance(value, int):
        return value + 1
    if isinstance(value, float):
        return value * 1.37 + 0.1 if math.isfinite(value) else None
    if isinstance(value, list):
        return [changed(v) for v in value]
    return None


def put(document, path, value):
    target = document
    for key in path[:-1]:
        target = target[key]
    target[path[-1]] = value


def label(path):
    return ".".join(str(p) for p in path)


def derived(result, given):
    """Drop every leaf of the returned cfg that the input already held."""
    if isinstance(result, dict) and isinstance(given, dict):
        out = {}
        for key, value in result.items():
            if key not in given:
                out[key] = value
            elif isinstance(value, dict) and isinstance(given[key], dict):
                rest = derived(value, given[key])
                if rest:
                    out[key] = rest
        return out
    return result


def echoes_removed(result, given):
    """Drop input echoes at any depth: also a block echoed below another name.

    A result file can hold ``{**cfg["block"], ...}`` at its top level, so it is
    stripped against the whole cfg and then against each top-level block (the
    review note on #5419). Only a key whose value equals the input value is an
    echo here, so a computed result that shares a name with an input is kept.
    """
    out = _strip_equal(result, given)
    if isinstance(given, dict):
        for block in given.values():
            if isinstance(block, dict):
                out = _strip_equal(out, block)
    return out


def _strip_equal(result, given):
    if not (isinstance(result, dict) and isinstance(given, dict)):
        return result
    out = {}
    for key, value in result.items():
        if key in given and value == given[key]:
            continue
        if key in given and isinstance(value, dict) and isinstance(given[key], dict):
            rest = _strip_equal(value, given[key])
            if rest:
                out[key] = rest
        else:
            out[key] = value
    return out


def fingerprint(cfg_base, cfg, root):
    """SHA-256 of what the engine derived: new cfg leaves and written files."""
    import hashlib
    import json
    import re

    text = json.dumps(echoes_removed(derived(cfg_base, cfg), cfg), sort_keys=True,
                      default=repr)
    text = re.sub(r"0x[0-9a-f]+", "0x", text.replace(root, "<root>"))
    # Run clocks (Analysis.start_time and the like) differ between runs.
    text = re.sub(r"datetime\.datetime\([^)]*\)", "datetime", text)
    digest = hashlib.sha256(text.encode())
    for path in sorted(Path(root).rglob("*")):
        if path.is_file() and path.suffix != ".log":
            digest.update(str(path.relative_to(root)).encode())
            data = path.read_bytes().replace(root.encode(), b"<root>")
            if path.suffix in (".yml", ".yaml", ".json"):
                # Result files often echo the whole input; keep what is new.
                try:
                    parsed = yaml.safe_load(data)
                except yaml.YAMLError:
                    parsed = None
                if isinstance(parsed, dict):
                    data = json.dumps(echoes_removed(derived(parsed, cfg), cfg),
                                      sort_keys=True, default=repr).encode()
            data = re.sub(rb"\d{4}-\d\d-\d\d[ T]\d\d:\d\d:\d\d(\.\d+)?", b"<time>", data)
            data = re.sub(rb"datetime\.datetime\([^)]*\)", b"<time>", data)
            digest.update(data)
    return digest.hexdigest()


def _platform_screen_light():
    """Run ``platform_screen`` without its sensitivity pass in this forked child."""
    import functools

    from digitalmodel.naval_architecture import platform_screen as module

    module.platform_screen = functools.partial(module.platform_screen, with_sensitivity=False)


# Workflows with a light run (#6619): the same engine run minus a pass that only
# re-runs the same inputs varied by a step, so a light result is part of the full
# result. A trial whose light result differs from the light baseline therefore
# differs in full too; a trial whose light result equals it is run again in full.
LIGHT = {"platform-screen": _platform_screen_light}


def contained(cfg, root):
    """``cfg`` with each relative ``output:`` path rebased below ``root`` (#1142).

    The embedded engine rebases its own folders, but ``fowt-mooring`` resolves
    ``output.summary_json`` against the working folder and ``fpso-mooring-full``
    its ``output:`` paths against the checkout root. Absolute paths and other
    values are kept.
    """
    cfg = copy.deepcopy(cfg)
    output = cfg.get("output")
    if isinstance(output, dict):
        for key, value in output.items():
            if isinstance(value, str) and value and not Path(value).is_absolute():
                output[key] = str(Path(root) / value)
    return cfg


def run(row, cfg, light=False):
    """Fingerprint and warnings of one run, or the exception class name.

    ``light`` applies the row's ``LIGHT`` patch first (in the forked child only).
    """
    import tempfile

    from digitalmodel.engine import engine

    with open(os.devnull, "w", encoding="utf-8") as sink:
        os.dup2(sink.fileno(), 1)
        os.dup2(sink.fileno(), 2)
    root = tempfile.mkdtemp(prefix="dm_unused_")
    try:
        if light:
            LIGHT[row["id"]]()
        cfg_base = engine(cfg=contained(cfg, root), embed=True, root_folder=root,
                          log_to_file=False)
        return fingerprint(cfg_base, cfg, root), []
    except BaseException as exc:  # noqa: BLE001 - the class name is the finding
        return type(exc).__name__, []


def _start(row, cfg, light=False):
    """Fork one run of ``cfg``; return the pipe its result arrives on and the process."""
    context = mp.get_context("fork")
    reader, writer = context.Pipe(duplex=False)

    def child():
        writer.send(run(row, cfg, light))
        writer.close()

    process = context.Process(target=child)
    process.start()
    writer.close()
    return reader, process


def _finish(reader, process, timed_out):
    try:
        if timed_out:
            return "timeout", []
        return reader.recv()
    except EOFError:
        return "crash", []
    finally:
        if process.is_alive():
            process.kill()
        process.join()


def isolated(seconds, row, cfg):
    reader, process = _start(row, cfg)
    return _finish(reader, process, not reader.poll(seconds))


def _idle_cpus():
    """Processors not in use by any process on the machine, by the one-minute load."""
    try:
        return (os.cpu_count() or 1) - os.getloadavg()[0]
    except OSError:
        return 0.0


def runs_at_a_time(cpus):
    """Most forked runs one workflow may overlap: half the processors, at least one.

    ``cpus`` is ``os.cpu_count()``: a non-negative integer (NumPy integers too)
    or ``None`` (unknown, taken as one). Booleans (Python and NumPy), floats,
    text and negative counts are refused. A 4-CPU runner gets two runs, not
    one: run one at a time, the ``platform-screen`` sweep took 611 s against
    the 600 s test limit (#6619). ``isolated_all`` still starts a second run
    only on an idle processor.
    """
    import operator

    if cpus is None:
        return 1
    # np.bool_ is not a bool subclass, and numpy<2 lets it through
    # operator.index with only a DeprecationWarning.
    if isinstance(cpus, bool) or getattr(getattr(cpus, "dtype", None), "kind", "") == "b":
        raise TypeError("cpus must be a processor count, not a Boolean")
    count = operator.index(cpus)  # TypeError for floats (NaN too) and text
    if count < 0:
        raise ValueError(f"cpus must not be negative: {count}")
    return max(1, count // 2)


def isolated_all(seconds, row, cfgs, workers=1, light=False):
    """``isolated`` of each cfg, in order; up to ``workers`` forked runs at a time.

    Each run is the same fork with the same deadline as ``isolated``. A run
    beyond the first starts only while at least one processor is idle, so the
    overlap never slows a run towards its deadline: a timed-out run counts as
    refused and would hide a silent input. On a busy machine the runs go one
    at a time, as before.
    """
    from multiprocessing.connection import wait

    results = [None] * len(cfgs)
    queue = list(enumerate(cfgs))[::-1]
    running = {}  # reader -> (index, process, deadline)
    while queue or running:
        while queue and (not running or (len(running) < workers and _idle_cpus() >= 1.0)):
            index, cfg = queue.pop()
            reader, process = _start(row, cfg, light)
            running[reader] = (index, process, time.monotonic() + seconds)
        soonest = min(deadline for _, _, deadline in running.values())
        # Wake at least every second to start another run if a processor came free.
        ready = set(wait(list(running), timeout=max(0.0, min(soonest - time.monotonic(), 1.0))))
        now = time.monotonic()
        for reader, (index, process, deadline) in list(running.items()):
            if reader in ready or now >= deadline:
                del running[reader]
                results[index] = _finish(reader, process, reader not in ready)
    return results


def trials(cfg):
    """(input, change, trial cfg) of each run after the baseline, in report order."""
    out = []
    sections = [k for k, v in cfg.items() if isinstance(v, dict)]
    for where in [()] + [(k,) for k in sections]:
        trial = copy.deepcopy(cfg)
        put(trial, where + (TYPO,), 1)
        out.append((label(where + (TYPO,)), "added", trial))
    for path, value in leaves(cfg):
        new = changed(value)
        if new is None or path == ("basename",):
            continue
        trial = copy.deepcopy(cfg)
        put(trial, path, new)
        out.append((label(path), "changed", trial))
    return out


def audit(job):
    """Rows of one workflow. ``job`` is (row, seconds per run[, runs at a time])."""
    from digitalmodel.workflow_api import runner

    row, seconds = job[:2]
    workers = job[2] if len(job) > 2 else 1
    name, version = row["id"], row.get("version", 1)
    rows = []
    try:
        cfg = runner.build_cfg(row, None)
    except Exception as exc:  # noqa: BLE001
        return [(name, version, "", "baseline", type(exc).__name__, "not run")]
    (first, _), (second, _) = isolated_all(seconds, row, [cfg, cfg], workers)
    if len(first) != 64 or first != second:
        effect = first if len(first) != 64 else "baseline not reproducible"
        return [(name, version, "", "baseline", effect, "not run")]
    todo = trials(cfg)
    cfgs = [trial for _, _, trial in todo]
    if row["id"] in LIGHT:
        (light, _), (again, _) = isolated_all(seconds, row, [cfg, cfg], workers, light=True)
        if len(light) != 64 or light != again:
            effect = light if len(light) != 64 else "light baseline not reproducible"
            return [(name, version, "", "baseline", effect, "not run")]
        results = isolated_all(seconds, row, cfgs, workers, light=True)
        same = [i for i, (result, _) in enumerate(results) if result == light]
        for i, full in zip(same, isolated_all(seconds, row, [cfgs[i] for i in same], workers)):
            results[i] = full
    else:
        results = isolated_all(seconds, row, cfgs, workers)
    for (input_name, change, _), (result, warns) in zip(todo, results):
        if len(result) != 64:
            effect = f"refused ({result})"
        elif change == "added" and any(TYPO in w for w in warns):
            effect = "reported beside the result"
        elif result == first:
            effect = "accepted silently" if change == "added" else "no effect"
        else:
            effect = "changed the result"
        rows.append((name, version, input_name, change, effect, "open"))
    return rows


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output", type=Path, default=CSV)
    parser.add_argument("--timeout", type=float, default=60.0, help="seconds per run")
    parser.add_argument("--workers", type=int, default=4)
    parser.add_argument("--workflow", action="append", help="limit to these ids")
    args = parser.parse_args()
    sys.path.insert(0, str(ROOT / "src"))
    from digitalmodel.workflow_registry import load_registry

    registry = load_registry()
    rows = [
        r for r in registry["workflows"]
        if r.get("runtime", "offline") == "offline" and "invocation" not in r
        and (not args.workflow or r["id"] in args.workflow)
    ]
    import digitalmodel.engine  # noqa: F401 - share the heavy import across forks

    found = []
    with ProcessPoolExecutor(args.workers, mp_context=mp.get_context("fork")) as pool:
        for i, result in enumerate(pool.map(audit, [(r, args.timeout) for r in rows]), 1):
            found.extend(result)
            print(f"{i}/{len(rows)} {rows[i - 1]['id']}: {len(result)} rows", flush=True)
    with args.output.open("w", encoding="utf-8", newline="") as file:
        writer = csv.writer(file, lineterminator="\n")
        writer.writerow(COLUMNS)
        writer.writerows(found)


if __name__ == "__main__":
    main()
