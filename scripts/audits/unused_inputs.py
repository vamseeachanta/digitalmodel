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
only below a temporary directory (the runner's own contract). Results go to the
CSV named by --output; nothing in the repository is changed.
"""

from __future__ import annotations

import argparse
import copy
import csv
import math
import multiprocessing as mp
import os
import sys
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


def run(row, cfg):
    """Fingerprint and warnings of one run, or the exception class name."""
    import tempfile

    from digitalmodel.engine import engine

    with open(os.devnull, "w", encoding="utf-8") as sink:
        os.dup2(sink.fileno(), 1)
        os.dup2(sink.fileno(), 2)
    root = tempfile.mkdtemp(prefix="dm_unused_")
    try:
        cfg_base = engine(cfg=copy.deepcopy(cfg), embed=True, root_folder=root,
                          log_to_file=False)
        return fingerprint(cfg_base, cfg, root), []
    except BaseException as exc:  # noqa: BLE001 - the class name is the finding
        return type(exc).__name__, []


def isolated(seconds, row, cfg):
    context = mp.get_context("fork")
    reader, writer = context.Pipe(duplex=False)

    def child():
        writer.send(run(row, cfg))
        writer.close()

    process = context.Process(target=child)
    process.start()
    writer.close()
    try:
        if not reader.poll(seconds):
            return "timeout", []
        return reader.recv()
    except EOFError:
        return "crash", []
    finally:
        if process.is_alive():
            process.kill()
        process.join()


def audit(job):
    from digitalmodel.workflow_api import runner

    row, seconds = job
    name, version = row["id"], row.get("version", 1)
    rows = []
    try:
        cfg = runner.build_cfg(row, None)
    except Exception as exc:  # noqa: BLE001
        return [(name, version, "", "baseline", type(exc).__name__, "not run")]
    first, _ = isolated(seconds, row, cfg)
    second, _ = isolated(seconds, row, cfg)
    if len(first) != 64 or first != second:
        effect = first if len(first) != 64 else "baseline not reproducible"
        return [(name, version, "", "baseline", effect, "not run")]
    sections = [k for k, v in cfg.items() if isinstance(v, dict)]
    for where in [()] + [(k,) for k in sections]:
        trial = copy.deepcopy(cfg)
        put(trial, where + (TYPO,), 1)
        result, warns = isolated(seconds, row, trial)
        if len(result) != 64:
            effect = f"refused ({result})"
        elif any(TYPO in w for w in warns):
            effect = "reported beside the result"
        elif result == first:
            effect = "accepted silently"
        else:
            effect = "changed the result"
        rows.append((name, version, label(where + (TYPO,)), "added", effect, "open"))
    for path, value in leaves(cfg):
        new = changed(value)
        if new is None or path == ("basename",):
            continue
        trial = copy.deepcopy(cfg)
        put(trial, path, new)
        result, _ = isolated(seconds, row, trial)
        if len(result) != 64:
            effect = f"refused ({result})"
        elif result == first:
            effect = "no effect"
        else:
            effect = "changed the result"
        rows.append((name, version, label(path), "changed", effect, "open"))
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
