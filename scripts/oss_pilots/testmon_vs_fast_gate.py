#!/usr/bin/env python3
"""Pilot: pytest-testmon selection against the fast gate on merged pull requests.

For each merge commit M with base B = M^1, the pilot:

1. selects test files with ``scripts/ci/fast_gate.py select --pr`` (the
   current gate code and tests/OWNERS.toml);
2. fixes a scope S: the fast-gate files plus every test file in a top-level
   ``tests/<dir>`` that holds at least ``--dir-min`` fast-gate files (smoke and
   contract files excluded from that count). Inside S testmon may pick tests
   the gate misses;
3. checks out B in a scratch worktree and runs S under ``pytest --testmon`` to
   build the dependency database (a one-off cost; in CI it would come from a
   main-branch cache);
4. applies the pull request's changes outside ``tests/`` to the worktree. The
   tests stay at B, so a change that alters pinned numbers fails the old tests:
   that is the regression each selector has to catch;
5. runs all of S without testmon (the reference result), then the fast-gate
   files, then ``pytest --testmon`` over S.

A failure counts when a test passes at B and fails on the variant. Every run uses
``-m "not slow"``, a 60 s per-test timeout, ``-p no:randomly`` and pytest-xdist
workers, as the gate does. The fast-gate run is one pytest process, not the
four-runner CI matrix, so its time excludes runner setup.

testmon switches its selection off when ``-m`` is given, so the pilot passes
``--testmon-forceselect``. pytest-testmon 2.4.2 declares ``coverage>=6`` but fails
with coverage 7.3.2 (the version uv.lock pins: ``No such option: 'run:core'``);
the pilot interpreter needs coverage 7.10 or later.

The pilot needs pytest-testmon in the interpreter given by ``--python``. Without
it the script prints a notice and exits 0. pytest-testmon is not a dependency of
this repository.

Usage::

    python scripts/oss_pilots/testmon_vs_fast_gate.py \\
        --python /path/to/venv/bin/python --merge e67b3e39 --out result.json
"""

from __future__ import annotations

import argparse
from collections import Counter
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import time
import xml.etree.ElementTree as ET

ROOT = Path(__file__).resolve().parents[2]
PYTEST_COMMON = ["-q", "-p", "no:randomly", "-p", "no:cacheprovider", "-m", "not slow",
                 "--timeout", "60", "-o", "addopts=", "--tb=no"]


def has_testmon(python: str) -> bool:
    probe = subprocess.run([python, "-c", "import testmon"], capture_output=True)
    return probe.returncode == 0


def scope_files(selection: dict, dir_min: int, root: Path) -> list[str]:
    """Fast-gate files plus whole top-level test dirs that the gate selects from often."""
    selected = set(selection["selected"])
    shared = set(selection.get("whole", []))
    counts = Counter(p.split("/")[1] for p in selected - shared if p.count("/") >= 2)
    scope = set(selected)
    for name, count in counts.items():
        if count >= dir_min and name not in {"contracts", "scripts", "docs", "workflows"}:
            scope.update(str(p.relative_to(root)) for p in (root / "tests" / name).rglob("test_*.py"))
    return sorted(scope)


def junit_outcomes(path: Path) -> dict[str, str]:
    """Map test node names to passed, failed or skipped from a JUnit XML file."""
    if not path.is_file():
        return {}
    outcomes: dict[str, str] = {}
    for case in ET.parse(path).getroot().iter("testcase"):
        name = f"{case.get('classname')}::{case.get('name')}"
        if case.find("failure") is not None or case.find("error") is not None:
            outcomes[name] = "failed"
        elif case.find("skipped") is not None:
            outcomes[name] = "skipped"
        else:
            outcomes[name] = "passed"
    return outcomes


def new_failures(base: dict[str, str], variant: dict[str, str]) -> set[str]:
    return {name for name, state in variant.items() if state == "failed" and base.get(name) == "passed"}


def pytest_run(python: str, cwd: Path, targets: list[str], junit: Path, workers: str,
               extra: list[str] | None = None) -> dict:
    existing = [t for t in targets if (cwd / t.split("::")[0]).exists()]
    env = dict(os.environ, PYTHONPATH=f"{cwd / 'src'}{os.pathsep}{cwd}")
    cmd = [python, "-m", "pytest", *PYTEST_COMMON, "-n", workers, f"--junitxml={junit}",
           *(extra or []), *existing]
    start = time.monotonic()
    done = subprocess.run(cmd, cwd=cwd, env=env, capture_output=True, text=True)
    seconds = round(time.monotonic() - start, 1)
    outcomes = junit_outcomes(junit)
    return {"seconds": seconds, "exit": done.returncode, "files": len(existing),
            "tests": sum(1 for s in outcomes.values() if s != "skipped"),
            "outcomes": outcomes, "tail": done.stdout[-600:]}


def pilot_one(merge: str, python: str, workers: str, dir_min: int, work: Path) -> dict:
    base = subprocess.check_output(["git", "rev-parse", f"{merge}^1"], cwd=ROOT, text=True).strip()
    sel_path = work / f"{merge}-selection.json"
    subprocess.run([python, "scripts/ci/fast_gate.py", "select", "--pr", "--base", base,
                    "--head", merge, "--out", str(sel_path)], cwd=ROOT, check=True,
                   capture_output=True)
    selection = json.loads(sel_path.read_text(encoding="utf-8"))
    gate_targets = sorted(set(selection["selected"]) | set(selection.get("workflow_nodes", [])))
    tree = work / f"wt-{merge}"
    subprocess.run(["git", "worktree", "add", "-q", "--detach", str(tree), base], cwd=ROOT, check=True)
    try:
        scope = scope_files(selection, dir_min, tree)
        build = pytest_run(python, tree, scope, work / f"{merge}-build.xml", workers, ["--testmon-forceselect"])
        changed = subprocess.check_output(["git", "diff", "--name-status", base, merge], cwd=ROOT,
                                          text=True).splitlines()
        applied = []
        for line in changed:
            status, *paths = line.split("\t")
            path = paths[-1]
            if path.startswith("tests/"):
                continue
            if status.startswith("D"):
                subprocess.run(["git", "rm", "-q", paths[0]], cwd=tree, check=True)
            else:
                if status.startswith("R"):
                    subprocess.run(["git", "rm", "-q", paths[0]], cwd=tree, check=True)
                subprocess.run(["git", "checkout", merge, "--", path], cwd=tree, check=True)
            applied.append(path)
        reference = pytest_run(python, tree, scope, work / f"{merge}-ref.xml", workers)
        gate = pytest_run(python, tree, gate_targets, work / f"{merge}-gate.xml", workers)
        testmon = pytest_run(python, tree, scope, work / f"{merge}-testmon.xml", workers, ["--testmon-forceselect"])
    finally:
        subprocess.run(["git", "worktree", "remove", "--force", str(tree)], cwd=ROOT, check=False)
    truth = new_failures(build["outcomes"], reference["outcomes"])

    def caught(run: dict) -> list[str]:
        return sorted(truth & {n for n, s in run["outcomes"].items() if s == "failed"})

    def summary(run: dict) -> dict:
        return {k: run[k] for k in ("seconds", "files", "tests", "exit")}

    return {
        "merge": merge, "base": base, "applied_non_test_changes": applied,
        "scope_files": len(scope), "gate_files": len(selection["selected"]),
        "build": summary(build), "reference": summary(reference),
        "fast_gate": {**summary(gate), "caught": caught(gate)},
        "testmon": {**summary(testmon), "caught": caught(testmon)},
        "regressions": sorted(truth),
    }


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.split("\n")[0])
    parser.add_argument("--python", default=sys.executable, help="interpreter with the test extras and pytest-testmon")
    parser.add_argument("--merge", action="append", required=True, help="merge commit of a pull request")
    parser.add_argument("--workers", default="4")
    parser.add_argument("--dir-min", type=int, default=3)
    parser.add_argument("--out", type=Path, required=True)
    args = parser.parse_args(argv)
    if not has_testmon(args.python):
        print("pytest-testmon is not installed for this interpreter; pilot skipped")
        return 0
    work = Path(tempfile.mkdtemp(prefix="testmon-pilot-"))
    try:
        results = []
        for merge in args.merge:
            results.append(pilot_one(merge, args.python, args.workers, args.dir_min, work))
            args.out.write_text(json.dumps(results, indent=2) + "\n", encoding="utf-8")
            print(json.dumps(results[-1], indent=2))
    finally:
        shutil.rmtree(work, ignore_errors=True)
        subprocess.run(["git", "worktree", "prune"], cwd=ROOT, check=False)
    return 0


if __name__ == "__main__":
    sys.exit(main())
