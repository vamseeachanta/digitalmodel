# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Reconcile test discovery, domain ownership and domain gate commands (issue #2083).

A test file runs in a domain shard only when the gate command that the matrix
workflow consumes selects it. Ownership in ``tests/DOMAINS.md`` and a gate's
``test_roots`` are metadata: they choose shards for a change but run nothing.
The check reports

* a discovered test file that no shard chosen for a change to it runs (an
  omission), unless the reviewed ledger lists it under the matching reason;
* a ledger entry that no longer describes an omission or has an unknown reason;
* a ``test_roots`` entry that is missing or covers a test file its own command
  does not select, and a command that selects a test file outside every entry;
* a shard whose command selects different files in the two matrix workflows.

Discovery (``pytest.ini`` and literal ``collect_ignore``), the effective command
of each workflow and operand resolution come from ``orphan_tests.py``, which
fails closed on readers and selectors it cannot resolve. Paths the detector sends
to no shard (``NO_DOMAIN_PATHS``) are left to the jobs that run them. A selected
file is a collection target; selection is not evidence of a passing test.
"""

from __future__ import annotations

import argparse
from collections import defaultdict
import json
from pathlib import Path
import sys

import yaml

ROOT = Path(__file__).resolve().parents[2]
WORKFLOWS = (
    ".github/workflows/quality-gates-by-domain.yml",
    ".github/workflows/full-matrix-sweep.yml",
)
GATES = ".claude/quality-gates.yaml"
DOMAINS = "tests/DOMAINS.md"
LEDGER = "scripts/ci/domain_command_exclusions.json"


def _tools():
    """Import the inventory and detector modules that sit beside this script."""
    here = str(Path(__file__).resolve().parent)
    sys.path.insert(0, here)
    try:
        import detect_touched_domains
        import orphan_tests
    finally:
        sys.path.remove(here)
    return orphan_tests, detect_touched_domains


def load_ledger(path: Path) -> tuple[dict[str, str], dict[str, str]]:
    data = json.loads(path.read_text(encoding="utf-8"))
    return data["reasons"], data["paths"]


def classify(path: str, chosen: set[str], runners: set[str], owners: set[str]) -> str | None:
    """Name the omission kind, or None when a chosen shard runs the file."""
    if not chosen or chosen & runners:
        return None
    if runners:
        return "run-by-another-shard"
    return "owned-unrun" if owners else "unowned-unrun"


def findings(
    root: Path = ROOT,
    *,
    workflows: tuple[str, ...] = WORKFLOWS,
    ledger: tuple[dict[str, str], dict[str, str]] | None = None,
    extra_files: tuple[str, ...] = (),
) -> list[str]:
    """Return every reconciliation problem; an empty list means reconciled.

    ``extra_files`` adds repository-relative test files to discovery without
    writing them, so an omission can be reproduced against the real tree.
    """
    orphan_tests, detector = _tools()
    reasons, excluded = ledger if ledger is not None else load_ledger(root / LEDGER)
    files, ignored = orphan_tests.candidates(root)
    files |= set(extra_files)

    selections = {}
    for workflow in workflows:
        text = (root / workflow).read_text(encoding="utf-8")
        selections[workflow] = {
            domain: orphan_tests.selected_paths(command, files, ignored, root)
            for domain, command in orphan_tests.domain_commands(root, text)
        }
    primary = selections[workflows[0]]
    problems = [
        f"{workflow}: tests-{domain} selects different files from {workflows[0]}"
        for workflow in workflows[1:]
        for domain in sorted(set(primary) | set(selections[workflow]))
        if primary.get(domain) != selections[workflow].get(domain)
    ]

    selected = set().union(*primary.values())
    eligible = {
        path for path in files
        if not any(orphan_tests.at_or_below(path, item) for item in ignored)
    } | selected

    gates = yaml.safe_load((root / GATES).read_text(encoding="utf-8"))["gates"]
    for domain, chosen_files in sorted(primary.items()):
        name = f"tests-{domain}"
        entries = []
        for entry in gates[name].get("test_roots", []):
            matches = [path.relative_to(root).as_posix() for path in root.glob(entry.rstrip("/"))]
            if not matches:
                problems.append(f"{name}: test_roots entry {entry} does not exist")
            entries.extend(matches)
        for entry in entries:
            # A file another shard runs (a reviewed --ignore) is overlap, not omission.
            unrun = sorted(
                path for path in eligible
                if orphan_tests.at_or_below(path, entry) and path not in selected
            )
            if unrun:
                problems.append(
                    f"{name}: no command selects {len(unrun)} test file(s) under "
                    f"test_roots entry {entry}, first {unrun[0]}"
                )
        outside = sorted(
            path for path in chosen_files
            if not any(orphan_tests.at_or_below(path, entry) for entry in entries)
        )
        if outside:
            problems.append(
                f"{name}: command selects {len(outside)} test file(s) outside test_roots, "
                f"first {outside[0]}"
            )

    domains = detector.parse_domains(root / DOMAINS)
    runners = defaultdict(set)
    for domain, chosen_files in primary.items():
        for path in chosen_files:
            runners[path].add(domain)
    omissions = {}
    for path in sorted(eligible):
        chosen = {domain.name for domain in detector.touched_domains([path], domains)}
        owners = {
            domain.name for domain in domains
            if any(detector.path_matches_root(path, item) for item in domain.roots)
        }
        kind = classify(path, chosen, runners[path], owners)
        if kind:
            omissions[path] = kind

    for path, kind in omissions.items():
        if path not in excluded:
            problems.append(
                f"{path}: no shard chosen for a change to this file runs it ({kind}); "
                f"add it to the owning gate command and test_roots, or list it in {LEDGER}"
            )
        elif excluded[path] != kind:
            problems.append(f"{LEDGER}: {path} is listed as {excluded[path]} but is {kind}")
    for path, key in sorted(excluded.items()):
        if key not in reasons:
            problems.append(f"{LEDGER}: {path} names unknown reason {key}")
        if path not in omissions:
            problems.append(f"{LEDGER}: {path} is no longer an omission; remove the entry")
    return problems


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--root", type=Path, default=ROOT)
    args = parser.parse_args(argv)
    problems = findings(args.root.resolve())
    for problem in problems:
        print(problem)
    print(f"{len(problems)} reconciliation problem(s)", file=sys.stderr)
    return int(bool(problems))


if __name__ == "__main__":
    raise SystemExit(main())
