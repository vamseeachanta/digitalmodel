#!/usr/bin/env python3
"""Run the client-identifier and numeric-text scans on a change, timed.

Usage::

    python scripts/ci/pr_legal_scans.py --base HEAD^1 --head HEAD

The "Run Quality Gates" job of .github/workflows/quality-gates.yml runs this
on every pull request (owner pilot, 22 Dec 2026, docs/ci/per-merge-matrix-pilot.md).
Before it, both scans ran only after merge, as tests/legal in the domain matrix
and the nightly sweep. tests/legal stays in the nightly.

* ``scripts/legal/check_identifiers.py`` scans every added, copied, modified or
  renamed file between BASE and HEAD, as checked out. Any finding fails, and so
  does any gate error (it fails closed).
* ``scripts/legal/check_numeric_text.py BASE HEAD`` compares every changed
  JSON/YAML/CSV file number by number. A changed number fails, unless a commit
  in BASE..HEAD carries a ``Numbers-changed: <reason>`` trailer that declares
  the change intended. A pull request's merge commit is checked out at depth 2,
  so there the trailer must be in the pull request's last commit. The scan exists to catch numbers that a text cleanup
  changed by accident; a calculation fix changes numbers on purpose (19 of the
  49 commits on main before 22 Dec 2026 did). A declared change is still
  listed in the log and the job summary. A usage or git error always fails.

Each scan's wall time is printed and written to ``$GITHUB_STEP_SUMMARY``.
Exit status: 0 pass, 1 a finding or a scan error.
"""

from __future__ import annotations

import argparse
import os
import re
import subprocess
import sys
import time
from dataclasses import dataclass
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
IDENTIFIERS = ROOT / "scripts" / "legal" / "check_identifiers.py"
NUMERIC = ROOT / "scripts" / "legal" / "check_numeric_text.py"
#: A commit trailer that declares an intended numeric change, with its reason.
DECLARATION = re.compile(r"^Numbers-changed:[ \t]*\S", re.MULTILINE | re.IGNORECASE)
#: Paths per identifier-scan call, well under the argument-length limit.
BATCH = 500


@dataclass
class Scan:
    name: str
    seconds: float
    status: str
    passed: bool


def git(*args: str) -> str:
    return subprocess.run(
        ["git", *args], cwd=ROOT, check=True, capture_output=True, text=True
    ).stdout


def changed_files(base: str, head: str) -> list[str]:
    out = git("diff", "--name-only", "-z", "--diff-filter=ACMR", base, head, "--")
    return [path for path in out.split("\0") if path]


def declared(base: str, head: str) -> bool:
    """True when a commit in BASE..HEAD declares its numeric change intended."""
    return bool(DECLARATION.search(git("log", "--format=%B", f"{base}..{head}")))


def run(command: list[str]) -> tuple[int, float]:
    start = time.monotonic()
    # The scans print their own redacted findings; pass them through unchanged.
    code = subprocess.run(command, cwd=ROOT).returncode
    return code, time.monotonic() - start


def scan_identifiers(paths: list[str]) -> Scan:
    if not paths:
        return Scan("client identifiers", 0.0, "no changed file", True)
    seconds, codes = 0.0, []
    for i in range(0, len(paths), BATCH):
        code, took = run([sys.executable, str(IDENTIFIERS), *paths[i : i + BATCH]])
        codes.append(code)
        seconds += took
    failed = [code for code in codes if code]
    status = f"{len(paths)} file(s) scanned" + (
        f"; exit {failed[0]} (finding or gate error)" if failed else "; no finding"
    )
    return Scan("client identifiers", seconds, status, not failed)


def scan_numbers(base: str, head: str, intended: bool) -> Scan:
    code, seconds = run([sys.executable, str(NUMERIC), base, head])
    if code == 0:
        return Scan("numeric text", seconds, "no numeric change", True)
    if code == 1 and intended:
        status = "numbers changed; declared by a Numbers-changed trailer"
        return Scan("numeric text", seconds, status, True)
    if code == 1:
        status = (
            "numbers changed without a Numbers-changed trailer: correct the "
            "change, or declare it in a commit trailer 'Numbers-changed: <reason>'"
        )
        return Scan("numeric text", seconds, status, False)
    return Scan("numeric text", seconds, f"scan error (exit {code})", False)


def summary(scans: list[Scan]) -> str:
    lines = [
        "### Client-identifier and numeric-text scans",
        "",
        "| Scan | Result | Wall time (s) | Status |",
        "|---|---|---|---|",
    ]
    for scan in scans:
        verdict = "pass" if scan.passed else "FAIL"
        lines.append(
            f"| {scan.name} | {verdict} | {scan.seconds:.2f} | {scan.status} |"
        )
    return "\n".join(lines) + "\n"


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
    parser.add_argument("--base", required=True)
    parser.add_argument("--head", default="HEAD")
    args = parser.parse_args(argv)
    try:
        for ref in (args.base, args.head):
            git("rev-parse", "--verify", "--quiet", f"{ref}^{{commit}}")
        paths = changed_files(args.base, args.head)
        intended = declared(args.base, args.head)
    except subprocess.CalledProcessError as exc:
        # Fail closed: an unreadable range scans nothing, so it cannot pass.
        print(
            f"pr_legal_scans: git failed ({' '.join(exc.cmd[:3])}...)", file=sys.stderr
        )
        return 1
    scans = [scan_identifiers(paths), scan_numbers(args.base, args.head, intended)]
    text = summary(scans)
    print(text)
    target = os.environ.get("GITHUB_STEP_SUMMARY")
    if target:
        with open(target, "a", encoding="utf-8") as handle:
            handle.write(text)
    return 0 if all(scan.passed for scan in scans) else 1


if __name__ == "__main__":
    sys.exit(main())
