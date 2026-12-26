"""Record what each riser_database pack citation points at, at its own revision.

The knowledge pack's rule (its header): a ``[path:La-Lb]`` citation followed by
``(main <sha>)`` was checked at that revision; every other citation keeps the
code pin in the header. CI checks out one commit (no history), so the pin and
the marked revisions are not in its clone. This script reads them from git once
and writes ``tests/riser_database/pack_citation_revisions.json``: per cited
revision and path, the file's line count (``null`` when absent) and the line
span of each top-level ``def``/``class`` in a Python file. The pack self-check
(RDB-11) reads that record, so it never skips.

Usage (from the repository root, in a clone that holds the cited revisions)::

    python scripts/riser_database/pack_citation_revisions.py          # check
    python scripts/riser_database/pack_citation_revisions.py --write  # rebuild
"""

from __future__ import annotations

import argparse
import ast
import json
import operator
import re
import subprocess
import sys
from collections.abc import Mapping
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
PACK = REPO / "src" / "digitalmodel" / "riser_database" / "docs" / "agent-pack.md"
RECORD = REPO / "tests" / "riser_database" / "pack_citation_revisions.json"

PIN = re.compile(r"^\| Code revision \| `([0-9a-f]{40})` \|$", re.MULTILINE)
MARKED_CITE = re.compile(
    r"\[([A-Za-z0-9_./-]+):L(\d+)-L(\d+)\](?:\s*\(main ([0-9a-f]{7,40})\))?"
)


def pack_pin(text: str) -> str:
    """The header's code pin; ``ValueError`` when the pack has none."""
    found = PIN.search(text)
    if found is None:
        raise ValueError("pack has no '| Code revision | `<40-hex sha>` |' header row")
    return found.group(1)


def pack_citations(text: str, pin: str) -> list[tuple[int, str, int, int, str]]:
    """``(pack line, path, start, end, revision)``; unmarked citations get ``pin``."""
    if not isinstance(text, str):
        raise TypeError(f"pack text must be str, not {type(text).__name__}")
    return [
        (number, path, int(a), int(b), rev or pin)
        for number, line in enumerate(text.splitlines(), 1)
        for path, a, b, rev in MARKED_CITE.findall(line)
    ]


def _git(*args: str, repo: Path) -> subprocess.CompletedProcess:
    return subprocess.run(["git", *args], cwd=repo, capture_output=True)


REVISION = re.compile(r"[0-9a-f]{7,40}")
CITED_PATH = re.compile(r"[A-Za-z0-9_./-]+")


def snapshot(rev: str, path: str, repo: Path = REPO) -> dict:
    """``{"lines": n | None, "defs": {name: [first, last]}}`` for ``path`` at ``rev``.

    Accepted domain: ``rev`` is a ``str`` of 7 to 40 lower-case hex digits (the
    pack's marker form) naming a commit in ``repo``; ``path`` is a non-empty
    ``str`` of the characters a pack citation may hold (``[A-Za-z0-9_./-]``).
    Any other type (None, booleans, NaN, numbers, bytes, dates, masked values)
    raises ``TypeError``; other text raises ``ValueError``; a revision missing
    from the clone raises ``LookupError``. Only a blob is a file: a path that is
    absent, or names a tree or submodule (``git show`` prints a directory
    listing and exits 0), gives ``lines`` None (#7205 after-merge read, point 1).
    """
    for name, value in (("revision", rev), ("path", path)):
        if not isinstance(value, str):
            raise TypeError(f"{name} must be str, not {type(value).__name__}")
    if not REVISION.fullmatch(rev):
        raise ValueError(f"revision must be 7-40 lower-case hex digits, got {rev!r}")
    if not CITED_PATH.fullmatch(path):
        raise ValueError(f"path must match {CITED_PATH.pattern}, got {path!r}")
    if _git("cat-file", "-e", f"{rev}^{{commit}}", repo=repo).returncode:
        raise LookupError(f"revision {rev} is not in this clone; fetch it first")
    kind = _git("cat-file", "-t", f"{rev}:{path}", repo=repo)
    if kind.returncode or kind.stdout.strip() != b"blob":
        return {"lines": None, "defs": {}}
    shown = _git("show", f"{rev}:{path}", repo=repo)
    if shown.returncode:
        return {"lines": None, "defs": {}}
    source = shown.stdout.decode("utf-8")
    defs: dict[str, list[int]] = {}
    if path.endswith(".py"):
        for node in ast.parse(source).body:
            if isinstance(node, (ast.FunctionDef, ast.AsyncFunctionDef, ast.ClassDef)):
                defs[node.name] = [node.lineno, node.end_lineno]
    return {"lines": len(source.splitlines()), "defs": defs}


def build(text: str, repo: Path = REPO) -> dict:
    """The record for every citation in ``text``, keyed by revision as written."""
    pin = pack_pin(text)
    wanted = sorted(
        {(rev, path) for _n, path, _a, _b, rev in pack_citations(text, pin)}
    )
    record: dict[str, dict] = {}
    for rev, path in wanted:
        entry = record.setdefault(rev, {"commit": "", "files": {}})
        if not entry["commit"]:
            entry["commit"] = (
                _git("rev-parse", f"{rev}^{{commit}}", repo=repo)
                .stdout.decode()
                .strip()
            )
        entry["files"][path] = snapshot(rev, path, repo)
    return record


def _line_count(value: object) -> int | None:
    """An integer line count (NumPy integers included); ``None`` if not one."""
    if isinstance(value, bool):
        return None
    try:
        return operator.index(value)
    except TypeError:
        return None


def bad_citations(text: str, record: Mapping, pin: str | None = None) -> list[str]:
    """Citations whose file is absent, or whose range is not inside it, at their revision.

    A citation whose revision or path is missing from ``record`` is reported, never
    skipped: the record must be rebuilt when the pack gains a citation.
    """
    pin = pack_pin(text) if pin is None else pin
    bad = set()
    for _n, path, start, end, rev in pack_citations(text, pin):
        where = f"[{path}:L{start}-L{end}] at {rev[:9]}"
        files = record.get(rev, {}).get("files", {})
        if path not in files:
            bad.add(f"{where}: not in the record; rebuild it")
            continue
        raw = files[path].get("lines")
        if raw is None:
            bad.add(f"{where}: file absent")
            continue
        n_lines = _line_count(raw)
        if n_lines is None or n_lines < 0:
            bad.add(f"{where}: record line count {raw!r} is not a count")
        elif not 1 <= start <= end <= n_lines:
            bad.add(f"{where}: file has {n_lines} lines")
    return sorted(bad)


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--write", action="store_true", help="rewrite the record")
    args = parser.parse_args(argv)
    fresh = build(PACK.read_text(encoding="utf-8"))
    rendered = json.dumps(fresh, indent=1, sort_keys=True) + "\n"
    if args.write:
        RECORD.write_text(rendered, encoding="utf-8")
        print(f"wrote {RECORD.relative_to(REPO)}")
        return 0
    if not RECORD.is_file() or RECORD.read_text(encoding="utf-8") != rendered:
        print(
            f"{RECORD.relative_to(REPO)} is stale; rerun with --write", file=sys.stderr
        )
        return 1
    print(f"{RECORD.relative_to(REPO)} matches git")
    return 0


if __name__ == "__main__":
    sys.exit(main())
