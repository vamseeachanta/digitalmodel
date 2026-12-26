# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Give each content-trim candidate one disposition before any removal (#2554).

Read-only. Code and configuration are classified before the documentation-directory
rule, so a script or input file under docs/ is never reported as removable. Every
candidate receives exactly one disposition:

- RETAIN_REQUIRED: code or configuration, or another repository file names it.
- RETAIN_UNRESOLVED: the candidate is missing, or a file could not be read, so
  its consumers are not established.
- REVIEW_REQUIRED: no consumer was found; a person decides. This does not
  authorize removal by itself.

A consumer is any non-candidate file whose bytes contain the candidate's file name
(evidence consumer:<file>), or its name without the last extension as a whole token,
the way a solver is given a model argument such as ``run vessel`` for vessel.owd
(evidence argument:<file>). A whole token is not preceded or followed by a letter,
digit, "_" or "-", and is not followed by "." and a letter or digit (another file).
Matching is case-sensitive. Parameterized model names, directory consumers,
compressed GIS datasources and generated-output data flow are not resolved here
(later slices of #2554).
"""
import argparse
import os
import re
from pathlib import Path, PurePosixPath
import stat
import sys

CODE_SUFFIXES = {".py", ".sh", ".bash", ".bat", ".cmd", ".ps1", ".m", ".r", ".js", ".ts", ".exe", ".dll", ".so", ".lsp", ".cpp"}
CONFIG_SUFFIXES = {".yml", ".yaml", ".json", ".toml", ".ini", ".cfg", ".conf", ".dat", ".inp", ".lis", ".geo"}
CONFIG_NAMES = {"makefile", "dockerfile", "pyproject.toml", "setup.cfg", "requirements.txt"}
DOC_DIRS = {"docs", "doc", "documentation", "00_docs"}
SKIP_DIRS = {".git", "__pycache__", ".venv", "node_modules"}


def candidate_path(value):
    """Return a clean repository-relative POSIX path or refuse the value."""
    if not isinstance(value, str):
        raise TypeError(f"candidate path must be text, not {type(value).__name__}")
    if not value or "\x00" in value or "\\" in value:
        raise ValueError(f"malformed candidate path: {value!r}")
    path = PurePosixPath(value)
    if path.is_absolute() or ".." in path.parts or str(path) != value:
        raise ValueError(f"candidate path must be relative and normalized: {value!r}")
    return value


def argument_pattern(rel):
    """Return a bytes pattern for the extensionless name of rel, or None without a suffix."""
    path = PurePosixPath(rel)
    if not path.suffix:
        return None
    stem = re.escape(path.stem.encode())
    return re.compile(rb"(?<![A-Za-z0-9_-])" + stem + rb"(?![A-Za-z0-9_-])(?!\.[A-Za-z0-9])")


def classify(root, rel):
    """Return executable, configuration, documentation or data for an existing file."""
    path = Path(root) / rel
    name = path.name.lower()
    if path.suffix.lower() in CODE_SUFFIXES or path.stat().st_mode & (stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH):
        return "executable"
    with open(path, "rb") as handle:
        if handle.read(2) == b"#!":
            return "executable"
    if name in CONFIG_NAMES or path.suffix.lower() in CONFIG_SUFFIXES:
        return "configuration"
    if any(part.lower() in DOC_DIRS for part in PurePosixPath(rel).parts[:-1]):
        return "documentation"
    return "data"


def repository_files(root, onerror=None):
    for top, dirs, files in os.walk(root, onerror=onerror):
        dirs[:] = sorted(d for d in dirs if d not in SKIP_DIRS)
        for name in sorted(files):
            yield Path(top, name).relative_to(root).as_posix()


def qualify(root, candidates):
    """Return one row (path, kind, disposition, evidence) per candidate, in input order."""
    root = Path(root)
    rels = [candidate_path(value) for value in candidates]
    wanted = {rel: PurePosixPath(rel).name.encode() for rel in rels}
    arguments = {rel: argument_pattern(rel) for rel in rels}
    consumers, callers, unreadable = {}, {}, []

    def record_error(error):
        unreadable.append(Path(error.filename).relative_to(root).as_posix())

    for other in repository_files(root, onerror=record_error):
        if other in wanted:
            continue
        try:
            content = (root / other).read_bytes()
        except OSError:
            unreadable.append(other)
            continue
        for rel, name in wanted.items():
            if rel not in consumers and name in content:
                consumers[rel] = other
            pattern = arguments[rel]
            if rel not in callers and pattern is not None and pattern.search(content):
                callers[rel] = other
    rows = []
    for rel in rels:
        try:
            kind = classify(root, rel) if (root / rel).is_file() else None
        except OSError:
            row = ("", "RETAIN_UNRESOLVED", f"unreadable:{rel}")
        else:
            if kind is None:
                row = ("", "RETAIN_UNRESOLVED", "missing")
            elif kind in ("executable", "configuration"):
                row = (kind, "RETAIN_REQUIRED", f"kind:{kind}")
            elif rel in consumers:
                row = (kind, "RETAIN_REQUIRED", f"consumer:{consumers[rel]}")
            elif rel in callers:
                row = (kind, "RETAIN_REQUIRED", f"argument:{callers[rel]}")
            elif unreadable:
                row = (kind, "RETAIN_UNRESOLVED", f"unreadable:{unreadable[0]}")
            else:
                row = (kind, "REVIEW_REQUIRED", "")
        rows.append(dict(zip(("path", "kind", "disposition", "evidence"), (rel, *row))))
    return rows


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--root", default=".", help="repository root")
    parser.add_argument("candidates", nargs="+", help="repository-relative candidate paths")
    args = parser.parse_args(argv)
    print("path\tkind\tdisposition\tevidence")
    for row in qualify(args.root, args.candidates):
        print("\t".join(row[key] for key in ("path", "kind", "disposition", "evidence")))
    return 0


if __name__ == "__main__":
    sys.exit(main())
