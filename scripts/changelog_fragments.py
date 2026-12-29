#!/usr/bin/env python3
# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Changelog fragments: one small file per change, folded into CHANGELOG.md at release.

Every pull request used to add its entry at the top of ``## [Unreleased]`` in
CHANGELOG.md, so each merge put the other open pull requests in conflict. A change
now adds ``changelog.d/<issue>-<short-name>.md`` instead. Two fragments never touch
the same lines, so they never conflict.

Usage (standard library only)::

    python scripts/changelog_fragments.py check
    python scripts/changelog_fragments.py fold            # into [Unreleased]
    python scripts/changelog_fragments.py fold --version 2.2.0 --date 2027-01-15
    python scripts/changelog_fragments.py fold --dry-run  # print, change nothing

``fold`` inserts the fragments, sorted by file name, directly under the target
heading, above the entries already there, and deletes the folded files.
``--version`` opens a ``## [VERSION] - DATE`` section that takes the fragments and
everything listed under ``[Unreleased]``, and leaves ``[Unreleased]`` empty.
"""

from __future__ import annotations

import argparse
import datetime as _dt
import re
import sys
from dataclasses import dataclass
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
UNRELEASED = "## [Unreleased]"
# Files in changelog.d that are not fragments.
NOT_FRAGMENTS = {"README.md"}
NAME = re.compile(r"^[A-Za-z0-9][A-Za-z0-9._-]*\.md$")
VERSION = re.compile(r"^\d+\.\d+\.\d+(?:[-.+][0-9A-Za-z.]+)?$")


class FragmentError(ValueError):
    """A fragment or the changelog cannot be folded as it stands."""


@dataclass(frozen=True)
class Fragment:
    path: Path
    text: str


def fragment_paths(directory: Path) -> list[Path]:
    """Every fragment file, sorted by name. A missing directory holds none."""
    if not directory.is_dir():
        return []
    return sorted(
        (p for p in directory.iterdir() if p.is_file() and p.name not in NOT_FRAGMENTS and not p.name.startswith(".")),
        key=lambda p: p.name,
    )


def read_fragment(path: Path) -> Fragment:
    """Read and validate one fragment; raise FragmentError naming the file."""
    return validate_fragment(path, path.read_bytes())


def validate_fragment(path: Path, data: bytes) -> Fragment:
    """Check a fragment's name and contents before publication or folding."""
    if not NAME.match(path.name):
        raise FragmentError(f"{path.name}: name a fragment <issue>-<short-name>.md (letters, digits, '.', '_', '-')")
    try:
        raw = data.decode("utf-8")
    except UnicodeDecodeError as exc:
        raise FragmentError(f"{path.name}: not UTF-8 ({exc.reason})") from exc
    text = raw.replace("\r\n", "\n").strip("\n")
    if not text.strip():
        raise FragmentError(f"{path.name}: empty")
    lines = text.split("\n")
    if not lines[0].startswith("- "):
        raise FragmentError(f"{path.name}: start with a list item ('- module (#N): ...')")
    for number, line in enumerate(lines, 1):
        if line.startswith("#"):
            raise FragmentError(f"{path.name}:{number}: no headings; fold places the entry under its section")
        if line.startswith(("<<<<<<<", ">>>>>>>", "=======")):
            raise FragmentError(f"{path.name}:{number}: conflict marker")
    return Fragment(path, text)


def read_fragments(directory: Path) -> list[Fragment]:
    """Validate every fragment; report all problems at once."""
    fragments, errors = [], []
    for path in fragment_paths(directory):
        try:
            fragments.append(read_fragment(path))
        except FragmentError as exc:
            errors.append(str(exc))
    if errors:
        raise FragmentError("\n".join(errors))
    return fragments


def fold_text(changelog: str, fragments: list[Fragment], version: str | None = None,
              date: str | None = None) -> str:
    """Return the changelog with the fragments placed under the target heading."""
    lines = changelog.split("\n")
    try:
        start = next(i for i, line in enumerate(lines) if line.strip() == UNRELEASED)
    except StopIteration:
        raise FragmentError(f"CHANGELOG.md has no '{UNRELEASED}' heading") from None
    body = [f.text for f in fragments]
    head, rest = lines[: start + 1], lines[start + 1:]
    if version is not None:
        if not VERSION.match(version):
            raise FragmentError(f"version {version!r} is not MAJOR.MINOR.PATCH")
        heading = f"## [{version}] - {date or _dt.date.today().isoformat()}"
        if any(line.strip().startswith(f"## [{version}]") for line in lines):
            raise FragmentError(f"CHANGELOG.md already has a section for {version}")
        head = head + ["", heading]
    while rest and not rest[0].strip():
        rest = rest[1:]
    blocks = "\n\n".join(body)
    middle = ["", blocks, ""] if blocks else [""]
    if version is not None and not blocks and (not rest or rest[0].startswith("## ")):
        middle = ["", "- No notable changes.", ""]
    return "\n".join(head + middle + rest)


def fold(changelog: Path, directory: Path, version: str | None = None, date: str | None = None,
         dry_run: bool = False) -> str:
    """Fold the fragments into ``changelog``; delete them unless ``dry_run``."""
    fragments = read_fragments(directory)
    text = fold_text(changelog.read_text(encoding="utf-8"), fragments, version, date)
    if not dry_run:
        changelog.write_text(text, encoding="utf-8")
        for fragment in fragments:
            fragment.path.unlink()
    return text


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
    parser.add_argument("--root", type=Path, default=ROOT, help="repository root (default: this checkout)")
    sub = parser.add_subparsers(dest="command", required=True)
    sub.add_parser("check", help="validate every fragment")
    folder = sub.add_parser("fold", help="fold the fragments into CHANGELOG.md and delete them")
    folder.add_argument("--version", help="open a release section MAJOR.MINOR.PATCH for the entries")
    folder.add_argument("--date", help="release date, YYYY-MM-DD (default: today)")
    folder.add_argument("--dry-run", action="store_true", help="print the result; change no file")
    args = parser.parse_args(argv)
    directory, changelog = args.root / "changelog.d", args.root / "CHANGELOG.md"
    try:
        if args.command == "check":
            count = len(read_fragments(directory))
            print(f"{count} changelog fragment(s) valid")
            return 0
        if args.date and not re.fullmatch(r"\d{4}-\d{2}-\d{2}", args.date):
            raise FragmentError(f"date {args.date!r} is not YYYY-MM-DD")
        count = len(fragment_paths(directory))
        text = fold(changelog, directory, args.version, args.date, args.dry_run)
    except FragmentError as exc:
        print(exc, file=sys.stderr)
        return 1
    if args.dry_run:
        sys.stdout.write(text)
    else:
        print(f"folded {count} fragment(s) into {changelog.name}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
