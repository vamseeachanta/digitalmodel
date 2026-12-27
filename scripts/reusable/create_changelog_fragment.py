#!/usr/bin/env python3
"""Create one checked changelog fragment from approved release-note text."""

from __future__ import annotations

import argparse
import re
import sys
from pathlib import Path

import yaml
from yaml.resolver import BaseResolver

if __name__ == "__main__":
    sys.dont_write_bytecode = True  # Keep --dry from creating a scripts cache.
    sys.path.insert(0, str(Path(__file__).resolve().parents[2]))

from scripts import changelog_fragments as checker

EXAMPLE = """Example from PR #9122 (before the fragment exists), in change.yaml:
  issue: 9109
  short_name: resonance-margin
  release_note: >-
    Add `resonance_margin` to seakeeping: it compares a natural period of stated
    basis (dry, added inertia or solver) with the encounter-shifted wave peak
    period against the caller's operating margin.

  python scripts/reusable/create_changelog_fragment.py change.yaml --dry

Omit --dry to create the file. Supply the full approved sentence without a bullet.
"""
FIELDS = {"issue", "short_name", "release_note"}


def parse_change(source: Path) -> tuple[str, str]:
    # Inspect scalar nodes before YAML can collapse duplicate keys or reinterpret
    # an issue such as 012 as an octal number.
    document = yaml.compose(source.read_text(encoding="utf-8"), Loader=yaml.SafeLoader)
    if (
        not isinstance(document, yaml.MappingNode)
        or document.tag != BaseResolver.DEFAULT_MAPPING_TAG
    ):
        raise ValueError("expected a mapping with issue, short_name and release_note")
    fields = {}
    for key, value in document.value:
        if (
            not isinstance(key, yaml.ScalarNode)
            or key.tag != BaseResolver.DEFAULT_SCALAR_TAG
            or key.value not in FIELDS
        ):
            raise ValueError("only issue, short_name and release_note are allowed")
        name = key.value
        if name in fields:
            raise ValueError(f"duplicate field: {name}")
        if not isinstance(value, yaml.ScalarNode):
            raise ValueError(f"{name} must be a single value")
        if name == "issue":
            if value.tag not in (
                BaseResolver.DEFAULT_SCALAR_TAG,
                "tag:yaml.org,2002:int",
            ) or not re.fullmatch(r"[1-9][0-9]*", value.value):
                raise ValueError("issue must be a positive decimal integer")
        elif value.tag != BaseResolver.DEFAULT_SCALAR_TAG:
            raise ValueError(f"{name}: expected plain text")
        fields[name] = value.value
    if missing := FIELDS - fields.keys():
        raise ValueError(f"missing {', '.join(sorted(missing))}")

    issue, short = fields["issue"], fields["short_name"]
    if not re.fullmatch(r"[A-Za-z0-9]+(?:[._-][A-Za-z0-9]+)*", short):
        raise ValueError(
            "short_name must contain letters or digits separated by '-', '_' or '.'"
        )
    note = fields["release_note"].strip()
    if (
        not note
        or not note.isprintable()
        or re.match(
            r"(?:[-*+]|[0-9]+[.)]|#{1,6})(?:\s|$)|<<<<<<<|=======|>>>>>>>", note
        )
    ):
        raise ValueError(
            "release_note must be one nonempty line without a heading, bullet or conflict marker"
        )
    return f"{issue}-{short}.md", f"- {note}\n"


def create_fragment(root: Path, source: Path, dry: bool) -> None:
    filename, item = parse_change(source)
    directory = root / "changelog.d"
    if directory.is_symlink() or not directory.is_dir():
        raise ValueError(f"{directory}: expected an existing directory, not a symlink")
    target = directory / filename
    if target.exists() or target.is_symlink():
        raise FileExistsError(f"{target} already exists")
    if dry:
        checker.read_fragments(directory)
        print(f"Would create changelog.d/{filename}")
        print(item, end="")
        return

    # Exclusive creation also protects against a concurrent run after the check.
    stream = target.open("x", encoding="utf-8", newline="\n")
    try:
        with stream:
            stream.write(item)
        checker.read_fragments(directory)
    except (OSError, ValueError):
        target.unlink()
        raise
    print(f"Created changelog.d/{filename}")


def main() -> int:
    parser = argparse.ArgumentParser(
        description=__doc__,
        epilog=EXAMPLE,
        formatter_class=argparse.RawDescriptionHelpFormatter,
    )
    parser.add_argument(
        "source",
        type=Path,
        nargs="?",
        default=Path("change.yaml"),
        help="input YAML (default: change.yaml)",
    )
    parser.add_argument(
        "--root",
        type=Path,
        default=checker.ROOT,
        help="repository root (default: this checkout)",
    )
    parser.add_argument(
        "--dry",
        action="store_true",
        help="check existing fragments and preview without writing",
    )
    args = parser.parse_args()
    try:
        create_fragment(args.root, args.source, args.dry)
    except yaml.YAMLError as exc:
        parser.error(f"{args.source}: invalid YAML: {exc}")
    except (OSError, ValueError) as exc:
        parser.error(str(exc))
    return 0


if __name__ == "__main__":
    sys.exit(main())
