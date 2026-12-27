#!/usr/bin/env python3
"""Find reusable scripts by need, then search other Python module docstrings."""

import argparse
import ast
import json
import math
import re
import warnings
from pathlib import Path

SCRIPTS = Path(__file__).resolve().parents[1]
REUSABLE = SCRIPTS / "reusable"
TEXT_FIELDS = ("name", "need", "replaces", "input", "output", "example")
COMMON_WORDS = set(
    "a an and find for from in of on or python script scripts the to with".split()
)
COMMAND = re.compile(
    r"^(?:usage:\s*)?(?:\$\s*)?((?:uv run )?python3?\s+(?:\./)?(\S+\.py)(?:\s+.*)?)$",
    re.IGNORECASE,
)


def read_record(path: Path) -> dict:
    """Validate a record against its sibling, never a path supplied by JSON."""
    if path.is_symlink() or not path.is_file():
        raise ValueError(f"{path.name} must be a regular file")
    try:
        record = json.loads(path.read_text(encoding="utf-8"))
    except ValueError as exc:
        raise ValueError(f"{path.name} contains invalid JSON ({exc})") from exc
    if not isinstance(record, dict):
        raise ValueError(f"{path.name} must contain a JSON object")
    for field in TEXT_FIELDS:
        value = record.get(field)
        if not isinstance(value, str) or not value.strip() or not value.isprintable():
            raise ValueError(f"{path.name} needs nonempty, printable text for {field}")
    minutes = record.get("minutes_saved_per_use")
    if (
        type(minutes) not in (int, float)
        or minutes < 0
        or isinstance(minutes, float)
        and not math.isfinite(minutes)
    ):
        raise ValueError(f"{path.name} needs finite nonnegative minutes_saved_per_use")
    if record["name"] != path.stem or not re.fullmatch(r"[\w-]+", path.stem):
        raise ValueError(f"{path.name} needs a script name matching its filename")
    script = path.with_suffix(".py")
    if script.is_symlink() or not script.is_file():
        raise ValueError(f"{path.name} needs a regular script {script.name}")
    fields = {field: record[field] for field in TEXT_FIELDS}
    return {
        **fields,
        "minutes_saved_per_use": minutes,
        "path": script.relative_to(SCRIPTS.parent).as_posix(),
        "source": "record",
    }


def words(text: str) -> set[str]:
    """Match distinct words, treating underscores and punctuation as spaces."""
    return set(re.findall(r"[^\W_]+", text.casefold()))


def example(doc: str, path: str) -> str | None:
    """Return the first documented invocation of this script, if present."""
    for line in re.sub(r"\\\n\s*", " ", doc).splitlines():
        match = COMMAND.match(line.strip(" \t`"))
        if match and match[2] in (path, Path(path).name):
            return match[1]
    return None


def search(query: set[str], records: list[dict]) -> list[dict]:
    """Rank by source, word coverage, summary matches and finally path."""
    matches = []

    def add(row: dict, details: str) -> None:
        primary = words(row["name"] + " " + row["need"])
        hits = query & (primary | words(details))
        if hits:
            rank = (
                row["source"] != "record",
                -len(hits),
                -len(query & primary),
                row["path"],
            )
            matches.append((rank, row))

    recorded = {row["path"] for row in records}
    for row in records:
        add(row, " ".join(row[key] for key in ("replaces", "input", "output")))
    for script in SCRIPTS.rglob("*.py"):
        path = script.relative_to(SCRIPTS.parent).as_posix()
        if path in recorded or script.is_symlink() or not script.is_file():
            continue
        try:
            with warnings.catch_warnings():
                warnings.simplefilter("ignore", SyntaxWarning)
                doc = ast.get_docstring(ast.parse(script.read_bytes()))
        except SyntaxError:
            continue  # Some legacy scripts use older Python syntax.
        if doc and doc.strip():
            add(
                {
                    "name": script.stem,
                    "path": path,
                    "source": "docstring",
                    "need": doc.strip().splitlines()[0],
                    "example": example(doc, path),
                },
                doc,
            )
    return [row for _, row in sorted(matches)[:10]]


def main() -> None:
    parser = argparse.ArgumentParser(
        description=__doc__,
        epilog='Example: python scripts/reusable/find_script.py "changelog fragments"',
    )
    parser.add_argument(
        "need", nargs="?", help="words describing the task (up to ten results)"
    )
    parser.add_argument(
        "--json", action="store_true", help="print machine-readable JSON"
    )
    parser.add_argument(
        "--check", action="store_true", help="validate every record and exit"
    )
    args = parser.parse_args()
    if args.check and args.need is not None:
        parser.error("--check takes no search words")
    query = words(args.need or "")
    if not args.check and not query:
        parser.error("provide words describing the need")
    try:
        paths = sorted(REUSABLE.glob("*.json"))
        if not paths:
            parser.error("no records found in scripts/reusable")
        records = [read_record(path) for path in paths]
        if args.check:
            count = len(records)
            print(
                json.dumps({"checked": count})
                if args.json
                else f"Checked {count} record(s)"
            )
            return
        results = search(query - COMMON_WORDS or query, records)
    except (OSError, ValueError) as exc:
        parser.error(str(exc))

    if args.json:
        print(json.dumps(results, indent=2, allow_nan=False))
    elif not results:
        print("No matches found.")
    else:
        for row in results:
            print(f"{row['path']} [{row['source']}]  {row['need']}")
            print(f"  {row['example'] or 'No example documented.'}")


if __name__ == "__main__":
    main()
