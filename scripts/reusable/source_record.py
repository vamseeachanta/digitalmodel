#!/usr/bin/env python3
"""Record a source for local data or audit Python numeric literals offline.

Write FILE.sources.json beside FILE. All six source fields are required to
write. For datasets SHA-256 covers the exact file bytes. In UTF-8 Python,
select a top-level assignment by name or one literal by LINE:COLUMN (one-based
UTF-8 byte column). Run --check to discover selectors, including indices and
defaults. Named records hash the assignment. Positional records hash the whole
module so a shifted line cannot silently transfer a review to another number.

Writers reserve FILE.sources.json.lock before reading the records. If busy,
retry after the other writer finishes. After a crash, remove the empty lock
directory only after confirming that no writer is active. --dry and --check
read the last published version without taking the lock.

This checks record structure and data integrity. It cannot authenticate a
review, verify the publication or grant permission to redistribute data.
Exit 0 for success, 1 for gaps or stale records, 2 for invalid input.
"""

from __future__ import annotations

import argparse
import ast
import hashlib
import json
import math
import re
import tempfile
from contextlib import contextmanager, nullcontext
from datetime import date
from pathlib import Path

EXAMPLE = (
    "python scripts/reusable/source_record.py data/f109_soil_friction/data.json "
    "--source DNV-RP-F109 --edition 2010-10 --locator 'Clause 3.4.6 (assumed)' "
    "--retrieved 2026-12-26 --licence restricted --checked-by repo-audit --dry"
)
FIELDS = ("source", "edition", "locator", "retrieved", "licence", "checked_by")
LICENCES = ("public-domain", "open", "restricted", "unknown")


def validate(record):
    if not isinstance(record, dict) or set(record) != {*FIELDS, "sha256"}:
        raise ValueError(f"expected record fields {', '.join(FIELDS)}, sha256")
    for key, value in record.items():
        if not isinstance(value, str) or not value.strip() or not value.isprintable():
            raise ValueError(f"missing or invalid {key}")
    if record["licence"] not in LICENCES:
        raise ValueError(f"licence must be one of {', '.join(LICENCES)}")
    try:
        if date.fromisoformat(record["retrieved"]).isoformat() != record["retrieved"]:
            raise ValueError
    except ValueError:
        raise ValueError("retrieved must be a calendar date YYYY-MM-DD") from None
    if not re.fullmatch("[a-f0-9]{64}", record["sha256"]):
        raise ValueError("invalid sha256")


def unique_object(pairs):
    obj = {}
    for key, value in pairs:
        if key in obj:
            raise ValueError(f"duplicate JSON key {key!r}")
        obj[key] = value
    return obj


def load_records(sidecar, name):
    if not sidecar.exists():
        return {}
    if not sidecar.is_file():
        raise ValueError("expected a regular record file")
    doc = json.loads(
        sidecar.read_text(encoding="utf-8"), object_pairs_hook=unique_object
    )
    if (
        not isinstance(doc, dict)
        or set(doc) != {"file", "records"}
        or doc["file"] != name
    ):
        raise ValueError(f"expected a source record for {name}")
    records = doc["records"]
    if not isinstance(records, dict) or not records:
        raise ValueError("expected nonempty records")
    for selector, record in records.items():
        if not selector.isidentifier() and not re.fullmatch(
            r"[1-9]\d*:[1-9]\d*", selector
        ):
            raise ValueError(f"invalid selector {selector!r}")
        if not name.lower().endswith(".py") and selector != "file":
            raise ValueError("expected a file record for a dataset")
        validate(record)
    return records


def assignment_name(node):
    if isinstance(node, ast.Assign) and len(node.targets) == 1:
        target = node.targets[0]
    elif isinstance(node, ast.AnnAssign):
        target = node.target
    else:
        return None
    return target.id if isinstance(target, ast.Name) else None


def python_inventory(path):
    """Index actual literals without importing the module or rounding values."""
    raw = path.read_bytes()
    source = raw.decode("utf-8-sig")
    tree = ast.parse(source, filename=str(path))
    lines = source.encode().replace(b"\r\n", b"\n").replace(b"\r", b"\n").split(b"\n")
    module_hash = hashlib.sha256(raw).hexdigest()
    digests = {}
    numbers = {}
    names = set()
    ambiguous = set()
    for statement in tree.body:
        symbol = assignment_name(statement)
        if symbol in names:
            ambiguous.add(symbol)
        if symbol:
            names.add(symbol)

        negative = set()
        for node in ast.walk(statement):
            if isinstance(node, ast.UnaryOp) and isinstance(node.op, ast.USub):
                negative.add(node.operand)
            if not isinstance(node, ast.Constant) or type(node.value) not in (
                int,
                float,
                complex,
            ):
                continue
            if isinstance(node.value, (float, complex)) and not math.isfinite(
                abs(node.value)
            ):
                raise ValueError(f"non-finite number on line {node.lineno}")
            # AST columns count UTF-8 bytes. Keep the exact literal spelling.
            pos = (node.lineno, node.col_offset + 1)
            literal = lines[node.lineno - 1][node.col_offset : node.end_col_offset]
            sign = "-" if node in negative else ""
            numbers[pos] = (sign + literal.decode(), symbol)
            digests[f"{pos[0]}:{pos[1]}"] = module_hash
            if symbol and symbol not in digests:
                block = lines[statement.lineno - 1 : statement.end_lineno]
                block[-1] = block[-1][: statement.end_col_offset]
                block[0] = block[0][statement.col_offset :]
                digests[symbol] = hashlib.sha256(b"\n".join(block)).hexdigest()
    for name in ambiguous:
        digests.pop(name, None)
    return digests, numbers


def check(path, records, digests, numbers):
    valid = set()
    for key, record in sorted(records.items()):
        if digests.get(key) == record["sha256"]:
            valid.add(key)
        else:
            print(f"{path}: {key}: stale record (changed or missing data)")
    failed = len(valid) != len(records)
    for (line, col), (literal, symbol) in sorted(numbers.items()):
        location = f"{line}:{col}"
        if symbol not in valid and location not in valid:
            label = f" ({symbol})" if symbol in digests else ""
            print(f"{path}:{location}: no current record for {literal}{label}")
            failed = True
    if not records and not numbers:
        print(f"{path}: no source record")
        failed = True
    if not failed:
        print(f"{path}: {len(valid)} current record(s)")
    return int(failed)


def save(sidecar, content):
    if sidecar.exists() and sidecar.read_bytes() == content:
        return
    with tempfile.TemporaryDirectory(dir=sidecar.parent) as folder:
        temp = Path(folder) / "record"
        temp.write_bytes(content)
        temp.replace(sidecar)


@contextmanager
def writer_lock(sidecar: Path):
    """Reserve the validated sidecar path across reads and atomic replacement."""
    # Lock a stable sibling because save() replaces the sidecar itself.
    lock = sidecar.with_name(sidecar.name + ".lock")
    try:
        lock.mkdir()
    except FileExistsError:
        raise ValueError(f"{lock} exists, retry when the writer finishes") from None
    try:
        yield
    finally:
        lock.rmdir()


def run(args):
    """Accept parsed CLI options for a relative file, selector and text metadata."""
    path = args.file
    sidecar = path.with_name(path.name + ".sources.json")
    if (
        not str(path).isprintable()
        or path.is_absolute()
        or ".." in path.parts
        or ".git" in path.parts
    ):
        raise ValueError("use a relative path without '..' or .git")
    if any(p.is_symlink() for p in (path, *path.parents, sidecar)):
        raise ValueError("symbolic links are not supported")
    if not path.is_file() or not path.stat().st_size:
        raise ValueError(f"{path}: expected a nonempty regular file")
    if path.suffix.lower() == ".py":
        digests, numbers = python_inventory(path)
        selector = args.select
    else:
        if args.select is not None:
            raise ValueError("--select requires a Python module")
        with path.open("rb") as stream:
            digest = hashlib.file_digest(stream, "sha256").hexdigest()
        digests, numbers, selector = {"file": digest}, {}, "file"

    metadata = {field: getattr(args, field) for field in FIELDS}
    if args.check:
        if (
            args.select is not None
            or args.replace
            or any(v is not None for v in metadata.values())
        ):
            raise ValueError("--check takes only the file")
        return check(path, load_records(sidecar, path.name), digests, numbers)

    if selector not in digests:
        raise ValueError("use --select NAME or LINE:COLUMN from --check")
    record = dict(metadata, sha256=digests[selector])
    validate(record)
    with nullcontext() if args.dry else writer_lock(sidecar):
        records = load_records(sidecar, path.name)
        if selector in records and records[selector] != record and not args.replace:
            raise ValueError(
                f"{selector} already recorded, review changes before --replace"
            )
        records[selector] = record
        doc = {"file": path.name, "records": records}
        content = json.dumps(doc, indent=2, sort_keys=True) + "\n"
        if args.dry:
            print(content, end="")
        else:
            save(sidecar, content.encode())
    return 0


def main():
    parser = argparse.ArgumentParser(
        description=__doc__,
        formatter_class=argparse.RawDescriptionHelpFormatter,
        epilog=f"Example (preview only)\n  {EXAMPLE}",
        allow_abbrev=False,
    )
    parser.add_argument("file", type=Path, help="relative path to data or a .py module")
    mode = parser.add_mutually_exclusive_group()
    mode.add_argument(
        "--check", action="store_true", help="audit all records and literals"
    )
    mode.add_argument(
        "--dry", action="store_true", help="show proposed JSON without writing"
    )
    parser.add_argument(
        "--replace", action="store_true", help="update a reviewed record"
    )
    parser.add_argument("--select", help="Python assignment name or LINE:COLUMN")
    parser.add_argument("--source", help="publication or dataset identifier")
    parser.add_argument("--edition", help="edition or revision")
    parser.add_argument("--locator", help="clause or table number")
    parser.add_argument("--retrieved", help="retrieval date YYYY-MM-DD")
    parser.add_argument("--licence", choices=LICENCES, help="reuse status")
    parser.add_argument("--checked-by", help="reviewer role or public identifier")
    args = parser.parse_args()
    try:
        return run(args)
    except (OSError, ValueError, SyntaxError, RecursionError) as exc:
        parser.error(str(exc))


if __name__ == "__main__":
    raise SystemExit(main())
