# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Inventory comment-normalized duplicates without loading a solver or YAML.

Run from a checkout with --output-dir pointing to scratch storage. Outputs are
a proposal CSV, a separate reference CSV and a compact JSON count summary.
--ref COMMIT scans that commit's tree from git objects instead of the files on disk.
"""

import argparse
import contextlib
import csv
import hashlib
import io
import json
import os
import re
import subprocess
from collections import defaultdict
from pathlib import Path

PREFIX = "docs/domains/orcaflex/"
MODEL_KEYS = re.compile(
    rb"^(?:General|Environment|LineTypes|Vessels|BaseFile|IncludeFile):", re.M
)


def content_digest(data: bytes) -> str:
    """Discard full comment lines; retain blank lines, spacing and inline comments."""
    clean = b"\n".join(
        line for line in data.splitlines() if not line.lstrip().startswith(b"#")
    )
    return hashlib.sha256(clean).hexdigest()


def family(paths: list[str]) -> str:
    """Assign each set once; mixed sets go to other."""
    short = [p.removeprefix(PREFIX) for p in paths]
    if all(p.startswith(("mooring/buoy/", "mooring/buoy_converted/")) for p in short):
        return "buoy"
    if all(p.startswith("library/tier2_fast/") for p in short):
        return "tier2_fast"
    prefixes = ("examples/raw/", "examples/yml/", "library/model_library/")
    if all(p.startswith(prefixes) for p in short):
        return "examples_and_model_library"
    return "other"


def canonical_key(path: str, group: str) -> tuple:
    """Propose a location only; this does not establish provenance or validity."""
    short = path.removeprefix(PREFIX)
    rank = 0
    if group == "buoy":
        rank = int(not (short.startswith("mooring/buoy/") and "/modular/" not in short))
    elif group == "examples_and_model_library":
        prefixes = ("examples/raw/", "examples/yml/", "library/model_library/")
        rank = next(i for i, prefix in enumerate(prefixes) if short.startswith(prefix))
    return rank, len(Path(path).parts), path.casefold(), path


def git_env() -> dict:
    """The environment without another checkout's bindings."""
    env = os.environ.copy()
    for key in ("GIT_DIR", "GIT_WORK_TREE", "GIT_COMMON_DIR"):
        env.pop(key, None)
    return env


def tracked_paths(root: Path) -> list[str]:
    """Enumerate tracked inputs without inheriting another checkout's bindings."""
    result = subprocess.run(
        ["git", "ls-files", "-z"],
        cwd=root,
        env=git_env(),
        capture_output=True,
        check=True,
        creationflags=getattr(subprocess, "CREATE_NO_WINDOW", 0),
    )
    return [name for name in result.stdout.decode("utf-8").split("\0") if name]


def disk_reader(root: Path):
    """Bytes of a regular file in the checkout; None for a symlink or a missing file."""

    def read(name: str) -> bytes | None:
        path = root / name
        if path.is_symlink() or not path.is_file():
            return None
        return path.read_bytes()

    return read


@contextlib.contextmanager
def commit_files(root: Path, ref: str):
    """Yield the paths of a commit's tree and a reader of its regular-file blobs.

    Symlinks and submodules are listed but read as None, as on disk (#7637)."""
    env = git_env()
    listing = subprocess.run(
        ["git", "ls-tree", "-r", "-z", "--full-tree", f"{ref}^{{commit}}"],
        cwd=root, env=env, capture_output=True, check=True,
    ).stdout
    names, blobs = [], {}
    for entry in filter(None, listing.split(b"\0")):
        meta, name = entry.split(b"\t", 1)
        mode, kind, sha = meta.split()
        names.append(name.decode("utf-8"))
        if kind == b"blob" and mode in {b"100644", b"100755"}:
            blobs[names[-1]] = sha
    batch = subprocess.Popen(
        ["git", "cat-file", "--batch"], cwd=root, env=env,
        stdin=subprocess.PIPE, stdout=subprocess.PIPE,
    )

    def read(name: str) -> bytes | None:
        if name not in blobs:
            return None
        batch.stdin.write(blobs[name] + b"\n")
        batch.stdin.flush()
        size = int(batch.stdout.readline().split()[2])
        data = batch.stdout.read(size)
        batch.stdout.read(1)
        return data

    try:
        yield names, read
    finally:
        batch.stdin.close()
        batch.wait()


def duplicate_sets(root: Path, tracked: list[str], read=None) -> tuple[int, list]:
    """Include library/test YAML and other tracked YAML with a model top-level key."""
    read = read or disk_reader(root)
    groups = defaultdict(list)
    scanned = 0
    for name in tracked:
        if Path(name).suffix.lower() not in {".yml", ".yaml"}:
            continue
        data = read(name)
        if data is None:
            continue
        known_root = name.startswith((PREFIX, "tests/solvers/orcaflex/"))
        if not known_root and not MODEL_KEYS.search(data):
            continue
        groups[content_digest(data)].append(name)
        scanned += 1
    sets = sorted(
        (key, sorted(paths)) for key, paths in groups.items() if len(paths) > 1
    )
    return scanned, sets


def reference_hits(
    root: Path, tracked: list[str], sets: list, read=None
) -> tuple[int, dict]:
    """Find literal basename mentions, explicitly ambiguous for repeated basenames."""
    if not sets:
        return 0, {}
    read = read or disk_reader(root)
    names = {Path(p).name for _, paths in sets for p in paths}
    pattern = re.compile(
        "|".join(re.escape(n) for n in sorted(names, key=lambda n: (-len(n), n)))
    )
    references = defaultdict(set)
    documents = 0
    for name in tracked:
        if not name.startswith(("docs/", "tests/")):
            continue
        path = Path(name)
        if path.suffix.lower() not in {".md", ".rst", ".html", ".txt", ".py"}:
            continue
        data = read(name)
        if data is None:
            continue
        if path.name in {"DUPLICATE_SETS.md", "duplicate_inventory.py"}:
            continue
        documents += 1
        raw = io.BytesIO(data)
        with io.TextIOWrapper(raw, encoding="utf-8", errors="surrogateescape") as stream:
            for number, line in enumerate(stream, 1):
                for match in pattern.finditer(line):
                    references[match.group()].add(f"{name}:{number}")
    return documents, references


def write_table(output: Path, sets: list, references: dict) -> dict:
    """Write proposals with a basename join key into the separate reference table."""
    counts: dict[str, dict[str, int]] = defaultdict(
        lambda: {"sets": 0, "files": 0, "redundant": 0}
    )
    with output.open("w", encoding="utf-8", newline="") as stream:
        writer = csv.writer(stream, lineterminator="\n")
        writer.writerow(
            [
                "set_digest",
                "family",
                "path",
                "proposed_canonical",
                "reference_basename",
                "reference_count",
            ]
        )
        for digest, paths in sets:
            group = family(paths)
            proposed = min(paths, key=lambda p: canonical_key(p, group))
            counts[group]["sets"] += 1
            counts[group]["files"] += len(paths)
            counts[group]["redundant"] += len(paths) - 1
            for path in paths:
                basename = Path(path).name
                reference_count = len(references.get(basename, ()))
                writer.writerow(
                    [
                        digest,
                        group,
                        path,
                        str(path == proposed).lower(),
                        basename,
                        reference_count,
                    ]
                )
    return dict(counts)


def write_reference_table(output: Path, references: dict) -> None:
    """Store each ambiguous basename/location pair once, in deterministic order.

    A join is a discovery candidate only; a basename does not resolve a caller
    to any particular copy. Missing basenames have no reference rows.
    """
    with output.open("w", encoding="utf-8", newline="") as stream:
        writer = csv.writer(stream, lineterminator="\n")
        writer.writerow(["basename", "location"])
        for basename, locations in sorted(references.items()):
            for location in sorted(locations):
                writer.writerow([basename, location])


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "--root", type=Path, default=Path(__file__).resolve().parents[4]
    )
    parser.add_argument("--output-dir", type=Path, required=True)
    parser.add_argument("--ref", help="scan this commit's tree, not the files on disk")
    args = parser.parse_args()
    if args.ref is not None and not re.fullmatch(r"[0-9A-Za-z][\w./~^-]*", args.ref):
        parser.error("--ref must be a commit name, not an option or empty text")
    root = args.root.resolve()
    output = args.output_dir.resolve()
    if output == root or root in output.parents:
        parser.error("output directory must be outside the checkout")
    output.mkdir(parents=True, exist_ok=True)
    with contextlib.ExitStack() as stack:
        if args.ref is None:
            tracked, read = tracked_paths(root), disk_reader(root)
        else:
            tracked, read = stack.enter_context(commit_files(root, args.ref))
        scanned, sets = duplicate_sets(root, tracked, read)
        print(
            f"Hashed {scanned} candidate YAML files; {len(sets)} duplicate sets",
            flush=True,
        )
        documents, references = reference_hits(root, tracked, sets, read)
    table = output / "duplicate_sets.csv"
    counts = write_table(table, sets, references)
    reference_table = output / "duplicate_references.csv"
    write_reference_table(reference_table, references)
    result = {
        "schema_version": "2",
        "scanned": scanned,
        "sets": len(sets),
        "files": sum(len(paths) for _, paths in sets),
        "redundant": sum(len(paths) - 1 for _, paths in sets),
        "families": counts,
        "documents": documents,
        "table_bytes": table.stat().st_size,
        "reference_rows": sum(len(locations) for locations in references.values()),
        "reference_table_bytes": reference_table.stat().st_size,
    }
    text = json.dumps(result, indent=2) + "\n"
    (output / "duplicate_counts.json").write_text(text, encoding="utf-8", newline="")
    print(text)


if __name__ == "__main__":
    main()
