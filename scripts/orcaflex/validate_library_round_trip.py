"""Round-trip the sanitized jumper/ and mooring/ OrcaFlex libraries (#2014).

A single-file model goes single -> modular -> single and is compared with its
source. A modular master goes modular -> single (s1) -> modular -> single (s2)
and s1 is compared with s2, so a loss in the first merge is not detected.
Comparison is ``semantic_diff.taxonomy.is_semantically_equivalent``; no second
comparator is used. YAML level only: nothing is loaded in OrcaFlex.

Each row carries no model values: path, role, route, outcome, failure class,
and diffs as [section, key, category]. Runs print JSON lines and exit 0 whatever
the outcomes; usage errors exit 2. The committed register, summary and pass
threshold are follow-up work.

Usage: PYTHONPATH=src python scripts/orcaflex/validate_library_round_trip.py
       [--root .] [--only docs/domains/orcaflex/<subset>/<file>.yml ...]
"""

from __future__ import annotations

import argparse
import hashlib
import json
import os
import sys
import tempfile
import traceback
from pathlib import Path

import yaml

from digitalmodel.solvers.orcaflex.format_converter.modular_to_single import (
    ModularToSingleConverter,
)
from digitalmodel.solvers.orcaflex.format_converter.single_to_modular import (
    SingleToModularConverter,
)
from digitalmodel.solvers.orcaflex.semantic_diff.taxonomy import is_semantically_equivalent
from digitalmodel.solvers.orcaflex.yaml_utils import orcaflex_load
from digitalmodel.solvers.orcaflex.yaml_validator import VALID_TOP_LEVEL_SECTIONS

LIBRARY = "docs/domains/orcaflex"
SUBSETS = ("jumper", "mooring")
MODEL_ROLES = ("single-candidate", "modular-master")
_DEPENDENCY_KEYS = ("BaseFile", "IncludeFile", "RestartingFrom")


def _path(name: str, value: object) -> Path:
    """Accept text or os.PathLike only; refuse bool, None, numbers and the rest."""
    if not isinstance(value, (str, os.PathLike)) or isinstance(value, bytes):
        raise TypeError(f"{name} must be a path, not {type(value).__name__}")
    return Path(value)


def role_of(relative: Path) -> str:
    """Role of a library file by its path alone (no parsing)."""
    if relative.name == "master.yml":
        return "modular-master"
    if relative.name == "spec.yml":
        return "spec"
    if relative.name == "parameters.yml" and relative.parent.name == "inputs":
        return "parameters"
    if "includes" in relative.parent.parts:
        return "include"
    return "single-candidate"


def enumerate_files(root: object) -> list[tuple[str, str]]:
    """(POSIX path relative to root, role) for every .yml file, sorted.

    Folders whose names end in .yml are skipped.
    """
    base = _path("root", root)
    found = []
    for subset in SUBSETS:
        for item in (base / LIBRARY / subset).rglob("*.yml"):
            if item.is_file():
                relative = item.relative_to(base)
                found.append((relative.as_posix(), role_of(relative)))
    return sorted(found)


def _frame(exc: BaseException) -> str:
    """Innermost digitalmodel.solvers.orcaflex frame as module.function."""
    where = ""
    for frame in traceback.extract_tb(exc.__traceback__):
        parts = Path(frame.filename).parts
        if "orcaflex" in parts and "solvers" in parts:
            where = f"{Path(frame.filename).stem}.{frame.name}"
    return where


def _compare(before: object, after: object, warnings: int) -> dict:
    if not isinstance(before, dict) or not isinstance(after, dict):
        return {"outcome": "fail", "failure_class": "not-a-mapping", "warnings": warnings}
    try:
        matched, diffs = is_semantically_equivalent(before, after)
    except TypeError:
        return {"outcome": "fail", "failure_class": "not-comparable", "warnings": warnings}
    return {
        "outcome": "pass" if matched else "fail",
        "failure_class": None if matched else "blocking-diff",
        "diffs": [[d.section, d.key, d.category.value] for d in diffs],
        "warnings": warnings,
    }


class _Refused(Exception):
    """A converter returned success=False."""


def _run(converter: object, source: Path, target: Path) -> int:
    """Run one existing converter; return its warning count."""
    report = converter.convert(source, target)
    if not report.success:
        raise _Refused
    return len(report.warnings)


def _split_and_merge(single: Path, work: Path, tag: str) -> tuple[dict, int]:
    """single -> modular -> single; return the loaded result and warnings."""
    modular, merged = work / f"{tag}-modular", work / f"{tag}.yml"
    warnings = _run(SingleToModularConverter(single), single, modular)
    warnings += _run(ModularToSingleConverter(), modular / "master.yml", merged)
    return orcaflex_load(merged)[0], warnings


def round_trip(root: object, relative: object) -> dict:
    """One register row for a single-file model or a modular master.

    ``relative`` is a .yml path under ``root``; any other role is not-applicable.
    """
    base, rel = _path("root", root), _path("relative", relative)
    if rel.anchor or ".." in rel.parts or rel.suffix != ".yml":
        raise ValueError(f"relative must be a .yml path inside root: {rel}")
    path = base / rel
    role = role_of(rel)
    row = {
        "path": rel.as_posix(),
        "role": role,
        "route": {"single-candidate": "single", "modular-master": "modular"}.get(role),
        "source_sha256": hashlib.sha256(path.read_bytes()).hexdigest(),
    }
    if role not in MODEL_ROLES:
        return {**row, "outcome": "not-applicable", "failure_class": None}
    try:
        source, _ = orcaflex_load(path)
    except (yaml.YAMLError, UnicodeDecodeError):
        return {**row, "outcome": "fail", "failure_class": "source-unparseable"}
    if role == "single-candidate":
        if not isinstance(source, dict) or not source.keys() & VALID_TOP_LEVEL_SECTIONS:
            return {**row, "outcome": "not-applicable", "failure_class": "not-a-model"}
        row["dependency"] = [key for key in _DEPENDENCY_KEYS if key in source]
    with tempfile.TemporaryDirectory() as tmp:
        work = Path(tmp)
        try:
            if role == "single-candidate":
                after, warnings = _split_and_merge(path, work, "s1")
                return {**row, **_compare(source, after, warnings)}
            s1 = work / "s1.yml"
            warnings = _run(ModularToSingleConverter(), path, s1)
            after, more = _split_and_merge(s1, work, "s2")
            return {**row, **_compare(orcaflex_load(s1)[0], after, warnings + more)}
        except _Refused:
            return {**row, "outcome": "fail", "failure_class": "converter-refused"}
        except Exception as exc:  # noqa: BLE001 - every converter fault is a row
            return {
                **row,
                "outcome": "fail",
                "failure_class": "converter-error",
                "error": [type(exc).__name__, _frame(exc)],
            }


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--root", default=".")
    parser.add_argument("--only", action="append", default=[])
    args = parser.parse_args(argv)
    root = Path(args.root)
    listed = dict(enumerate_files(root))
    targets = [Path(p).as_posix() for p in args.only] or [
        path for path, role in listed.items() if role in MODEL_ROLES
    ]
    unknown = [p for p in targets if p not in listed]
    if unknown:
        print(f"not a library .yml file under --root: {', '.join(unknown)}", file=sys.stderr)
        return 2
    for target in targets:
        print(json.dumps(round_trip(root, target), sort_keys=True))
    return 0


if __name__ == "__main__":
    sys.exit(main())
