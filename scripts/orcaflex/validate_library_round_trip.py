"""Round-trip the sanitized jumper/ and mooring/ OrcaFlex libraries (#2014).

Single-file models go single -> modular -> single and are compared with the
source. Modular masters go modular -> single (s1) -> modular -> single (s2) and
s1 is compared with s2, so a loss in the first merge is not detected. The
existing converters and ``is_semantically_equivalent`` do the work; YAML level
only. A dependency key (BaseFile, IncludeFile, RestartingFrom) that changes
top-level position fails as dependency-moved, because OrcaFlex loads a file in
order. A top-level section that names an object defined in a later
section, where the source did not, fails as reference-order; a name may be
text, a bool, an integer, a float or a date, as YAML reads an unquoted name,
and is compared as text. Rows carry no
model values. Runs print JSON lines and exit 0 whatever the outcomes; a root with no library file, or an unknown --only path, exits 2.

Usage: PYTHONPATH=src python scripts/orcaflex/validate_library_round_trip.py
       [--root .] [--only docs/domains/orcaflex/<subset>/<file>.yml ...]
"""

from __future__ import annotations

import argparse
import hashlib
import json
import math
import os
import sys
import tempfile
import traceback
from datetime import date, datetime
from pathlib import Path

import numpy as np
import yaml

from digitalmodel.solvers.orcaflex.format_converter.modular_to_single import ModularToSingleConverter
from digitalmodel.solvers.orcaflex.format_converter.single_to_modular import SingleToModularConverter
from digitalmodel.solvers.orcaflex.semantic_diff.taxonomy import is_semantically_equivalent
from digitalmodel.solvers.orcaflex.yaml_utils import orcaflex_load
from digitalmodel.solvers.orcaflex.yaml_validator import VALID_TOP_LEVEL_SECTIONS

LIBRARY = "docs/domains/orcaflex"
SUBSETS = ("jumper", "mooring")
ROUTES = {"single-candidate": "single", "modular-master": "modular"}
_DEPENDENCY_KEYS = ("BaseFile", "IncludeFile", "RestartingFrom")


class _Refused(Exception):
    """A converter returned success=False."""


def _path(name: str, value: object) -> Path:
    """Accept text or os.PathLike only; refuse bool, None, numbers and the rest."""
    if not isinstance(value, (str, os.PathLike)):
        raise TypeError(f"{name} must be a path, not {type(value).__name__}")
    return Path(value)


def role_of(relative: Path) -> str:
    """Role of a library file by its path alone (no parsing)."""
    if relative.name in ("master.yml", "spec.yml"):
        return "modular-master" if relative.name == "master.yml" else "spec"
    if relative.name == "parameters.yml" and relative.parent.name == "inputs":
        return "parameters"
    return "include" if "includes" in relative.parent.parts else "single-candidate"


def enumerate_files(root: object) -> list[tuple[str, str]]:
    """Sorted (POSIX path relative to root, role) of every .yml file, not folder."""
    base = _path("root", root)
    found = [
        (item.relative_to(base).as_posix(), role_of(item.relative_to(base)))
        for subset in SUBSETS
        for item in (base / LIBRARY / subset).rglob("*.yml")
        if item.is_file() and item.suffix == ".yml"
    ]
    return sorted(found)


def _frame(exc: BaseException) -> str:
    """Innermost digitalmodel.solvers.orcaflex frame as module.function."""
    frames = [
        f"{Path(f.filename).stem}.{f.name}"
        for f in traceback.extract_tb(exc.__traceback__)
        if {"solvers", "orcaflex"} <= set(Path(f.filename).parts)
    ]
    return frames[-1] if frames else ""


def _run(converter: object, source: Path, target: Path) -> int:
    report = converter.convert(source, target)
    if not report.success:
        raise _Refused
    return len(report.warnings)


def _split_and_merge(single: Path, work: Path, tag: str) -> tuple[object, int]:
    """single -> modular -> single; the loaded result and the warning count."""
    modular, merged = work / f"{tag}-modular", work / f"{tag}.yml"
    warnings = _run(SingleToModularConverter(single), single, modular)
    warnings += _run(ModularToSingleConverter(), modular / "master.yml", merged)
    return orcaflex_load(merged)[0], warnings


def _name(value: object) -> str | None:
    """``value`` as an object name, or None if it cannot name an object.

    YAML 1.1 reads an unquoted name by its look: ``Name: 7`` as int 7,
    ``1.5`` as float 1.5, ``On`` or ``Yes`` as True, ``2026-01-01`` as a date
    and ``12:30:00`` as int 45000; a reference written the same way loads the
    same way. So each is read as text: a bool or NumPy bool as
    ``str(bool(value))`` (checked before int, as bool is an int), a non-bool
    integer (Python or NumPy, not np.timedelta64) as ``str(int(value))``, a
    non-NaN float or NumPy float as ``repr(float(value))``, and a date or
    datetime as ISO text. Int 7 and float 7.0 stay apart (``"7"``, ``"7.0"``).
    None (``node.get("Name")`` of a dict with no Name), NaN, complex,
    durations, np.datetime64 and every container name nothing (None).
    """
    if isinstance(value, str):
        return value
    if isinstance(value, (bool, np.bool_)):
        return str(bool(value))
    if isinstance(value, (int, np.integer)) and not isinstance(value, np.timedelta64):
        return str(int(value))
    if isinstance(value, (float, np.floating)):
        return None if math.isnan(value) else repr(float(value))
    return value.isoformat(sep=" ") if isinstance(value, datetime) else (
        value.isoformat() if isinstance(value, date) else None)


def _names(node: object) -> set[str]:
    """Every key and value anywhere under ``node`` that can name an object (``_name``)."""
    if isinstance(node, dict):
        return {n for k in node if (n := _name(k)) is not None} | {
            n for v in node.values() for n in _names(v)}
    if isinstance(node, list):
        return {n for v in node for n in _names(v)}
    return {n} if (n := _name(node)) is not None else set()


def _defined(node: object) -> set[str]:
    """Object names defined under ``node``: each ``Name`` value that ``_name`` accepts."""
    if isinstance(node, dict):
        own = {n} if (n := _name(node.get("Name"))) is not None else set()
        return own | {n for v in node.values() for n in _defined(v)}
    if isinstance(node, list):
        return {n for v in node for n in _defined(v)}
    return set()


def _forward_references(document: dict) -> set[tuple[str, str, str]]:
    """(section, later section, name) where a top-level section names an object
    that is defined in a later top-level section.

    Nothing is skipped: every name a section holds, its own definitions
    included, is looked up in the later sections, so an object anywhere whose
    name reads as the same value (YAML ``On``/``Yes``, ``007``/``7``) does not
    hide a later definer. OrcaFlex names are unique, so a name defined both in
    a section and in a later one is a collision or an invalid model, and fails.

    Orcina: "the referenced object appears before any references to it".
    """
    keys = [key for key in document if isinstance(key, str)]
    defined = [_defined(document[key]) for key in keys]
    found = set()
    for i, key in enumerate(keys):
        for name in _names(document[key]):
            later = next((keys[j] for j in range(i + 1, len(keys)) if name in defined[j]), None)
            if later:
                found.add((key, later, name))
    return found


def _compare(before: dict, after: object) -> dict:
    """Semantic comparison plus the top-level load order the comparison ignores.

    OrcaFlex reads a text file line by line and ``BaseFile`` clears the model
    before loading, so a dependency key (``_DEPENDENCY_KEYS``) at a different
    top-level index in ``after`` than in ``before`` fails as dependency-moved.
    A reference to an object defined in a later top-level section, absent
    from ``before``, fails as reference-order (``reference_order`` lists each
    as [section, later section]). Any other change of top-level order is
    reported in ``section_order_changed`` and does not fail the row.
    """
    if not isinstance(after, dict):
        return {"outcome": "fail", "failure_class": "not-a-mapping"}
    try:
        matched, diffs = is_semantically_equivalent(before, after)
    except TypeError:
        return {"outcome": "fail", "failure_class": "not-comparable"}
    order, order_after = list(before), list(after)
    moved = [key for key in _DEPENDENCY_KEYS
             if key in before and (key not in after or order.index(key) != order_after.index(key))]
    forward = sorted({(a, b) for a, b, _ in _forward_references(after) - _forward_references(before)})
    failure = ("blocking-diff" if not matched else "dependency-moved" if moved
               else "reference-order" if forward else None)
    return {
        "outcome": "fail" if failure else "pass",
        "failure_class": failure,
        "diffs": [[d.section, d.key, d.category.value] for d in diffs],
        "dependency_moved": moved,
        "reference_order": [list(pair) for pair in forward],
        "section_order_changed": order != order_after,
    }


def round_trip(root: object, relative: object) -> dict:
    """One row for the .yml file at ``relative`` under ``root``.

    Roles other than single-candidate and modular-master are not-applicable.
    """
    base, rel = _path("root", root), _path("relative", relative)
    if rel.anchor or ".." in rel.parts or rel.suffix != ".yml":
        raise ValueError(f"relative must be a .yml path inside root: {rel}")
    path, role = base / rel, role_of(rel)
    row = {
        "path": rel.as_posix(), "role": role, "route": ROUTES.get(role),
        "source_sha256": hashlib.sha256(path.read_bytes()).hexdigest(),
    }
    if role not in ROUTES:
        return {**row, "outcome": "not-applicable", "failure_class": None}
    try:
        source = orcaflex_load(path)[0]
    except (yaml.YAMLError, UnicodeDecodeError):
        return {**row, "outcome": "fail", "failure_class": "source-unparseable"}
    if role == "single-candidate":
        if not isinstance(source, dict) or not source.keys() & VALID_TOP_LEVEL_SECTIONS:
            return {**row, "outcome": "not-applicable", "failure_class": "not-a-model"}
    with tempfile.TemporaryDirectory() as tmp:
        work = Path(tmp)
        try:
            warnings = 0
            if role == "modular-master":
                path = work / "s0.yml"
                warnings = _run(ModularToSingleConverter(), base / rel, path)
                source = orcaflex_load(path)[0]
            row["dependency"] = [key for key in _DEPENDENCY_KEYS if key in source]
            after, more = _split_and_merge(path, work, "s1")
            row["warnings"] = warnings + more
            return {**row, **_compare(source, after)}
        except _Refused:
            return {**row, "outcome": "fail", "failure_class": "converter-refused"}
        except Exception as exc:  # noqa: BLE001 - every converter fault is a row
            return {**row, "outcome": "fail", "failure_class": "converter-error",
                    "error": [type(exc).__name__, _frame(exc)]}


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--root", default=".")
    parser.add_argument("--only", action="append", default=[])
    args = parser.parse_args(argv)
    listed = dict(enumerate_files(args.root))
    if not listed:
        print(f"no library .yml file under --root {args.root}", file=sys.stderr)
        return 2
    targets = list(dict.fromkeys(Path(p).as_posix() for p in args.only)) or [
        path for path, role in listed.items() if role in ROUTES
    ]
    unknown = [p for p in targets if p not in listed]
    if unknown:
        print(f"not a library .yml file under --root: {', '.join(unknown)}", file=sys.stderr)
        return 2
    for target in targets:
        print(json.dumps(round_trip(args.root, target), sort_keys=True))
    return 0


if __name__ == "__main__":
    sys.exit(main())
