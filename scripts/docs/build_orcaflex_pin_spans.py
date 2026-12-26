#!/usr/bin/env python3
"""Record the definition spans that the OrcaFlex agent pack cites at its code pin.

The pack's implementation-map rows cite line ranges at the code pin
``fb8a214bdb622ed04f0b6473a9311695c9a5a314``. That commit predates the
2026-11-23 history reset and is not on main, so a CI checkout cannot read it.
This script reads each cited file at the pin through Git and writes, for each
cited symbol, every span at which that qualified name is defined, together with
the file's blob id at the pin. ``tests/docs/test_orcaflex_helper_evidence.py``
compares the pack against this record.

Usage (from a clone that holds the pin)::

    python scripts/docs/build_orcaflex_pin_spans.py          # rewrite the record
    python scripts/docs/build_orcaflex_pin_spans.py --check  # reread and compare
"""

from __future__ import annotations

import argparse
import ast
import json
import re
import sys
import warnings
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
PACK = ROOT / "src/digitalmodel/solvers/orcaflex/docs/agent-pack.md"
RECORD = ROOT / "tests/docs/orcaflex_pin_definition_spans.json"
PIN = "fb8a214bdb622ed04f0b6473a9311695c9a5a314"
MAP_ROW = re.compile(r"^\| `([\w.]+)` \[([\w./-]+\.py):L(\d+)-L(\d+)\] \|", re.M)
ABSENT = "Mapped symbol absent at code revision"


def definition_spans(source: str) -> dict[str, list[tuple[int, int]]]:
    """Qualified name -> (def line, end line) for every class and function,
    including definitions nested in loops or branches of a function body."""
    spans: dict[str, list[tuple[int, int]]] = {}

    def visit(node, stack):
        for child in ast.iter_child_nodes(node):
            if isinstance(child, (ast.FunctionDef, ast.AsyncFunctionDef, ast.ClassDef)):
                name = ".".join([*stack, child.name])
                spans.setdefault(name, []).append((child.lineno, child.end_lineno))
                visit(child, [*stack, child.name])
            else:
                visit(child, stack)

    with warnings.catch_warnings():  # pinned sources hold invalid escape sequences
        warnings.simplefilter("ignore", SyntaxWarning)
        tree = ast.parse(source)
    visit(tree, [])
    return spans


def map_rows(pack: str) -> list[tuple[str, str, int, int]]:
    """(symbol, path, first line, last line) of each row not marked absent."""
    return [
        (m.group(1), m.group(2), int(m.group(3)), int(m.group(4)))
        for m in MAP_ROW.finditer(pack)
        if ABSENT not in pack[m.end():pack.find("\n", m.end())]
    ]


def build() -> dict:
    sys.path.insert(0, str(ROOT / "src"))
    from digitalmodel.legacy_evidence import git_output

    cited: dict[str, set[str]] = {}
    for name, path, _, _ in map_rows(PACK.read_text(encoding="utf-8")):
        cited.setdefault(path, set()).add(name)
    files = {}
    for path in sorted(cited):
        blob = git_output(["-C", str(ROOT)], "rev-parse", f"{PIN}:{path}").decode().strip()
        source = git_output(["-C", str(ROOT)], "cat-file", "blob", blob).decode("utf-8")
        spans = definition_spans(source)
        files[path] = {
            "blob": blob,
            "definitions": {n: [list(s) for s in spans.get(n, [])] for n in sorted(cited[path])},
        }
    return {"pin": PIN, "files": files}


def render(record: dict) -> str:
    """One line per cited file, so a rebuilt record diffs by file."""
    lines = [f' {json.dumps(path)}: {json.dumps(entry, sort_keys=True)}'
             for path, entry in record["files"].items()]
    return ('{"pin": ' + json.dumps(record["pin"]) + ', "files": {\n'
            + ",\n".join(lines) + "\n}}\n")


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--check", action="store_true", help="compare instead of writing")
    args = parser.parse_args(argv)
    text = render(build())
    if args.check:
        if RECORD.read_text(encoding="utf-8") != text:
            print(f"{RECORD.relative_to(ROOT)} differs from the pin; rerun without --check")
            return 1
        print(f"{RECORD.relative_to(ROOT)} matches the pin")
        return 0
    RECORD.write_text(text, encoding="utf-8")
    print(f"wrote {RECORD.relative_to(ROOT)}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
