"""Shadow report: tests pytest-testmon selects that the fast gate does not (#8761).

Reads the fast-gate selection (``fast_gate.py select --out``) and the output of
``pytest --testmon-forceselect --collect-only --verbosity=-1`` and writes the set
difference. The report is advisory. It never edits the selection, so testmon
cannot remove a test from the gate (docs/ci/testmon-cross-check.md).

A testmon node counts as covered when the gate selected its file or the exact
node (``workflow_nodes``). Exit 0 with a report, 2 on a malformed input.

    python scripts/ci/testmon_shadow.py --selection reports/fast-gate/selection.json \\
        --testmon collected.txt --out reports/testmon-shadow/shadow.json
"""

from __future__ import annotations

import argparse
import json
import re
import sys
from pathlib import Path


def collected_nodes(text: str) -> list[str]:
    """Node IDs from quiet collection output; summary and blank lines are skipped."""
    if re.search(r"^.+[.]py: +[0-9]+ *$", text, re.MULTILINE):
        raise ValueError("expected node IDs, got file counts. Use --collect-only --verbosity=-1")
    return [line.strip() for line in text.splitlines()
            if "::" in line and not line[:1].isspace() and " " not in line.split("::", 1)[0]]


def _paths(selection: object, key: str, required: bool) -> list[str]:
    if not isinstance(selection, dict):
        raise ValueError("selection must be a JSON object")
    if key not in selection and not required:
        return []
    value = selection.get(key)
    if not isinstance(value, list) or not all(isinstance(item, str) and item for item in value):
        raise ValueError(f"selection field '{key}' must be a list of test paths")
    return value


def shadow_diff(selection: object, nodes: list[str]) -> dict:
    """Tests testmon selects whose file and node the gate left out."""
    files = set(_paths(selection, "selected", required=True))
    exact = set(_paths(selection, "workflow_nodes", required=False))
    extra = sorted({node for node in nodes if node.split("::", 1)[0] not in files and node not in exact})
    return {"testmon_selected": len(set(nodes)), "gate_files": len(files), "testmon_only": extra,
            "testmon_only_files": sorted({node.split("::", 1)[0] for node in extra})}


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--selection", type=Path, required=True)
    parser.add_argument("--testmon", type=Path, required=True, help="pytest --collect-only --verbosity=-1 output")
    parser.add_argument("--out", type=Path, required=True)
    args = parser.parse_args(argv)
    try:
        selection = json.loads(args.selection.read_text(encoding="utf-8"))
        report = shadow_diff(selection, collected_nodes(args.testmon.read_text(encoding="utf-8")))
        args.out.parent.mkdir(parents=True, exist_ok=True)
        if args.out.exists() and (args.out.samefile(args.selection) or args.out.samefile(args.testmon)):
            raise ValueError("output must be separate from both inputs")
        args.out.write_text(json.dumps(report, indent=2, sort_keys=True) + "\n", encoding="utf-8")
    except (OSError, ValueError) as exc:
        print(f"testmon shadow: {exc}", file=sys.stderr)
        return 2
    print(f"testmon selected {report['testmon_selected']} tests; "
          f"{len(report['testmon_only'])} in {len(report['testmon_only_files'])} files are outside the gate")
    return 0


if __name__ == "__main__":
    sys.exit(main())
