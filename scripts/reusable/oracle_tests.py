#!/usr/bin/env python3
"""Generate negative controls for existing report assertions from reviewed YAML.

Each row under mutations names an id, calculation and assertion (module:function),
a path of mapping keys and zero-based list indices, and exactly one scalar
replace, add or multiply. Use a negative addend for subtraction.

Generation checks local definitions without importing or running them. Review
the named functions as code before running pytest. Calculations take no
arguments or a scratch directory. Assertions take the result and raise
AssertionError on disagreement. Only pytest can check a live result path,
the baseline, and whether the assertion detects the change.
"""

from __future__ import annotations

import argparse
import ast
from copy import copy, deepcopy
import keyword
import math
import operator
from pathlib import Path
import re

from ruamel.yaml import YAML, YAMLError

ROOT = Path(__file__).resolve().parents[2]
COMMAND = "generate_report_oracle_mutations"
EXAMPLE = f"""python scripts/reusable/oracle_tests.py {COMMAND} examples/oracle_tests/oracle_mutations.yml --output test_oracle_mutations.py
python -m pytest test_oracle_mutations.py"""
FIELDS = {"id", "calculation", "assertion", "path"}
ARITHMETIC = {"add": operator.add, "multiply": operator.mul}
OPERATIONS = {"replace", *ARITHMETIC}


def is_number(value):
    return type(value) is int or (type(value) is float and math.isfinite(value))


def mutated_copy(result, path, operation, operand):
    """Change exactly one existing scalar in a copy of a JSON-like result."""
    changed = deepcopy(result)
    parent = changed
    for index, key in enumerate(path):
        if isinstance(parent, dict) and isinstance(key, str) and key in parent:
            old = parent[key]
        elif isinstance(parent, list) and type(key) is int and 0 <= key < len(parent):
            old = parent[key]
        else:
            raise ValueError(f"missing result path at {path[: index + 1]!r}")
        if index < len(path) - 1:
            # deepcopy preserves aliases. Detach each container along this path
            # so a second reference cannot give the assertion false credit.
            parent[key] = copy(old)
            parent = parent[key]

    if operation == "replace":
        if type(old) is float and not math.isfinite(old):
            raise ValueError(f"non-finite result at {path!r}")
        new = operand
        if not (is_number(old) and is_number(new)) and type(old) is not type(new):
            raise ValueError(f"replacement changes the type at {path!r}")
    else:
        if not is_number(old):
            raise ValueError(f"expected a finite number at {path!r}")
        new = ARITHMETIC[operation](old, operand)
        if not is_number(new):
            raise ValueError(f"non-finite mutation at {path!r}")
    if new == old:
        raise ValueError(f"mutation leaves {path!r} unchanged")
    parent[key] = new
    return changed


def resolve_function(ref, *, assertion=False):
    """Resolve only local, top-level functions, without executing input."""
    if not isinstance(ref, str) or ref.count(":") != 1:
        raise ValueError(f"expected module:function, got {ref!r}")
    module, name = ref.split(":")
    parts = module.split(".")
    if any(
        not s.isascii() or not s.isidentifier() or keyword.iskeyword(s)
        for s in [*parts, name]
    ):
        raise ValueError(f"invalid function reference {ref!r}")
    base = ROOT / "src" if parts[0] == "digitalmodel" else ROOT
    source = base.joinpath(*parts).with_suffix(".py")
    if (
        parts[0] not in {"scripts", "tests", "digitalmodel"}
        or source.resolve() != source
    ):
        raise ValueError(f"expected a repository module in {ref!r}")
    tree = ast.parse(source.read_text(encoding="utf-8"), filename=str(source))
    for node in tree.body:
        if isinstance(node, ast.FunctionDef) and node.name == name:
            args = node.args
            positional = args.posonlyargs + args.args
            required = len(positional) - len(args.defaults)
            scratch = not assertion and required == 1 and positional[0].arg == "scratch"
            count = int(assertion or scratch)
            if required <= count <= len(positional) and None not in args.kw_defaults:
                return f"from {module} import {name}", scratch
            raise ValueError(f"incompatible function signature for {ref}")
    raise ValueError(f"no top-level function {ref}")


def render_case(row):
    if not isinstance(row, dict) or not FIELDS <= row.keys():
        raise ValueError("each mutation requires id, calculation, assertion and path")
    extra = row.keys() - FIELDS
    if len(extra) != 1 or not extra <= OPERATIONS:
        raise ValueError(
            "expected exactly one of replace, add or multiply and no extra fields"
        )
    operation = extra.pop()
    operand = row[operation]
    if not is_number(operand) and not (
        operation == "replace" and type(operand) in (str, bool)
    ):
        raise ValueError(
            f"invalid {operation} operand, use a finite number or replace a verdict"
        )
    if (operation == "add" and operand == 0) or (
        operation == "multiply" and operand == 1
    ):
        raise ValueError(f"{operation} would leave the result unchanged")
    label = row["id"]
    if not isinstance(label, str) or not re.fullmatch(r"[a-zA-Z0-9_]+", label):
        raise ValueError("id must contain only letters, digits or underscores")
    path = row["path"]
    if (
        not isinstance(path, list)
        or not path
        or not all(
            (isinstance(key, str) and key) or (type(key) is int and key >= 0)
            for key in path
        )
    ):
        raise ValueError(
            "path must be a non-empty list of keys or non-negative indices"
        )
    if row["calculation"] == row["assertion"]:
        raise ValueError("the assertion must be independent of the calculation")
    calculation, scratch = resolve_function(row["calculation"])
    assertion, _ = resolve_function(row["assertion"], assertion=True)
    arg = "tmp_path" if scratch else ""
    return f"""

def test_oracle_{label}({arg}):
    {calculation} as replay
    {assertion} as check

    result = replay({arg})
    check(deepcopy(result))
    wrong = mutated_copy(result, {path!a}, {operation!r}, {operand!a})
    with pytest.raises(AssertionError):
        check(wrong)
"""


def generate(source):
    if not source.is_file():
        raise ValueError(f"missing or invalid input file {source}")
    document = YAML(typ="safe").load(source.read_text(encoding="utf-8"))
    if not isinstance(document, dict) or document.keys() != {"mutations"}:
        raise ValueError("expected a single mutations field")
    rows = document["mutations"]
    if not isinstance(rows, list) or not rows:
        raise ValueError("mutations must be a non-empty list")
    cases = {}
    for index, row in enumerate(rows, 1):
        try:
            case = render_case(row)
            if row["id"] in cases:
                raise ValueError(f"duplicate id {row['id']!r}")
            cases[row["id"]] = case
        except ValueError as exc:
            raise ValueError(f"mutation {index}: {exc}") from exc
    return '''"""Generated by oracle_tests from reviewed mutations."""

from copy import deepcopy

import pytest

from scripts.reusable.oracle_tests import mutated_copy
''' + "".join(cases.values())


def write_tests(output, content, dry):
    if not re.fullmatch(r"test_\w+\.py", output.name) or output.is_symlink():
        raise ValueError("output must be a regular test_*.py file")
    if not output.parent.is_dir():
        raise ValueError(f"missing output directory {output.parent}")
    if output.exists():
        if not output.is_file() or output.read_bytes() != content.encode("utf-8"):
            raise ValueError(f"refusing to overwrite {output}")
        print(f"Unchanged {output}")
    elif dry:
        print(content, end="")
    else:
        with output.open("x", encoding="utf-8", newline="\n") as stream:
            stream.write(content)
        print(f"Wrote {output}")


def main(argv=None):
    parser = argparse.ArgumentParser(
        description=__doc__,
        epilog=EXAMPLE,
        formatter_class=argparse.RawDescriptionHelpFormatter,
    )
    command = parser.add_subparsers(required=True).add_parser(
        COMMAND,
        help="generate pytest negative controls",
        epilog=EXAMPLE,
        formatter_class=argparse.RawDescriptionHelpFormatter,
    )
    command.add_argument("input", type=Path, help="reviewed oracle_mutations.yml")
    command.add_argument(
        "--output", type=Path, required=True, help="new test_*.py file"
    )
    command.add_argument("--dry", action="store_true", help="preview without writing")
    args = parser.parse_args(argv)
    try:
        write_tests(args.output, generate(args.input), args.dry)
    except (OSError, ValueError, SyntaxError, YAMLError) as exc:
        parser.error(str(exc))


if __name__ == "__main__":
    main()
