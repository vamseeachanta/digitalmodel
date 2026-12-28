"""Generate one MCP binding from a reviewed YAML mapping in the test environment.

Use the target table's fields except parameters (read from the live signature).
Add reviewed: true only after review. Run only trusted, local calculations.

For a port, include tool_file and args (list) and/or kwargs (mapping).
Omit tool_file for a candidate. Each file adds one new binding. Existing
rows and helpers must match on replay. No case can update a pinned value.
An optional call disambiguates functions with the same final name.
Writing requires hard links. If recovery leaves a .conflict file, compare it
with the named contract before retrying. Avoid editing during generation.
For a candidate, include inputs, issue, standard, units, limits and output.
Supply selectors as a single path like result.damage_rate or a list like
['result["steps"][0]["list_deg"]', 'result["gm"]']. Use reduce instead
for compound results. Both reduce and optional prepare name existing helper
functions in the candidate test, e.g. _dirlik_damage and _dirlik_inputs.

Example (the checked-in binding already matches, so this verifies a repeat):
  python scripts/reusable/mcp_bindings.py generate examples/mcp_bindings/port-contract.yaml --dry
"""

from __future__ import annotations

import argparse
import ast
import contextlib
import difflib
import inspect
import keyword
import math
import os
import re
import runpy
import shutil
import sys
import tempfile
import textwrap
from pathlib import Path

import numpy as np
import yaml

ROOT = Path(__file__).resolve().parents[2]
CONTRACTS = ROOT / "tests" / "contracts"
LOCK_NAME = ".mcp_bindings.lock"
# YAML 1.1 also reads 10:25 as 625 (base 60), 017 as 15, 0x1A, 0b1, 1_000,
# and yes/no/on/off as booleans. Accept only plain decimal numbers and true/false.
PLAIN_INT = re.compile(r"[-+]?(0|[1-9][0-9]*)")
PLAIN_FLOAT = re.compile(
    r"[-+]?([0-9]+\.[0-9]*|\.[0-9]+)([eE][-+]?[0-9]+)?|[-+]?\.(inf|Inf|INF)|\.(nan|NaN|NAN)"
)
PLAIN_BOOL = {"true", "True", "TRUE", "false", "False", "FALSE"}


class ReviewedLoader(yaml.SafeLoader):
    """Reject ambiguous scalars, mappings and aliases before constructing a case."""

    def plain_scalar(self, node, pattern):
        text = self.construct_scalar(node)
        if not (
            text in pattern if isinstance(pattern, set) else pattern.fullmatch(text)
        ):
            raise ValueError(
                f"ambiguous YAML scalar {text!r} near line {node.start_mark.line + 1};"
                " write a plain decimal number, true/false, or quote it as text"
            )

    def construct_plain_int(self, node):
        self.plain_scalar(node, PLAIN_INT)
        return self.construct_yaml_int(node)

    def construct_plain_float(self, node):
        self.plain_scalar(node, PLAIN_FLOAT)
        return self.construct_yaml_float(node)

    def construct_plain_bool(self, node):
        self.plain_scalar(node, PLAIN_BOOL)
        return self.construct_yaml_bool(node)

    def compose_node(self, parent, index):
        if self.check_event(yaml.AliasEvent):
            raise ValueError("YAML aliases are not supported")
        return super().compose_node(parent, index)

    def construct_mapping(self, node, deep=False):
        mapping = super().construct_mapping(node, deep)
        if len(mapping) != len(node.value):
            raise ValueError(f"duplicate YAML key near line {node.start_mark.line + 1}")
        return mapping

    def construct_object(self, node, deep=False):
        value = super().construct_object(node, deep)
        if not isinstance(value, (dict, list, str, int, float, type(None))):
            raise ValueError(f"unsupported YAML value {value!r}")
        if isinstance(value, float) and not math.isfinite(value):
            raise ValueError("non-finite number")
        return value


ReviewedLoader.add_constructor(
    "tag:yaml.org,2002:int", ReviewedLoader.construct_plain_int
)
ReviewedLoader.add_constructor(
    "tag:yaml.org,2002:float", ReviewedLoader.construct_plain_float
)
ReviewedLoader.add_constructor(
    "tag:yaml.org,2002:bool", ReviewedLoader.construct_plain_bool
)


def require_text(value, field):
    if not isinstance(value, str) or not value.strip():
        raise ValueError(f"{field} needs non-empty text")


def identifier(name):
    return (
        isinstance(name, str)
        and name.isascii()
        and name.isidentifier()
        and not (keyword.iskeyword(name) or name.startswith("__"))
    )


def read_case(path):
    row = yaml.load(path.read_text(encoding="utf-8"), Loader=ReviewedLoader)
    if not isinstance(row, dict) or row.pop("reviewed", None) is not True:
        raise ValueError("expected one reviewed YAML mapping with reviewed: true")
    port = "tool_file" in row
    common = {"path", "tool", "output", "expected", "source"}
    required = common | (
        {"tool_file"} if port else {"issue", "standard", "units", "limits", "inputs"}
    )
    optional = (
        {"args", "kwargs", "call"}
        if port
        else {"known_limits", "selectors", "prepare", "reduce"}
    )
    if missing := required - row.keys():
        raise ValueError(f"missing fields {sorted(missing)}")
    if extra := sorted(row.keys() - required - optional, key=str):
        raise ValueError(f"unknown fields {extra}")
    for key in ("path", "tool", "source"):
        require_text(row[key], key)
    parts = row["path"].split(".")
    if parts[0] != "digitalmodel" or len(parts) < 3 or not all(map(identifier, parts)):
        raise ValueError("path must name a digitalmodel function")
    name = row.get("call", parts[-1])
    if not identifier(name) or (port and name.startswith("_")):
        raise ValueError("invalid call identifier (use an explicit public call name)")

    outputs = row["output"]
    expected = row["expected"]
    if isinstance(outputs, list) and not port:
        if (
            not outputs
            or not isinstance(expected, list)
            or len(outputs) != len(expected)
        ):
            raise ValueError(
                "output and expected lists must have the same nonzero length"
            )
        for label in outputs:
            require_text(label, "output")
    else:
        require_text(outputs, "output")
    values = (
        expected.values()
        if isinstance(expected, dict)
        else (expected if isinstance(expected, list) else [expected])
    )
    from digitalmodel.common import validate

    if not values:
        raise ValueError("expected needs numeric reference values")
    for value in values:
        # Booleans stay allowed only as candidate pass/fail outputs, as main's table pins.
        if not (isinstance(value, bool) and not port):
            try:
                validate.finite("expected", value)
            except (TypeError, ValueError) as exc:
                raise ValueError(
                    f"expected needs numeric reference values: {exc}"
                ) from exc
    if port:
        if type(expected) not in (int, float):
            raise ValueError("expected must be a number for a port")
        if not re.fullmatch(r"mcp-server/tools/[\w-]+\.js", row["tool_file"]):
            raise ValueError("invalid website tool_file")
    else:
        require_text(row["standard"], "standard")
        if "known_limits" in row:
            require_text(row["known_limits"], "known_limits")
        if type(row["issue"]) is not int or row["issue"] <= 0:
            raise ValueError("issue must be a positive integer")
        for key in ("inputs", "units", "limits"):
            if not isinstance(row[key], dict) or not row[key]:
                raise ValueError(f"{key} must be a non-empty mapping")
        for key in [*row["inputs"], "output"]:
            require_text(row["units"].get(key), f"units.{key}")
        if "refused" not in row["limits"]:
            raise ValueError("missing limits.refused")
        for key, value in row["limits"].items():
            require_text(value, f"limits.{key}")
    return ("ported" if port else "candidate"), name, row


def selector(path):
    """Allow only literal indexing and public attribute reads rooted at result."""
    require_text(path, "selector")
    expr = ast.parse(path, mode="eval").body
    node = expr
    while isinstance(node, (ast.Attribute, ast.Subscript)):
        if isinstance(node, ast.Attribute):
            if node.attr.startswith("_"):
                raise ValueError("private attribute in selector")
        elif not isinstance(node.slice, ast.Constant) or type(node.slice.value) not in (
            str,
            int,
        ):
            raise ValueError("selector indices must be literal keys or integers")
        node = node.value
    if not isinstance(node, ast.Name) or node.id != "result":
        raise ValueError("selector must be a path from result")
    return ast.unparse(expr)


def candidate_bindings(row, helpers):
    bindings = {"PREPARE": "dict"}
    if ("selectors" in row) == ("reduce" in row):
        raise ValueError("provide exactly one of selectors or reduce")
    for field in ("prepare", "reduce"):
        if field in row:
            adapter = row.pop(field)
            if (
                not identifier(adapter)
                or not adapter.startswith("_")
                or adapter not in helpers
            ):
                raise ValueError(f"unknown {field} adapter {adapter!r}")
            bindings[field.upper()] = adapter
    if "selectors" in row:
        paths = row.pop("selectors")
        if isinstance(paths, list):
            if not isinstance(row["output"], list) or len(paths) != len(row["output"]):
                raise ValueError("selectors must match the output list")
            expression = "[" + ", ".join(map(selector, paths)) + "]"
        else:
            expression = selector(paths)
        bindings["REDUCE"] = "lambda result: " + expression
    return bindings


def result_value(got, expected):
    """Refuse a reduced value unless it is one finite real number, or a bool for a bool."""
    if isinstance(expected, bool):
        if type(got) not in (bool, np.bool_):
            raise ValueError(f"result {got!r} is not a pass/fail value")
        return
    from digitalmodel.common import validate

    try:
        validate.finite("result", got)
    except (TypeError, ValueError) as exc:
        raise ValueError(f"result is not one finite number: {exc}") from exc


def result_shape(got, expected):
    """Require one reduced value for each reference value before the tolerance check.

    pytest.approx accepts every element of an empty array, so an empty or missing
    result would otherwise pass against any reference (second reader, round 3).
    Accepted: a scalar for a scalar reference, a list, tuple or 1-D array of equal
    length for a list, and a mapping with the same number of keys for a mapping.
    Each value must be a finite real scalar (validate.finite), or a bool where the
    reference is a bool. NaN, None, complex, datetime, timedelta, masked and
    nested or empty values are refused.
    """
    if isinstance(expected, dict):
        if not isinstance(got, dict) or len(got) != len(expected):
            raise ValueError(f"result {got!r} does not match the {len(expected)} keys")
        pairs = [(got.get(float(key)), value) for key, value in expected.items()]
    elif isinstance(expected, list):
        if isinstance(got, np.ndarray) and got.ndim == 1:
            got = list(got)
        if type(got) not in (list, tuple) or len(got) != len(expected):
            raise ValueError(f"result {got!r} does not hold {len(expected)} values")
        pairs = zip(got, expected)
    else:
        pairs = [(got, expected)]
    for value, reference in pairs:
        result_value(value, reference)


def update_python(source, row, name, signature, existing):
    """Splice only at module-level bindings. Leave authored code byte-for-byte intact."""
    body = ast.parse(source).body
    helpers = {node.name: node for node in body if isinstance(node, ast.FunctionDef)}
    lines = source.splitlines(keepends=True)
    insertions = {}
    if "tool_file" in row:
        if "args" not in row and "kwargs" not in row:
            raise ValueError("supply reviewed args or kwargs")
        args, kwargs = row.pop("args", []), row.pop("kwargs", {})
        if (
            not isinstance(args, list)
            or not isinstance(kwargs, dict)
            or not all(map(identifier, kwargs))
        ):
            raise ValueError(
                "args must be a list and kwargs a mapping of parameter names"
            )
        signature.bind(*args, **kwargs)
        arguments = [repr(arg) for arg in args] + [
            f"{k}={v!r}" for k, v in kwargs.items()
        ]
        helper = f"def _{name}(fn):\n    return fn({', '.join(arguments)})\n\n\n"
        bindings = {"CALLS": helper}
        if existing:
            current = helpers.get("_" + name)
            if not current or ast.dump(current) != ast.dump(ast.parse(helper).body[0]):
                raise ValueError(f"conflicting reference call {name}")
    else:
        bindings = candidate_bindings(row, helpers)

    for registry, value in bindings.items():
        matches = [
            n
            for n in body
            if isinstance(n, ast.Assign)
            and any(isinstance(t, ast.Name) and t.id == registry for t in n.targets)
        ]
        if len(matches) != 1:
            raise ValueError(f"expected one top-level {registry} assignment")
        assignment = matches[0]
        if registry == "CALLS":
            insertions[assignment.lineno - 1] = value
            continue
        mapping = assignment.value
        if not isinstance(mapping, ast.Dict) or mapping.lineno == mapping.end_lineno:
            raise ValueError(f"expected multiline {registry} dictionary")
        keys = [ast.literal_eval(k) for k in mapping.keys]
        if len(keys) != len(set(keys)) or (name in keys) != existing:
            raise ValueError(f"duplicate or missing {registry} registration for {name}")
        if existing and ast.unparse(mapping.values[keys.index(name)]) != value:
            raise ValueError(f"conflicting {registry} registration for {name}")
        insertions[mapping.lineno] = f'    "{name}": {value},\n'
    if not existing:
        for index in sorted(insertions, reverse=True):
            lines.insert(index, insertions[index])
    return "".join(lines)


@contextlib.contextmanager
def contract_lock():
    """Hold one exclusive lock from reading the contracts until they are replaced."""
    with open(CONTRACTS / LOCK_NAME, "a+b") as handle:
        if os.name == "nt":
            import msvcrt

            handle.seek(0)
            msvcrt.locking(handle.fileno(), msvcrt.LK_LOCK, 1)
            try:
                yield
            finally:
                handle.seek(0)
                msvcrt.locking(handle.fileno(), msvcrt.LK_UNLCK, 1)
        else:
            import fcntl

            fcntl.flock(handle.fileno(), fcntl.LOCK_EX)
            try:
                yield
            finally:
                fcntl.flock(handle.fileno(), fcntl.LOCK_UN)


def generate(path, dry):
    if not __debug__:
        raise ValueError("contract assertions require Python without -O")
    kind, name, row = read_case(path)
    with contract_lock():
        generate_locked(kind, name, row, dry)


def generate_locked(kind, name, row, dry):
    table = CONTRACTS / f"mcp_{kind}_functions.yaml"
    test = table.with_name(f"test_{table.stem}.py")
    if table.is_symlink() or test.is_symlink():
        raise ValueError("refusing symbolic link targets")
    original = {p: p.read_bytes().decode("utf-8") for p in (table, test)}
    entries = yaml.load(original[table], Loader=ReviewedLoader)["functions"]
    ids = [e.get("call", e["path"].split(".")[-1]) for e in entries]
    if len(ids) != len(set(ids)):
        raise ValueError("duplicate call identifiers in table")
    existing = name in ids
    if existing and entries[ids.index(name)]["path"] != row["path"]:
        raise ValueError(f"duplicate call identifier {name}")
    contract = runpy.run_path(str(test))
    if kind == "ported" and not existing and "_" + name in contract:
        raise ValueError(f"duplicate helper for {name}")
    fn = contract["resolve"](row["path"])
    if not (
        inspect.isfunction(fn) or inspect.ismethod(fn)
    ) or not fn.__module__.startswith("digitalmodel."):
        raise ValueError("expected a digitalmodel function or method")
    signature = inspect.signature(fn)
    row["parameters"] = list(signature.parameters)
    python = update_python(original[test], row, name, signature, existing)
    data = original[table]
    if existing:
        if yaml.safe_dump(entries[ids.index(name)]) != yaml.safe_dump(row):
            raise ValueError(f"duplicate call {name} with changed contract data")
    else:
        fragment = yaml.safe_dump([row], sort_keys=False, allow_unicode=True, width=100)
        data += "\n" + textwrap.indent(fragment, "  ")
    proposed = {table: data, test: python}

    # Exercise the actual generated registrations and the repository's own tolerance.
    with tempfile.TemporaryDirectory() as directory:
        for target, content in proposed.items():
            (Path(directory) / target.name).write_bytes(content.encode("utf-8"))
        check = runpy.run_path(str(Path(directory) / test.name))
        if check["ENTRIES"] != (entries if existing else [*entries, row]):
            raise ValueError("table did not round-trip")
        if kind == "ported":
            check["test_table_and_calls_cover_the_same_functions"]()
            check["test_reference_value_is_unchanged"](row)
        else:
            check["test_table_is_not_empty_and_unique"]()
            check["test_entry_has_every_field"](row)
            function = row["path"].rsplit(".", 1)[-1]
            inputs = check["PREPARE"].get(function, dict)(row["inputs"])
            result_shape(check["REDUCE"][function](fn(**inputs)), row["expected"])
            try:
                check["test_worked_case"](row)
            except AssertionError as exc:
                raise ValueError(f"{name} failed the reviewed worked case") from exc
    if existing:
        print(f"{name} verified, already present")
    elif dry:
        for target in proposed:
            sys.stdout.writelines(
                difflib.unified_diff(
                    original[target].splitlines(True),
                    proposed[target].splitlines(True),
                    fromfile=target.name,
                    tofile=target.name,
                )
            )
    else:
        write_pair(original, proposed)
        print(f"Added {name} to {table.name} and {test.name}")


def move_aside(target: Path) -> Path:
    """Move one contract path to a unique sibling outside draft cleanup."""
    fd, name = tempfile.mkstemp(
        dir=target.parent, prefix=target.name + ".", suffix=".conflict"
    )
    os.close(fd)
    saved = Path(name)
    try:
        os.replace(target, saved)
    except OSError:
        saved.unlink()
        raise
    return saved


def write_pair(original: dict[Path, str], proposed: dict[Path, str]) -> None:
    """Install UTF-8 text for the same two regular contract files under contract_lock.

    Only drafts are temporary. Originals stay at recovery paths until both
    originals and both installations have been checked. Independent editors
    can still write after a file's last check.
    """
    if len(original) != 2 or original.keys() != proposed.keys():
        raise ValueError("expected the same two contract paths")
    before = {p: text.encode("utf-8") for p, text in original.items()}
    after = {p: text.encode("utf-8") for p, text in proposed.items()}
    with tempfile.TemporaryDirectory(dir=CONTRACTS) as directory:
        stage = Path(directory)
        drafts = {}
        for target, content in after.items():
            if (
                target.parent != CONTRACTS
                or target.is_symlink()
                or not target.is_file()
            ):
                raise ValueError(f"expected a regular contract file: {target}")
            drafts[target] = stage / target.name
            drafts[target].write_bytes(content)
            shutil.copymode(target, drafts[target])
        # Probe the same filesystem before moving either original.
        os.link(next(iter(drafts.values())), stage / ".probe")
        moved = {}
        try:
            for target, draft in drafts.items():
                moved[target] = move_aside(target)
                if moved[target].read_bytes() != before[target]:
                    raise ValueError(f"{target.name} changed during generation")
                try:
                    os.link(draft, target)
                except FileExistsError as exc:
                    raise ValueError(
                        f"{target.name} changed during generation"
                    ) from exc
            for target, backup in moved.items():
                if backup.read_bytes() != before[target]:
                    raise ValueError(f"{target.name} changed during generation")
            for target, content in after.items():
                # A write in place also changes the hard-linked draft.
                if target.read_bytes() != content:
                    raise ValueError(f"{target.name} changed during generation")
        except BaseException as exc:
            kept = restore(moved, drafts, after)
            if kept:
                raise ValueError(f"{exc}; kept other versions as {kept}") from exc
            raise
        for backup in moved.values():
            backup.unlink()


def restore(
    moved: dict[Path, Path], drafts: dict[Path, Path], proposed: dict[Path, bytes]
) -> list[str]:
    """Restore moved contracts using their draft paths and intended UTF-8 bytes."""
    kept = []
    for target, backup in reversed(moved.items()):
        try:
            if target.exists() and target.samefile(drafts[target]):
                # Capture before comparing. A save racing this move is now
                # either in the captured file or protected by the link below.
                captured = move_aside(target)
                if (
                    captured.samefile(drafts[target])
                    and captured.read_bytes() == proposed[target]
                ):
                    captured.unlink()
                else:
                    kept.append(str(captured))
            os.link(backup, target)
            backup.unlink()
        except OSError as error:
            kept.append(f"{backup} ({error})")
    return kept


def main():
    parser = argparse.ArgumentParser(
        description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter
    )
    commands = parser.add_subparsers(required=True)
    command = commands.add_parser("generate", help="verify and add a port or candidate")
    command.add_argument(
        "input", type=Path, help="port-contract.yaml or mcp_candidate.yaml"
    )
    command.add_argument(
        "--dry",
        action="store_true",
        help="verify and show the diff without editing contracts",
    )
    args = parser.parse_args()
    try:
        generate(args.input, args.dry)
    except Exception as exc:
        parser.error(
            f"{args.input}: {type(exc).__name__}: {exc or 'contract check failed'}"
        )


if __name__ == "__main__":
    sys.dont_write_bytecode = True
    sys.path.insert(0, str(ROOT / "src"))
    main()
