#!/usr/bin/env python3
"""Generate pytest checks from an independent report oracle.

Use a trusted scripts/reports/build_*.py with calculate() or calculate(scratch)
and a committed JSON file. Both paths are relative to the repository root.
Each check supplies a path (string keys and zero-based integer indices), a
scalar expected value and either replace (including explicit null) or multiply.
Numbers require abs or rel. Omitted tolerance components are zero. The bound
is max(abs, rel * |expected|). Quote numeric keys and YAML-like strings.

Generation checks paths without running the builder. Run the generated file
with python -m pytest from the repository root in the project environment.
"""

import argparse
import ast
import json
import math
from pathlib import Path
from pprint import pformat
import re

import yaml

ROOT = Path(__file__).resolve().parents[2]
EXAMPLE = (
    "python scripts/reusable/generate_report_oracle_tests.py "
    "examples/report_oracles/hp_modu/oracle.yaml --output tests/reporting/test_hp_modu_oracle.py"
)


class OracleLoader(yaml.SafeLoader):
    """Refuse ambiguous YAML before a duplicate can replace a reference."""

    def construct_mapping(self, node, deep=False):
        result = {}
        for key_node, value_node in node.value:
            key = self.construct_object(key_node)
            if not isinstance(key, str) or key in result:
                raise ValueError(f"invalid or duplicate key {key!r}")
            if value_node.tag == "tag:yaml.org,2002:null" and not value_node.value:
                raise ValueError(f"missing {key} value (write null explicitly)")
            result[key] = self.construct_object(value_node, deep=deep)
        return result


def repo_file(name, pattern):
    if not isinstance(name, str) or not re.fullmatch(pattern, name):
        raise ValueError(f"expected repository path matching {pattern}, got {name!r}")
    path = ROOT / name
    if (
        Path(name).is_absolute()
        or ".." in path.parts
        or path.resolve() != path
        or not path.is_file()
    ):
        raise ValueError(f"missing or unsafe repository file: {name}")
    return path


def builder_file(name):
    return repo_file(name, r"scripts/reports/build_[\w]+\.py")


def unique_object(pairs):
    data = dict(pairs)
    if len(data) != len(pairs):
        raise ValueError("duplicate key in results JSON")
    return data


def finite_float(token):
    value = float(token)
    if not math.isfinite(value):
        raise ValueError(f"non-finite number in results JSON: {token}")
    return value


def committed(name):
    path = repo_file(name, r"[\w./-]+\.json")
    return json.loads(
        path.read_text(encoding="utf-8"),
        object_pairs_hook=unique_object,
        parse_constant=finite_float,
        parse_float=finite_float,
    )


def number(value):
    return type(value) in (int, float) and math.isfinite(value)


def matches(actual, check):
    expected = check["expected"]
    if not number(expected):
        return type(actual) is type(expected) and actual == expected
    bound = max(check.get("abs", 0), check.get("rel", 0) * abs(expected))
    if not number(bound):
        raise ValueError(f"non-finite tolerance bound at {check['path']}")
    return number(actual) and abs(actual - expected) <= bound


def wrong_value(actual, check):
    if "replace" in check:
        return check["replace"]
    value = actual * check["multiply"]
    if not number(value):
        raise ValueError(f"non-finite product at {check['path']}")
    return value


def locate(data, path):
    """Return the container and key so a negative control changes only this leaf."""
    for key in path:
        parent = data
        if isinstance(parent, dict) and isinstance(key, str) and key in parent:
            data = parent[key]
        elif isinstance(parent, list) and type(key) is int and 0 <= key < len(parent):
            data = parent[key]
        else:
            raise ValueError(f"invalid result path {path!r} at {key!r}")
    return parent, key


def validate_check(check, data):
    if not isinstance(check, dict) or not {"path", "expected"} <= check.keys():
        raise ValueError("each check needs path and expected")
    if len(check.keys() & {"replace", "multiply"}) != 1:
        raise ValueError("supply exactly one of replace or multiply")
    extra = check.keys() - {"path", "expected", "abs", "rel", "replace", "multiply"}
    if extra:
        raise ValueError(f"unknown fields {sorted(extra)}")
    path = check["path"]
    if not isinstance(path, list) or not path:
        raise ValueError("path must be a nonempty list of keys and indices")
    locate(data, path)
    for field in ("expected", "replace"):
        value = check.get(field)
        if (
            value is not None
            and not isinstance(value, (str, bool))
            and not number(value)
        ):
            raise ValueError(f"{field} at {path} must be a finite JSON scalar")
    expected = check["expected"]
    tolerances = check.keys() & {"abs", "rel"}
    if number(expected) != bool(tolerances):
        raise ValueError(
            f"provide abs or rel exactly for numeric expectations at {path}"
        )
    for field in sorted(tolerances):
        if not number(check[field]) or check[field] < 0:
            raise ValueError(f"{field} at {path} must be finite and nonnegative")
    if "multiply" in check and not (number(expected) and number(check["multiply"])):
        raise ValueError(f"multiply at {path} requires finite numbers")
    if matches(wrong_value(expected, check), check):
        raise ValueError(f"negative control at {path} is within tolerance")


def replay_call(builder):
    """Inspect the two report interfaces without importing any calculation code."""
    tree = ast.parse(builder.read_text(encoding="utf-8"), filename=builder.name)
    functions = [
        f for f in tree.body if isinstance(f, ast.FunctionDef) and f.name == "calculate"
    ]
    if len(functions) == 1:
        args = functions[0].args
        if not (args.vararg or args.kwarg or args.kwonlyargs):
            names = [arg.arg for arg in args.posonlyargs + args.args]
            if not names:
                return "calculate()"
            if names == ["scratch"]:
                return 'calculate(tmp_path_factory.mktemp("scratch"))'
    raise ValueError(f"{builder.name} needs calculate() or calculate(scratch)")


def generate(oracle):
    if not oracle.is_file() or oracle.is_symlink():
        raise ValueError(f"missing oracle or unsafe file: {oracle}")
    spec = yaml.load(oracle.read_text(encoding="utf-8"), Loader=OracleLoader)
    if not isinstance(spec, dict) or set(spec) != {"builder", "results", "checks"}:
        raise ValueError("oracle needs exactly builder, results and checks")
    call = replay_call(builder_file(spec["builder"]))
    data = committed(spec["results"])
    checks = spec["checks"]
    if not isinstance(checks, list) or not checks:
        raise ValueError("checks must be a nonempty list")
    for check in checks:
        validate_check(check, data)
    return f'''"""Generated by generate_report_oracle_tests.py from independent reference values."""

from copy import deepcopy
import runpy

import pytest

from scripts.reusable import generate_report_oracle_tests as oracle

BUILDER = {spec["builder"]!r}
RESULTS = {spec["results"]!r}
CHECKS = {pformat(checks, sort_dicts=False)}


@pytest.fixture(scope="module")
def committed():
    return oracle.committed(RESULTS)


@pytest.fixture(scope="module")
def replay(tmp_path_factory):
    calculate = runpy.run_path(str(oracle.builder_file(BUILDER)))["calculate"]
    return {call}


def assert_oracle(data, check):
    parent, key = oracle.locate(data, check["path"])
    assert oracle.matches(parent[key], check), (check, parent[key])


@pytest.mark.parametrize("check", CHECKS)
def test_committed(committed, check):
    assert_oracle(committed, check)


@pytest.mark.parametrize("check", CHECKS)
def test_replay(replay, check):
    assert_oracle(replay, check)


@pytest.mark.parametrize("check", CHECKS)
def test_negative_control(replay, check):
    data = deepcopy(replay)
    assert_oracle(data, check)
    parent, key = oracle.locate(data, check["path"])
    parent[key] = oracle.wrong_value(parent[key], check)
    with pytest.raises(AssertionError):
        assert_oracle(data, check)
'''


def main():
    parser = argparse.ArgumentParser(
        description=__doc__,
        formatter_class=argparse.RawDescriptionHelpFormatter,
        epilog=f"Example:\n  {EXAMPLE}",
    )
    parser.add_argument(
        "oracle", type=Path, help="independently established oracle.yaml"
    )
    parser.add_argument("--output", required=True, type=Path, help="new test_*.py file")
    parser.add_argument(
        "--dry", action="store_true", help="print pytest source without writing"
    )
    args = parser.parse_args()
    target = args.output
    try:
        if not re.fullmatch(r"test_\w+\.py", target.name) or target.is_symlink():
            raise ValueError("output must be a regular test_*.py file")
        if (
            not target.parent.is_dir()
            or target.parent.resolve() != target.parent.absolute()
        ):
            raise ValueError(f"missing or unsafe output directory: {target.parent}")
        source = generate(args.oracle)
        if target.exists() and (
            not target.is_file() or target.read_bytes() != source.encode()
        ):
            raise ValueError(f"refusing to overwrite {target}")
        if args.dry:
            print(source, end="")
        elif not target.exists():
            with target.open("x", encoding="utf-8", newline="\n") as stream:
                stream.write(source)
    except (
        OSError,
        ValueError,
        SyntaxError,
        OverflowError,
        RecursionError,
        yaml.YAMLError,
    ) as exc:
        parser.error(str(exc))


if __name__ == "__main__":
    main()
