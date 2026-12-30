#!/usr/bin/env python3
"""Generate standalone pytest cases for numeric input contracts.

Use trusted, side-effect-free functions defined in src/ or scripts/. Generation
reads their signatures without importing them. Pytest executes the examples.
Paths start at args or kwargs and use .key and [index]. Each field's raises
applies to NaN, both infinities and both booleans unless boolean_raises is set.
List valid boundaries (including null if allowed) in accept. Map exception
names to additional forbidden values in reject. optional tests omission of a
keyword separately from explicit null. No other limits are inferred.
Cases compare values by type and text, so 4 and 4.0 are separate cases.
Use finite decimal numbers, including scientific notation such as 1e-3.
Numbers must fit in a float without overflowing or rounding nonzero to zero.
Quote numeric text in reject to test a string. Unquoted times, leading zeros,
base prefixes such as 0o, underscores in numbers and yes/no/on/off are refused.
"""

import argparse
import ast
import inspect
import keyword
import re
from pathlib import Path
from pprint import pformat
from tempfile import TemporaryDirectory
from textwrap import indent
from typing import Literal

import yaml
from pydantic import BaseModel, ConfigDict, Field, JsonValue

from digitalmodel.common.validate import finite

ROOT = Path(__file__).resolve().parents[2]
EXAMPLE = "python scripts/reusable/generate_numeric_refusal_tests.py examples/numeric_refusal_tests/input_contracts.yml --output test_numeric_refusals.py"
Error = Literal["ValueError", "TypeError", "OverflowError", "ArithmeticError"]


class Schema(BaseModel):
    model_config = ConfigDict(extra="forbid", strict=True, allow_inf_nan=False)


class Rule(Schema):
    raises: Error
    boolean_raises: Error | None = None
    optional: bool = False
    accept: list[int | float | None] = Field(default_factory=list)
    reject: dict[Error, list[JsonValue]] = Field(default_factory=dict)


class Contract(Schema):
    callable: str
    args: list[JsonValue] = Field(default_factory=list)
    kwargs: dict[str, JsonValue] = Field(default_factory=dict)
    fields: dict[str, Rule] = Field(min_length=1)


class Document(Schema):
    contracts: list[Contract] = Field(min_length=1)


class Loader(yaml.SafeLoader):
    """Prevent silent key replacement and mutations shared via YAML aliases."""

    def compose_node(self, parent, index):
        if self.check_event(yaml.AliasEvent):
            raise ValueError("YAML aliases are not supported")
        return super().compose_node(parent, index)

    def construct_mapping(self, node, deep=False):
        mapping = super().construct_mapping(node, deep)
        if len(mapping) != len(node.value):
            raise ValueError(f"duplicate key in mapping at {node.start_mark}")
        return mapping


# YAML 1.1 reads 12:30:00 as 45000, 01350 as 744, 1_0 as 10 and on as True.
# Accept only plain decimal numbers and true/false; refuse the rest by name.
PLAIN = {
    "int": r"[-+]?(?:0|[1-9][0-9]*)",
    "float": r"[-+]?(?:(?:0|[1-9][0-9]*)(?:\.[0-9]*)?|\.[0-9]+)(?:[eE][-+]?[0-9]+)?"
    r"|[-+]?\.(?:inf|Inf|INF)|\.(?:nan|NaN|NAN)",
    "bool": r"true|True|TRUE|false|False|FALSE",
}


def _plain(kind, pattern):
    """Register a decimal integer, finite decimal float or true/false constructor."""
    tag = f"tag:yaml.org,2002:{kind}"
    base = yaml.SafeLoader.yaml_constructors[tag]

    def construct(loader, node):
        if not re.fullmatch(pattern, node.value):
            raise ValueError(
                f"ambiguous {kind} {node.value!r} at {node.start_mark}: "
                "write a plain decimal number, true/false, or quote the text"
            )
        value = base(loader, node)
        if kind != "bool":
            finite(f"YAML {kind} at {node.start_mark}", value)
        if kind == "float" and value == 0:
            mantissa = node.value.lower().partition("e")[0]
            if re.search(r"[1-9]", mantissa):
                raise ValueError(
                    f"float underflow for {node.value!r} at {node.start_mark}"
                )
        return value

    Loader.add_constructor(tag, construct)


for _kind, _pattern in PLAIN.items():
    _plain(_kind, _pattern)


# SafeLoader leaves some plain numbers (including 1e-3 and 0o5) as strings.
# Route numeric candidates through the stricter constructors above. Implicit
# resolution skips quoted text and applies only to this Loader subclass.
Loader.add_implicit_resolver(
    "tag:yaml.org,2002:int",
    re.compile(r"[-+]?(?:[0-9][0-9_]*(?::[0-9_]+)*|0[bBoOxX][0-9a-fA-F_]+)\Z"),
    "+-0123456789",
)
Loader.add_implicit_resolver(
    "tag:yaml.org,2002:float",
    re.compile(
        r"[-+]?(?:[0-9][0-9_]*(?:\.[0-9_]*)?|\.[0-9][0-9_]*)(?:[eE][-+]?[0-9_]*)?\Z"
    ),
    "+-.0123456789",
)


def same(value):
    """Key that keeps 4 and 4.0 (and 0.0 and -0.0) apart, unlike ==."""
    return type(value), repr(value)


def signature(target):
    """Bind plain function arguments without executing module-level code."""
    *parts, name = target.split(".")
    if not parts or any(
        not part.isidentifier() or keyword.iskeyword(part) or part.startswith("_")
        for part in [*parts, name]
    ):
        raise ValueError(f"expected a dotted public callable name, got {target!r}")
    base = ROOT if parts[0] == "scripts" else ROOT / "src"
    module = base.joinpath(*parts)
    source = module / "__init__.py" if module.is_dir() else module.with_suffix(".py")
    if not source.is_file() or not source.resolve().is_relative_to(base.resolve()):
        raise ValueError(f"missing source for {target}")
    tree = ast.parse(source.read_bytes())
    for node in tree.body:
        if isinstance(node, ast.FunctionDef) and node.name == name:
            args = node.args
            break
    else:
        raise ValueError(f"use the defining module of a regular function for {target}")

    param = inspect.Parameter
    positional = [*args.posonlyargs, *args.args]
    required = len(positional) - len(args.defaults)
    params = []
    for i, arg in enumerate(positional):
        kind = (
            param.POSITIONAL_ONLY
            if i < len(args.posonlyargs)
            else param.POSITIONAL_OR_KEYWORD
        )
        params.append(
            param(arg.arg, kind, default=param.empty if i < required else None)
        )
    if args.vararg:
        params.append(param(args.vararg.arg, param.VAR_POSITIONAL))
    for arg, default in zip(args.kwonlyargs, args.kw_defaults):
        params.append(
            param(
                arg.arg,
                param.KEYWORD_ONLY,
                default=param.empty if default is None else None,
            )
        )
    if args.kwarg:
        params.append(param(args.kwarg.arg, param.VAR_KEYWORD))
    return inspect.Signature(params)


def resolve(example, path):
    if not re.fullmatch(r"(?:args|kwargs)(?:\.\w+|\[(?:0|[1-9]\d*)\])+", path):
        raise ValueError(f"invalid field path {path!r}")
    keys = []
    value = example
    for key, index in re.findall(r"(\w+)|\[(\d+)\]", path):
        part = int(index) if index else key
        if not isinstance(value, (list, dict)):
            raise ValueError(f"cannot traverse {path}")
        try:
            value = value[part]
        except (KeyError, IndexError, TypeError) as exc:
            raise ValueError(f"missing field {path}") from exc
        keys.append(part)
    return tuple(keys), value


HEADER = '''"""Generated by generate_numeric_refusal_tests.py. Edit the YAML and regenerate."""

import math

import pytest

OMIT = object()


def _check(target, call, path, value, error):
    if path:
        parent = call
        for key in path[:-1]:
            parent = parent[key]
        if value is OMIT:
            del parent[path[-1]]
        else:
            parent[path[-1]] = value
    if error is None:
        target(*call["args"], **call["kwargs"])
    else:
        with pytest.raises(error):
            target(*call["args"], **call["kwargs"])
'''


def cases(contract, example):
    sig = signature(contract.callable)
    sig.bind(*contract.args, **contract.kwargs)
    yield (), "None", None, "example"
    for path, rule in contract.fields.items():
        keys, original = resolve(example, path)
        if type(original) not in (int, float) and not (
            original is None and None in rule.accept
        ):
            raise ValueError(
                f"{path} needs a finite numeric example or explicitly accepted null"
            )
        for expr in ("math.nan", "math.inf", "-math.inf"):
            yield keys, expr, rule.raises, f"{path}-{expr}"
        for expr in ("True", "False"):
            yield keys, expr, rule.boolean_raises or rule.raises, f"{path}-{expr}"
        if rule.optional:
            if len(keys) != 2 or keys[0] != "kwargs":
                raise ValueError(f"optional requires a keyword argument at {path}")
            sig.bind(
                *contract.args,
                **{k: v for k, v in contract.kwargs.items() if k != keys[1]},
            )
            yield keys, "OMIT", None, f"{path}-omitted"
        seen = {same(original)}
        for value in rule.accept:
            if same(value) not in seen:
                seen.add(same(value))
                yield keys, repr(value), None, f"{path}-accept-{value!r}"
        for error, values in rule.reject.items():
            for value in values:
                if isinstance(value, bool) or same(value) in seen:
                    raise ValueError(
                        f"conflicting or automatic value at {path}: {value!r}"
                    )
                seen.add(same(value))
                yield keys, repr(value), error, f"{path}-reject-{value!r}"


def generate(source):
    doc = Document.model_validate(yaml.load(source, Loader=Loader))
    lines = [HEADER]
    for number, contract in enumerate(doc.contracts, 1):
        example = {"args": contract.args, "kwargs": contract.kwargs}
        module, _, name = contract.callable.rpartition(".")
        lines.append("")
        lines.append('@pytest.mark.parametrize("path,value,error", [')
        for path, expr, error, label in cases(contract, example):
            lines.append(f"    pytest.param({path!r}, {expr}, {error}, id={label!r}),")
        literal = indent(pformat(example, sort_dicts=False), " " * 11).lstrip()
        lines.extend(
            [
                "])",
                f"def test_{name}_{number}(path, value, error):",
                f"    from {module} import {name} as target",
                "",
                # A fresh literal per invocation isolates even functions that mutate inputs.
                f"    call = {literal}",
                "    _check(target, call, path, value, error)\n",
            ]
        )
    result = "\n".join(lines)
    ast.parse(result)
    return result


def main():
    parser = argparse.ArgumentParser(
        description=__doc__,
        epilog=f"Example\n  {EXAMPLE}",
        formatter_class=argparse.RawDescriptionHelpFormatter,
    )
    parser.add_argument("contracts", type=Path, help="input_contracts.yml")
    parser.add_argument(
        "--output", type=Path, required=True, help="test_*.py destination"
    )
    parser.add_argument(
        "--dry", action="store_true", help="print the tests without writing"
    )
    args = parser.parse_args()
    out = args.output
    try:
        if not args.contracts.is_file():
            raise ValueError(f"missing input file {args.contracts}")
        result = generate(args.contracts.read_text(encoding="utf-8"))
        if not out.match("test_*.py") or out.is_symlink() or not out.parent.is_dir():
            raise ValueError(
                f"expected a test_*.py path in an existing directory: {out}"
            )
        if out.exists():
            if not out.is_file() or out.samefile(args.contracts):
                raise ValueError(f"unsafe output {out}")
            previous = out.read_text(encoding="utf-8")
            if not previous.startswith(HEADER.splitlines()[0]):
                raise ValueError(f"refusing to overwrite unrelated file {out}")
            if result == previous and not args.dry:
                return
        if args.dry:
            print(result, end="")
        else:
            with TemporaryDirectory(dir=out.parent) as staging:
                temp = Path(staging) / out.name
                temp.write_text(result, encoding="utf-8", newline="\n")
                temp.replace(out)
    except (
        OSError,
        ValueError,
        TypeError,
        SyntaxError,
        RecursionError,
        yaml.YAMLError,
    ) as exc:
        parser.error(str(exc))


if __name__ == "__main__":
    main()
