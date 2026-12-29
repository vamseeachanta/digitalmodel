"""Generate pytest refusal cases or a review-only patch from a reviewed YAML file.

Run from the repository root. See examples/refusal_tests/ for the three schemas.
Only ordinary module-level functions in the checkout are targeted. Generation
never imports them. As with handwritten tests, review targets before execution.
"""

from __future__ import annotations

import argparse
import ast
import builtins
import difflib
import keyword
import math
import re
from dataclasses import dataclass
from pathlib import Path
from pprint import pformat

import yaml


def require(condition, message):
    if not condition:
        raise ValueError(message)


class Manifest(yaml.SafeLoader):
    def compose_node(self, parent, index):
        require(not self.check_event(yaml.AliasEvent), "YAML aliases are unsupported")
        return super().compose_node(parent, index)

    # YAML 1.1 reads unquoted 12:30 as 750 and 12:30:00 as 45000. Clock times and
    # typos are not bounds or arguments, so refuse base-60 before any value exists.
    def construct_yaml_int(self, node):
        """Read a signed decimal, binary or hexadecimal YAML integer scalar."""
        self.refuse_base_60(node)
        # PyYAML applies YAML 1.1 octal conversion even after a YAML 1.2 directive.
        # Check the spelling while the distinction between 010 and 8 still exists.
        token = self.construct_scalar(node)
        require(
            re.fullmatch(r"[-+]?(?:0|[1-9][0-9_]*|0b[01_]+|0x[0-9a-fA-F_]+)", token),
            f"invalid or leading-zero integer {token!r} at line {node.start_mark.line + 1}. "
            "Quote text or write a decimal integer without leading zeros.",
        )
        return super().construct_yaml_int(node)

    def construct_yaml_float(self, node):
        self.refuse_base_60(node)
        return super().construct_yaml_float(node)

    @staticmethod
    def refuse_base_60(node):
        require(
            ":" not in node.value,
            f"implicit base-60 number {node.value!r} at line {node.start_mark.line + 1}; "
            "quote it for text or write the decimal value",
        )

    def construct_mapping(self, node, deep=False):
        result = super().construct_mapping(node, deep)
        require(len(result) == len(node.value), f"duplicate key at {node.start_mark}")
        return result


Manifest.add_constructor("tag:yaml.org,2002:int", Manifest.construct_yaml_int)
Manifest.add_constructor("tag:yaml.org,2002:float", Manifest.construct_yaml_float)


def mapping(value, required="", optional=None):
    require(isinstance(value, dict) and value, "expected a nonempty mapping")
    missing = sorted(set(required.split()) - value.keys())
    require(not missing, f"missing keys {missing}")
    if optional is not None:
        unknown = sorted(value.keys() - set((required + " " + optional).split()))
        require(not unknown, f"unknown keys {unknown}")
    return value


def sequence(value):
    require(isinstance(value, list) and value, "expected a nonempty list")
    return value


def string(value):
    require(
        isinstance(value, str) and value.strip(),
        f"expected nonblank text, got {value!r}",
    )
    return value


def check_data(value):
    if isinstance(value, dict):
        for key, item in value.items():
            string(key)
            check_data(item)
    elif isinstance(value, list):
        for item in value:
            check_data(item)
    elif type(value) is float:
        require(math.isfinite(value), "use nonfinite for NaN and infinity")
    else:
        require(
            value is None or type(value) in (str, int, bool),
            f"unsupported YAML value {value!r}",
        )


def identifier(name):
    require(
        string(name).isascii() and name.isidentifier() and not keyword.iskeyword(name),
        f"invalid Python name {name!r}",
    )
    return name


@dataclass
class Target:
    module: str
    path: Path
    source: str
    function: ast.FunctionDef
    exceptions: set[str]

    @classmethod
    def find(cls, qualified):
        *parts, name = [identifier(s) for s in string(qualified).split(".")]
        require(parts, "expected module.function")
        paths = []
        for base in (Path("src"), Path(".")):
            stem = base.joinpath(*parts)
            for path in (stem.with_suffix(".py"), stem / "__init__.py"):
                if path.is_file():
                    require(
                        path.resolve() == Path.cwd() / path, f"linked source {path}"
                    )
                    paths.append(path)
        require(len(paths) == 1, f"missing or ambiguous module for {qualified}")
        source = paths[0].read_bytes().decode("utf-8")
        tree = ast.parse(source)
        found = [
            n for n in tree.body if isinstance(n, ast.FunctionDef) and n.name == name
        ]
        require(len(found) == 1, f"missing or ambiguous function {qualified}")
        fn = found[0]
        require(not fn.decorator_list, f"decorated function {qualified}")
        # Inspect module bindings, including conditional definitions. Local names
        # inside another function or class do not rebind the module attribute.
        pending = list(tree.body)
        while pending:
            node = pending.pop()
            if node is fn:
                continue
            if isinstance(node, (ast.FunctionDef, ast.AsyncFunctionDef, ast.ClassDef)):
                require(node.name != name, f"ambiguous function {qualified}")
                continue
            pending.extend(ast.iter_child_nodes(node))
            if isinstance(node, (ast.ExceptHandler, ast.MatchAs, ast.MatchStar)):
                require(node.name != name, f"rebound function {qualified}")
            if isinstance(node, ast.Name) and isinstance(
                node.ctx, (ast.Store, ast.Del)
            ):
                require(node.id != name, f"rebound function {qualified}")
            if isinstance(node, ast.alias):
                bound = node.asname or node.name.split(".")[0]
                require(bound not in ("*", name), f"ambiguous import for {qualified}")
        exceptions = {
            node.name
            for node in tree.body
            if isinstance(node, ast.ClassDef) and node.name.endswith("Error")
        }
        return cls(".".join(parts), paths[0], source, fn, exceptions)

    def call(self, module):
        expression = f"{module}.{self.function.name}(**kwargs)"
        # Execute generator bodies inside the assertion, including late failures.
        pending = list(self.function.body)
        while pending:
            node = pending.pop()
            if isinstance(node, (ast.Yield, ast.YieldFrom)):
                return f"list({expression})"
            if not isinstance(
                node, (ast.FunctionDef, ast.AsyncFunctionDef, ast.Lambda, ast.ClassDef)
            ):
                pending.extend(ast.iter_child_nodes(node))
        return expression

    def bind(self, kwargs):
        args = self.function.args
        positional = args.posonlyargs + args.args
        required = len(positional) - len(args.defaults)
        names = {a.arg for a in args.args + args.kwonlyargs}
        needed = {a.arg for a in positional[:required]}
        needed.update(
            a.arg for a, d in zip(args.kwonlyargs, args.kw_defaults) if d is None
        )
        require(
            not (needed - kwargs.keys()),
            f"missing arguments {sorted(needed - kwargs.keys())}",
        )
        require(not args.posonlyargs, "use a keyword-callable fixture")
        unknown = kwargs.keys() - names
        require(args.kwarg or not unknown, f"unknown arguments {sorted(unknown)}")


def expectation(row, module, exceptions):
    name = identifier(row["raises"])
    exc = getattr(builtins, name, None)
    if exc is None:
        require(name in exceptions, f"unknown exception {name}")
        name = f"{module}.{name}"
    else:
        require(
            isinstance(exc, type)
            and issubclass(exc, Exception)
            and exc is not Exception,
            f"expected a specific exception, got {name}",
        )
    match = None
    if "match" in row:
        match = string(row["match"])
        re.compile(match)
    return name, match


def field(kwargs, path):
    """Resolve and check each subscript before emitting it outside pytest.raises."""
    value, target = kwargs, "kwargs"
    for key in string(path).split("."):
        if isinstance(value, list):
            require(
                re.fullmatch(r"0|[1-9][0-9]*", key) and int(key) < len(value),
                f"bad index in {path}",
            )
            key = int(key)
        else:
            require(isinstance(value, dict) and key in value, f"unknown field {path}")
        value = value[key]
        target += f"[{key!r}]"
    return target, value


def rejections(case, module, prefix, subject):
    mapping(case, "callable kwargs fields", "")
    kwargs = mapping(case["kwargs"])
    seen = set()
    tests = []
    for group in sequence(case["fields"]):
        mapping(group, "paths nonfinite booleans", "accepts nonnumeric extra")
        matrix = [
            ("nonfinite", ["float('nan')", "float('inf')", "-float('inf')"]),
            ("booleans", ["True", "False"]),
        ]
        types = ["int", "float"]
        if "accepts" in group or "nonnumeric" in group:
            mapping(group, "accepts nonnumeric")
            types = sequence(group["accepts"])
            require(
                all(t in ("int", "float") for t in types),
                "accepts supports int and float",
            )
            matrix.append(("nonnumeric", ["None", "1+0j", "'1'"]))
        params = []
        for key, values in matrix:
            row = mapping(group[key], "raises", "match")
            exc, match = expectation(row, module, subject.exceptions)
            params.extend(f"    ({v}, {exc}, {match!r})," for v in values)
        if "extra" in group:
            for row in sequence(group["extra"]):
                mapping(row, "values raises", "match")
                exc, match = expectation(row, module, subject.exceptions)
                params.extend(
                    f"    ({v!r}, {exc}, {match!r})," for v in sequence(row["values"])
                )
        rows = "\n".join(params)
        for path in sequence(group["paths"]):
            target, value = field(kwargs, path)
            require(path not in seen, f"duplicate field {path}")
            seen.add(path)
            require(type(value).__name__ in types, f"{path} must be one of {types}")
            tests.append(f"""@pytest.mark.parametrize("bad, error, match", [
{rows}
])
def test_{prefix}_field_{len(seen)}(bad, error, match):
    kwargs = _kwargs_{prefix}()
    {target} = bad
    with pytest.raises(error, match=match):
        {subject.call(module)}
""")
    return tests


def collisions(case, module, prefix, subject):
    mapping(case, "callable kwargs scenarios", "directory")
    kwargs = mapping(case["kwargs"])
    writer = "directory" in case
    directory = identifier(case["directory"]) if writer else None
    require(directory not in kwargs, "writer directory must come from tmp_path")
    tests = []
    for i, row in enumerate(sequence(case["scenarios"]), 1):
        mapping(row, "name axes policy")
        axes = mapping(row["axes"])
        for name, values in axes.items():
            require(
                name in kwargs and isinstance(kwargs[name], list),
                f"missing list axis {name}",
            )
            sequence(values)
        require(
            any(len(v) >= 2 for v in axes.values()),
            "expected a batch on a varying axis",
        )
        call = subject.call(module)
        body = f"""def test_{prefix}_{i}_{identifier(row["name"])}({"tmp_path" if writer else ""}):
    kwargs = _kwargs_{prefix}()
    kwargs.update({literal(axes, 18)})
"""
        if row["policy"] == "reject":
            mapping(row, "name axes policy raises", "match")
            exc, match = expectation(row, module, subject.exceptions)
            if writer:
                body += f"    kwargs[{directory!r}] = tmp_path / 'out'\n"
            body += f"    with pytest.raises({exc}, match={match!r}):\n        {call}\n"
            if writer:
                body += "    assert not list(tmp_path.iterdir())\n"
        else:
            require(
                row["policy"] == "unique" and not writer,
                "expected reject or non-writer unique",
            )
            mapping(row, "name axes policy count id_key", "")
            count = row["count"]
            require(
                type(count) is int and count >= 2, "unique needs an explicit count >= 2"
            )
            body += f"""    ids = [item[{string(row["id_key"])!r}] for item in {call}]
    assert all(isinstance(key, str) and key.strip() for key in ids)
    assert len(ids) == len(set(ids)) == {count}
"""
        tests.append(body)
    return tests


def guard_lines(case, target):
    mapping(case, "callable parameters", "")
    fn = target.function
    args = fn.args
    names = {a.arg for a in args.posonlyargs + args.args + args.kwonlyargs}
    require(
        "_refusal_validate" not in ast.get_source_segment(target.source, fn),
        "guard import already present or shadowed",
    )
    lines = ["from digitalmodel.common import validate as _refusal_validate"]
    for name, spec in mapping(case["parameters"]).items():
        require(identifier(name) in names, f"unknown parameter {name}")
        mapping(spec, "rule label")
        label = string(spec["label"])
        rule = spec["rule"]
        options = ""
        if rule == "in_range":
            mapping(spec, "rule label low high", "low_inclusive high_inclusive")
            low, high = spec["low"], spec["high"]
            require(
                all(type(v) in (int, float) and math.isfinite(v) for v in (low, high)),
                "expected finite numeric bounds",
            )
            require(low <= high, "reversed bounds")
            options = f", {low!r}, {high!r}"
            for flag in ("low_inclusive", "high_inclusive"):
                if flag in spec:
                    require(type(spec[flag]) is bool, f"expected boolean {flag}")
                    require(low < high or spec[flag], "empty interval")
                    options += f", {flag}={spec[flag]}"
        else:
            require(
                rule in ("finite", "positive", "non_negative"), f"unknown rule {rule}"
            )
            mapping(spec, "rule label", "")
        lines.append(f"{name} = _refusal_validate.{rule}({label!r}, {name}{options})")

    first = fn.body[0]
    if ast.get_docstring(fn, clean=False) is not None:
        require(len(fn.body) > 1, "missing calculation after docstring")
        first = fn.body[1]
        require(first.lineno > fn.body[0].end_lineno, "inline docstring")
    start = first.lineno
    if (
        isinstance(first, (ast.FunctionDef, ast.AsyncFunctionDef, ast.ClassDef))
        and first.decorator_list
    ):
        start = first.decorator_list[0].lineno
    indent = target.source.split("\n")[start - 1][: first.col_offset]
    require(start > fn.lineno and indent.isspace(), "inline function body")
    ending = "\r\n" if "\r\n" in target.source else "\n"
    return start - 1, [indent + line + ending for line in lines]


def patches(entries):
    files = {}
    for case, target in entries:
        _, edits = files.setdefault(target.path, (target.source, []))
        edits.append(guard_lines(case, target))
    result = []
    for path, (source, edits) in files.items():
        require(source.endswith("\n"), f"missing final newline in {path}")
        original = [line + "\n" for line in source.split("\n")[:-1]]
        changed = original.copy()
        for index, lines in sorted(edits, reverse=True):
            changed[index:index] = lines
        compile("".join(changed), str(path), "exec")
        result.extend(
            difflib.unified_diff(
                original, changed, f"a/{path.as_posix()}", f"b/{path.as_posix()}"
            )
        )
    return "".join(result)


def literal(data, indent=11):
    return pformat(data, sort_dicts=False, width=72).replace("\n", "\n" + " " * indent)


def generate(mode, manifest):
    require(manifest.is_file(), f"missing input file {manifest}")
    data = yaml.load(manifest.read_text(encoding="utf-8"), Loader=Manifest)
    check_data(data)
    mapping(data, "cases", "")
    entries = []
    seen = set()
    for case in sequence(data["cases"]):
        mapping(case, "callable")
        name = string(case["callable"])
        target = Target.find(name)
        location = (target.path, target.function.lineno)
        require(location not in seen, f"duplicate target {name}")
        seen.add(location)
        entries.append((case, target))
    if mode == "guards":
        return patches(entries)

    imports = ["import pytest"]
    tests = []
    for i, (case, target) in enumerate(entries, 1):
        module = f"_subject_{i}"
        imports.append(f"import {target.module} as {module}")
        prefix = f"{target.function.name}_{i}"
        render = rejections if mode == "rejections" else collisions
        try:
            generated = render(case, module, prefix, target)
        except ValueError as exc:
            raise ValueError(f"{case['callable']}: {exc}") from exc
        kwargs = case["kwargs"].copy()
        fixture = ""
        if "directory" in case:
            kwargs[case["directory"]] = None
            fixture = "tmp_path"
        target.bind(kwargs)
        # A broken fixture must fail even when the expected error is TypeError.
        tests.append(f"def _kwargs_{prefix}():\n    return {literal(case['kwargs'])}\n")
        baseline = f"    kwargs = _kwargs_{prefix}()\n"
        if fixture:
            baseline += f"    kwargs[{case['directory']!r}] = tmp_path / 'out'\n"
        tests.append(
            f"def test_{prefix}_baseline({fixture}):\n{baseline}"
            f"    {target.call(module)}\n"
        )
        tests.extend(generated)
    text = "# Generated by refusal_tests from reviewed inputs.\n" + "\n".join(imports)
    text += "\n\n\n" + "\n\n".join(tests)
    compile(text, "<generated tests>", "exec")
    return text


def write(output, text, dry):
    if output is not None:
        require(
            not any(p.is_symlink() for p in (output, *output.parents)),
            "refusing output symlink",
        )
        require(output.parent.is_dir(), "missing output directory")
        if output.exists():
            require(
                output.is_file() and output.read_bytes() == text.encode("utf-8"),
                f"refusing to overwrite {output}",
            )
            if not dry:
                return
    if dry or output is None:
        print(text, end="")
    else:
        with output.open("x", encoding="utf-8", newline="\n") as stream:
            stream.write(text)


def main(argv=None):
    parser = argparse.ArgumentParser(
        description=__doc__,
        epilog="Example: python scripts/reusable/refusal_tests.py rejections "
        "examples/refusal_tests/scalar_cases.yaml --dry",
    )
    commands = parser.add_subparsers(dest="mode", required=True)
    for name, help_text in [
        ("rejections", "generate scalar and nested solver input tests"),
        ("guards", "emit a unified diff for common.validate entry checks"),
        ("collisions", "generate case-ID and writer regression tests"),
    ]:
        command = commands.add_parser(name, help=help_text)
        command.add_argument("manifest", type=Path, help="reviewed YAML cases")
        command.add_argument(
            "-o", "--output", type=Path, help="new output file (default stdout)"
        )
        command.add_argument(
            "--dry", action="store_true", help="preview without writing files"
        )
    args = parser.parse_args(argv)
    try:
        write(args.output, generate(args.mode, args.manifest), args.dry)
    except (
        OSError,
        ValueError,
        KeyError,
        OverflowError,
        RecursionError,
        SyntaxError,
        re.error,
        yaml.YAMLError,
    ) as exc:
        parser.error(f"{args.manifest}: {exc}")


if __name__ == "__main__":
    main()
