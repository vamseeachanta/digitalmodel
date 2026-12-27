#!/usr/bin/env python3
"""Replay the same numeric golden or example cases at two local commits.

Run from the repository root, with trusted commits, trusted records and offline, deterministic
calculations only. Each run uses a disposable copy of src and pyproject.toml.
No checkout, fetch, or result file. Subprocesses do not sandbox the code.

Example:
  python scripts/reusable/numbers_diff.py HEAD^ HEAD benchmarks/pipeline/cases.yaml --case dnv-system-pressure-test

Supply YAML or JSON with a nonempty cases list. Each record needs id, function
(digitalmodel.module:public_name) and inputs (keyword arguments, {} if none).
The pipeline benchmark's {value, unit}, {new, fields}, enum and method with
method_inputs are supported. Use kwargs instead of inputs for raw mappings, and args for positional values.
Use output for a dotted field/index or outputs for a label-to-path mapping
(empty path for a scalar). Give safe_direction as higher or lower for a
single result, or a mapping by output label. Omit it for unknown direction.
Expected values and benchmark tolerances never enter the calculation.
YAML numbers must be plain decimals (1.5, 12, 1.0e6) and booleans true or false;
1:30, 012, 0x1A, 1_000 and yes are refused rather than read as 90, 10, 26,
1000 and true. Quote a value to pass it as text.

Percent = 100 * (new - old) / abs(old). Exit 0 within 1% inclusive, 1 above
1% or on a change from zero (undefined percent), 2 on invalid or failed runs.
"""

from __future__ import annotations

import argparse
import contextlib
from decimal import Decimal
from enum import Enum
from fractions import Fraction
import importlib
import json
import math
from numbers import Integral, Real
import os
from pathlib import Path
import re
import subprocess
import sys
import tempfile
import zipfile

import yaml


def unique_mapping(pairs):
    result = dict(pairs)
    if len(result) != len(pairs):
        raise ValueError("duplicate JSON key")
    return result


class CaseLoader(yaml.SafeLoader):
    """Refuse duplicate keys instead of silently replacing an input."""

    def construct_mapping(self, node, deep=False):
        result = super().construct_mapping(node, deep)
        if len(result) != len(node.value):
            raise ValueError(f"duplicate key at line {node.start_mark.line + 1}")
        return result

    # YAML 1.1 reads 1:30 as 90, 012 as 10, 0x1A, 1_000 and yes/on as numbers or
    # booleans. Accept only decimal numbers (optionally with an exponent) and
    # true/false; quote anything else to pass it as text.
    def strict(pattern, construct):
        def build(self, node):
            if not re.fullmatch(pattern, node.value):
                raise ValueError(
                    f"ambiguous YAML value {node.value!r} at line {node.start_mark.line + 1};"
                    " write a plain decimal number or quote it"
                )
            return construct(self, node)

        return build

    construct_yaml_int = strict(r"[-+]?(?:0|[1-9][0-9]*)", yaml.SafeLoader.construct_yaml_int)
    construct_yaml_float = strict(
        r"[-+]?(?:(?:0|[1-9][0-9]*)(?:\.[0-9]*)?|\.[0-9]+)(?:[eE][-+]?[0-9]+)?"
        r"|[-+]?\.(?:inf|Inf|INF)|\.(?:nan|NaN|NAN)",
        yaml.SafeLoader.construct_yaml_float,
    )
    construct_yaml_bool = strict(r"true|false", yaml.SafeLoader.construct_yaml_bool)
    del strict


# YAML 1.1 leaves 1e5 and 1.0e5 as text; read them as floats, as JSON and YAML 1.2 do.
CaseLoader.add_implicit_resolver(
    "tag:yaml.org,2002:float",
    re.compile(r"[-+]?(?:[0-9][0-9_:]*(?:\.[0-9_]*)?|\.[0-9_]+)[eE][-+]?[0-9]+$"),
    list("-+.0123456789"),
)
for _tag in ("int", "float", "bool"):
    CaseLoader.add_constructor(
        f"tag:yaml.org,2002:{_tag}", getattr(CaseLoader, f"construct_yaml_{_tag}")
    )


def public_path(path, *, index=False):
    return isinstance(path, str) and all(
        (part.isidentifier() and not part.startswith("_")) or (index and part.isdecimal())
        for part in path.split(".")
    )


def check_target(target):
    if not isinstance(target, str) or not re.fullmatch(
        r"digitalmodel(?:\.[a-zA-Z]\w*)+:[a-zA-Z]\w*", target
    ):
        raise ValueError(f"expected digitalmodel.module:public_name, got {target!r}")


def normalize(record):
    """Generalize benchmarks/pipeline/run.py's call format to named results."""
    extra = record.keys() - {
        "id",
        "function",
        "inputs",
        "args",
        "kwargs",
        "call",
        "method",
        "method_inputs",
        "output",
        "outputs",
        "safe_direction",
        "expected",
        "tolerance",
        "source",
        "units",
        "hand_calc",
        "hand_calculation",
        "known_gap",
    }
    if extra:
        raise ValueError(f"unsupported fields {sorted(extra)}")
    target = record.get("function")
    check_target(target)
    if record.get("call", target) != target:
        raise ValueError("call and function disagree")
    if ("inputs" in record) == ("kwargs" in record):
        raise ValueError("supply either inputs or kwargs")
    inputs = record.get("inputs", record.get("kwargs"))
    args = record.get("args", [])
    if not isinstance(inputs, dict) or not isinstance(args, list):
        raise ValueError("inputs must be a mapping and args a list")
    method = record.get("method")
    if "method" in record or "method_inputs" in record:
        if (
            not public_path(method)
            or "." in method
            or not isinstance(record.get("method_inputs", {}), dict)
        ):
            raise ValueError("invalid method or method_inputs")

    output = record.get("output", "")
    if not isinstance(output, str):
        raise ValueError("output must be a path")
    outputs = record.get("outputs", {output or "return": output})
    if "outputs" in record and "output" in record:
        raise ValueError("choose output or outputs")
    if not isinstance(outputs, dict) or not outputs:
        raise ValueError("outputs must name at least one result")
    for label, path in outputs.items():
        if not isinstance(label, str) or not label or not label.isprintable():
            raise ValueError("invalid output label")
        if path != "" and not public_path(path, index=True):
            raise ValueError(f"invalid output path {path!r}")

    safe = record.get("safe_direction", {})
    if isinstance(safe, str) and len(outputs) == 1:
        safe = {next(iter(outputs)): safe}
    if (
        not isinstance(safe, dict)
        or safe.keys() - outputs.keys()
        or any(v not in ("higher", "lower") for v in safe.values())
    ):
        raise ValueError("safe_direction must specify higher or lower per output")
    return dict(
        id=record["id"],
        function=target,
        inputs=inputs,
        raw="kwargs" in record,
        args=args,
        method=method,
        method_inputs=record.get("method_inputs", {}),
        outputs=outputs,
        safe=safe,
    )


def load_cases(path, selected):
    text = path.read_text(encoding="utf-8")
    if path.suffix.lower() == ".json":
        data = json.loads(text, object_pairs_hook=unique_mapping)
    else:
        data = yaml.load(text, Loader=CaseLoader)
    if not isinstance(data, dict) or not isinstance(data.get("cases"), list) or not data["cases"]:
        raise ValueError("expected a nonempty cases list")
    seen = set()
    cases = []
    for record in data["cases"]:
        name = record.get("id") if isinstance(record, dict) else None
        if not isinstance(name, str) or not name.strip() or not name.isprintable():
            raise ValueError("every case needs a printable id")
        if name in seen:
            raise ValueError(f"duplicate case {name}")
        seen.add(name)
        if not selected or name in selected:
            try:
                case = normalize(record)
                if json.loads(json.dumps(case, allow_nan=False)) != case:
                    raise ValueError("input mappings require string keys")
            except (TypeError, ValueError) as exc:
                raise ValueError(f"{name}: {exc}") from exc
            cases.append(case)
    if missing := set(selected) - seen:
        raise ValueError(f"missing cases {sorted(missing)}")
    return cases


def resolve(target):
    check_target(target)
    module, _, name = target.partition(":")
    obj = getattr(importlib.import_module(module), name)
    if not getattr(obj, "__module__", "").startswith("digitalmodel."):
        raise ValueError(f"{target} is not defined by digitalmodel")
    return obj


def value(spec):
    if isinstance(spec, list):
        return [value(item) for item in spec]
    if not isinstance(spec, dict):
        return spec
    if spec.keys() in ({"value"}, {"value", "unit"}):
        return value(spec["value"])
    if spec.keys() == {"new", "fields"}:
        cls = resolve(spec["new"])
        if not isinstance(cls, type):
            raise ValueError("new requires a class")
        return cls(**{k: value(v) for k, v in spec["fields"].items()})
    if spec.keys() == {"enum"}:
        target, _, member = spec["enum"].rpartition(".")
        cls = resolve(target)
        if not isinstance(cls, type) or not issubclass(cls, Enum):
            raise ValueError("enum requires an enum class")
        return cls[member]
    return {k: value(v) for k, v in spec.items()}


def extract(result, path):
    for part in path.split(".") if path else ():
        if isinstance(result, dict):
            result = result[part]
        elif part.isdecimal():
            result = result[int(part)]
        else:
            result = getattr(result, part)
    if isinstance(result, bool) or not isinstance(result, Real):
        raise ValueError(f"{path or 'return'} must be a real number")
    if isinstance(result, Integral):
        return int(result)
    if not math.isfinite(result):
        raise ValueError(f"{path or 'return'} must be finite")
    number = float(result)
    if number != result:
        raise ValueError(f"{path or 'return'} cannot be represented without loss")
    return number


def evaluate(case):
    fn = resolve(case["function"])
    kwargs = case["inputs"]
    if not case["raw"]:
        kwargs = {k: value(v) for k, v in kwargs.items()}
    result = fn(*case["args"], **kwargs)
    if case["method"]:
        method = getattr(result, case["method"])
        if not getattr(method, "__module__", "").startswith("digitalmodel."):
            raise ValueError("method must be defined by digitalmodel")
        result = method(**{k: value(v) for k, v in case["method_inputs"].items()})
    return {name: extract(result, path) for name, path in case["outputs"].items()}


def offline(event, args):
    if event in {"socket.connect", "socket.getaddrinfo", "socket.sendto"}:
        raise OSError("network access is disabled during replay")


def worker():
    sys.addaudithook(offline)
    sys.path.insert(0, str(Path.cwd() / "src"))
    results = []
    with contextlib.redirect_stdout(sys.stderr):
        for case in json.load(sys.stdin):
            try:
                results.append(evaluate(case))
            except Exception as exc:
                sys.exit(f"{case['id']} ({case['function']}): {type(exc).__name__}: {exc}")
    print(json.dumps(results, allow_nan=False))


def git(*args, stdout=subprocess.PIPE):
    result = subprocess.run(
        ["git", *args],
        stdout=stdout,
        stderr=subprocess.PIPE,
        text=True,
        env=dict(os.environ, GIT_NO_LAZY_FETCH="1", GIT_ALLOW_PROTOCOL=""),
    )
    if result.returncode:
        raise ValueError(f"git {args[-1]!r}: {result.stderr.strip()}")
    return result.stdout


def replay(commit, cases):
    with tempfile.TemporaryDirectory() as folder:
        with tempfile.TemporaryFile() as archive:
            git("archive", "--format=zip", "-0", commit, "src", "pyproject.toml", stdout=archive)
            with zipfile.ZipFile(archive) as source:
                source.extractall(folder)
        if not (Path(folder) / "src/digitalmodel/__init__.py").is_file():
            raise ValueError(f"{commit}: missing src/digitalmodel package")
        # -S skips editable-install hooks that could import the working copy.
        # uv can put dependencies in several layers of site-packages.
        deps = [p for p in sys.path if Path(p).name in {"site-packages", "dist-packages"}]
        env = dict(
            os.environ,
            PYTHONPATH=os.pathsep.join(deps),
            PYTHONHASHSEED="0",
            OPENBLAS_NUM_THREADS="1",
            OMP_NUM_THREADS="1",
            MKL_NUM_THREADS="1",
        )
        result = subprocess.run(
            [sys.executable, "-B", "-P", "-S", Path(__file__).resolve(), "--worker"],
            input=json.dumps(cases),
            text=True,
            capture_output=True,
            cwd=folder,
            env=env,
            timeout=45,
        )
        if result.returncode:
            raise ValueError(f"{commit}: {result.stderr.strip() or 'calculation failed'}")
        return json.loads(result.stdout)


def change(old, new):
    if old == 0:
        return "undefined", True
    # Compare the displayed values exactly, even for large integers or near 1%.
    a, b = Fraction(str(old)), Fraction(str(new))
    percent = 100 * (b - a) / abs(a)
    number = Decimal(percent.numerator) / percent.denominator
    rounded = Decimal(f"{number:.10g}").normalize()
    if abs(rounded) == 1 and abs(percent) != 1:
        rounded = number
    display = f"{rounded:+f}" if -6 <= rounded.adjusted() <= 12 else f"{rounded:+e}"
    return f"{display}%", abs(percent) > 1


def report(cases, before, after):
    rows = []
    over = 0
    total = 0
    for case, left, right in zip(cases, before, after, strict=True):
        total += len(case["outputs"])
        for label in case["outputs"]:
            old, new = left[label], right[label]
            if old == new:
                continue
            percent, outside = change(old, new)
            over += outside
            direction = case["safe"].get(label)
            side = "unknown"
            if direction:
                side = "safe" if (new > old) == (direction == "higher") else "unsafe"
            function = case["function"]
            inputs = case["inputs"]
            if case["args"]:
                inputs = {"args": case["args"], "kwargs": inputs}
            if case["method"]:
                function += "." + case["method"]
                inputs = {"inputs": inputs, "method_inputs": case["method_inputs"]}
            text = json.dumps(inputs, sort_keys=True, separators=(",", ":"))
            rows.append(
                [
                    case["id"],
                    label,
                    str(old),
                    str(new),
                    percent,
                    side,
                    "over" if outside else "within",
                    function,
                    text,
                ]
            )
    header = ["case", "output", "old", "new", "percent", "side", "1%", "function", "input"]
    widths = [max(map(len, column)) for column in zip(header, *rows)]
    for row in [header, *rows]:
        print(" | ".join(item.ljust(width) for item, width in zip(row, widths)).rstrip())
    print(f"{len(rows)} changed of {total} results, {over} outside 1%")
    return int(over > 0)


def main():
    parser = argparse.ArgumentParser(
        description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter
    )
    parser.add_argument("old")
    parser.add_argument("new")
    parser.add_argument("cases", type=Path)
    parser.add_argument("--case", action="append", default=[], help="select an id (repeatable)")
    parser.add_argument(
        "--dry", action="store_true", help="validate records and refs without executing code"
    )
    args = parser.parse_args()
    try:
        cases = load_cases(args.cases, args.case)
        old, new = [
            git("rev-parse", "--verify", "--end-of-options", f"{ref}^{{commit}}").strip()
            for ref in (args.old, args.new)
        ]
        if args.dry:
            print(old, new, *(c["id"] for c in cases), sep="\n")
            return 0
        return report(cases, replay(old, cases), replay(new, cases))
    except (
        OSError,
        ValueError,
        TypeError,
        yaml.YAMLError,
        subprocess.TimeoutExpired,
        zipfile.BadZipFile,
    ) as exc:
        parser.error(str(exc))


if __name__ == "__main__":
    if sys.argv[1:] == ["--worker"]:
        worker()
    else:
        sys.exit(main())
