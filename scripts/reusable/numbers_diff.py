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
method_inputs are supported. A {value, unit} input is passed in the unit the
function takes: the record's units mapping (input name; new_input.field for a
class field; method.name for a method input), else the bracketed unit on the
parameter's docstring line (p_d: Design pressure [MPa]). Both units must be
registered even when their names match. Replay uses rational Pint factors.
Replay refuses nm in either unit. Write nmi or nautical_mile for a nautical
mile and nanometer for a nanometre.
Replay refuses ton and tons, including prefixed forms, in either unit.
Specify tonne, short_ton or long_ton.
The units bbl, bbls, barrel and barrels all mean petroleum barrels (42 US
gallons each), including in rates such as barrels/day. Petroleum barrel
prefixes are refused. Write the count in bbl or bbl/day explicitly because
mbbl and Mbbl can both mean a thousand barrels in petroleum reports.
Write products as N m, N*m or N·m and powers as m3 or m**3. ASCII periods
and double slashes are refused.
The run is refused for missing or conflicting units, incompatible units,
offset units (degC) or angular against cyclic units (Hz and rad/s).
Use kwargs for raw mappings and args for positional values.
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
import inspect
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
    units = record.get("units", {})
    if not isinstance(units, dict) or not all(
        isinstance(k, str) and unit_text(u) for k, u in units.items()
    ):
        raise ValueError("units must map input names to unit text")
    for scope in (inputs, record.get("method_inputs", {})):
        if not ("kwargs" in record and scope is inputs):
            check_quantities(scope)
    return dict(
        id=record["id"],
        units=units,
        function=target,
        inputs=inputs,
        raw="kwargs" in record,
        args=args,
        method=method,
        method_inputs=record.get("method_inputs", {}),
        outputs=outputs,
        safe=safe,
    )


def unit_text(unit):
    """Accept 1–100 characters of unit text without punctuation Pint can discard."""
    return (
        isinstance(unit, str)
        and 0 < len(unit) <= 100
        and re.fullmatch(r"[A-Za-z0-9_ */^()\u00b7%-]+", unit) is not None
        and "//" not in unit
        and unit.strip() == unit
    )


def check_quantities(spec):
    """Refuse a {value, unit} input unless every value is a finite real number.

    Accepted domain: a finite int or float (or a list of them) and unit text.
    Booleans, None, text, NaN and infinity are refused by validate.finite;
    dates and times cannot reach here (load_cases refuses non-JSON values).
    """
    from digitalmodel.common import validate

    if isinstance(spec, list):
        for item in spec:
            check_quantities(item)
    elif isinstance(spec, dict):
        if "unit" in spec and spec.keys() == {"value", "unit"}:
            if not unit_text(spec["unit"]):
                raise ValueError(f"invalid unit {spec['unit']!r}")
            numbers = spec["value"] if isinstance(spec["value"], list) else [spec["value"]]
            if not numbers:
                raise ValueError("a {value, unit} list needs at least one number")
            for number in numbers:
                try:
                    validate.finite("value", number)
                except TypeError as exc:
                    raise ValueError(str(exc)) from exc
        else:
            for item in spec.values():
                check_quantities(item)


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


_UNITS = None


def registry():
    """Return the same engineering definitions for both archived revisions."""
    global _UNITS
    if _UNITS is None:
        import pint

        # Use rational factors for the engineering units in digitalmodel.units.
        _UNITS = pint.UnitRegistry(non_int_type=Fraction)
        _UNITS.define("pcf = pound / foot**3")
        _UNITS.define("ppg = pound / gallon")
        # Pint resolves plurals and compound units from these same aliases.
        _UNITS.define("@alias oil_barrel = barrel = bbl")
    return _UNITS


def parse_unit(unit: str):
    """Parse 1–100 characters of registered unit text.

    Exclude nm, ambiguous ton or tons (including prefixes) and prefixed oil barrels.
    """
    if not unit_text(unit):
        raise ValueError(f"invalid unit {unit!r}")
    text = {"-": "dimensionless", "%": "percent"}.get(unit, unit)
    # Benchmarks write kg/m3 and m/s2 for kg/m**3 and m/s**2.
    text = re.sub(r"(?<=[A-Za-z])([0-9]+)", r"**\1", text)
    if re.search(r"(?i)sq|square|cubic|squared|cubed", text):
        raise ValueError(f"unit {unit!r} needs ** for a power")
    ureg = registry()
    # Check each name before Pint can cancel it or interpret an ambiguous prefix.
    names = re.findall(r"[A-Za-z_][A-Za-z_0-9]*", text)
    for name in names:
        if name == "nm":
            raise ValueError("ambiguous unit 'nm'. Use nmi or nautical_mile, or spell out nanometer")
        for prefix, base, _ in ureg.parse_unit_name(name):
            # Pint names the US short ton "ton", even for an explicit short_ton.
            if base == "ton" and not name.endswith(("short_ton", "short_tons")):
                raise ValueError(f"ambiguous unit {name!r}. Use tonne, short_ton or long_ton")
            if prefix and base == "oil_barrel":
                raise ValueError(f"ambiguous unit {name!r}. Use unprefixed bbl and scale the value")
    try:
        for name in names:
            ureg.get_name(name)
        return ureg.Unit(text)
    except Exception as exc:
        raise ValueError(f"unit {unit!r} is not a registered Pint unit") from exc


def factor(given, expected):
    """Return the factor between two compatible, multiplicative unit strings."""
    a, b = parse_unit(given), parse_unit(expected)
    ureg = registry()
    # Pint treats radians as dimensionless: Hz to rad/s would lose 2*pi.
    if ureg.get_root_units(a)[1] != ureg.get_root_units(b)[1]:
        raise ValueError(f"{given!r} cannot be converted to {expected!r}")
    one = ureg.Quantity(Fraction(1), a)
    if not one._is_multiplicative or not ureg.Quantity(Fraction(1), b)._is_multiplicative:
        raise ValueError(f"offset unit {given!r} or {expected!r} is not converted")
    return Fraction(one.to(b).magnitude)


def documented_units(obj):
    """Bracketed units from docstring lines such as 'p_d: Design pressure [MPa].'"""
    if obj is None:
        return {}
    text = inspect.getdoc(obj) or ""
    if isinstance(obj, type):
        text += "\n" + (inspect.getdoc(obj.__init__) or "")
    found = {}
    for line in text.splitlines():
        match = re.match(r"\s*([A-Za-z_]\w*)\b[^:\n]*:([^\n]*)", line)
        if match:
            bracket = re.search(r"\[([^\[\]]+)\]", match.group(2))
            if bracket:
                found.setdefault(match.group(1), bracket.group(1).strip())
    return found


def expected_unit(name, key, declared, documented):
    record, doc = declared.get(key), documented.get(name)
    if record and doc:
        try:
            same = factor(doc, record) == 1
        except ValueError:
            same = False
        if not same:
            raise ValueError(f"{key}: units says {record!r} but the function documents {doc!r}")
    if not (record or doc):
        raise ValueError(
            f"{key}: the unit the function takes is not known; add units: {{{key}: <unit>}}"
        )
    return record or doc


def value(spec, declared=None, documented=None, key=""):
    """Decode an input spec; a {value, unit} becomes a number in the function's unit."""
    declared = declared or {}
    documented = documented or {}
    if isinstance(spec, list):
        return [value(item, declared, documented, key) for item in spec]
    if not isinstance(spec, dict):
        return spec
    if spec.keys() == {"value"}:
        return value(spec["value"])
    if spec.keys() == {"value", "unit"}:
        name = key.rpartition(".")[2]
        target = expected_unit(name, key, declared, documented)
        scale = factor(spec["unit"], target)
        numbers = spec["value"]

        def convert(number):
            return number if scale == 1 else float(Fraction(str(number)) * scale)

        result = [convert(n) for n in numbers] if isinstance(numbers, list) else convert(numbers)
        if not all(map(math.isfinite, result if isinstance(result, list) else [result])):
            raise ValueError(f"{key}: converted value overflows")
        return result
    if spec.keys() == {"new", "fields"}:
        cls = resolve(spec["new"])
        if not isinstance(cls, type):
            raise ValueError("new requires a class")
        fields = documented_units(cls)
        return cls(**{
            k: value(v, declared, fields, f"{key}.{k}") for k, v in spec["fields"].items()
        })
    if spec.keys() == {"enum"}:
        target, _, member = spec["enum"].rpartition(".")
        cls = resolve(target)
        if not isinstance(cls, type) or not issubclass(cls, Enum):
            raise ValueError("enum requires an enum class")
        return cls[member]
    return {k: value(v, declared, {}, f"{key}.{k}") for k, v in spec.items()}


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
    units = case["units"]
    if not case["raw"]:
        documented = documented_units(fn)
        kwargs = {k: value(v, units, documented, k) for k, v in kwargs.items()}
    result = fn(*case["args"], **kwargs)
    if case["method"]:
        name = case["method"]
        method = getattr(result, name)
        if not getattr(method, "__module__", "").startswith("digitalmodel."):
            raise ValueError("method must be defined by digitalmodel")
        documented = documented_units(method)
        result = method(**{
            k: value(v, units, documented, f"{name}.{k}")
            for k, v in case["method_inputs"].items()
        })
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
