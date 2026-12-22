"""Mooring and station-keeping benchmark: run every case in cases.yaml.

Each case calls one public digitalmodel function with the stated inputs and
compares one output with a sourced expected value. Prints one line per case
and the pass count. Exit status is 0 when every case passes or matches its
recorded known gap, 1 otherwise.

    python benchmarks/mooring/run.py [--cases PATH] [--id CASE_ID ...]

Case format (see cases.yaml header):
    function  "module:Attr.attr" or "module:Class.method"; a segment "[key]"
              indexes a mapping, e.g. "module:CURVES[stud].cycles".
    init      constructor keyword arguments when function is Class.method.
    args      positional arguments (list); kwargs: keyword arguments (map).
    output    dotted path into the return value (attributes, keys, indices).
    expected  {value, unit} for a number, or a bare bool/str for exact match.
    tolerance {rel: x} and/or {abs: y}; a number passes within either.
An input value may be {value, unit} (a quantity), {type: "module:Class",
args: [...], kwargs: {...}} (an object) or {enum: "module:Enum", name: N}.
"""

from __future__ import annotations

import argparse
import importlib
import math
import re
import sys
from dataclasses import dataclass
from pathlib import Path
from typing import Any

import yaml

CASES_PATH = Path(__file__).with_name("cases.yaml")
_SEGMENT = re.compile(r"([^.\[\]]+)|\[([^\]]+)\]")


class _Loader(yaml.SafeLoader):
    """SafeLoader that also reads 1.0e6 and 1e9 (no exponent sign) as floats."""


_Loader.add_implicit_resolver(
    "tag:yaml.org,2002:float",
    re.compile(r"^[-+]?(?:\d+\.?\d*|\.\d+)[eE][-+]?\d+$"),
    list("-+0123456789."),
)


@dataclass
class Outcome:
    case_id: str
    passed: bool
    actual: Any
    expected: Any
    error: float | None  # relative error for numbers, None otherwise
    message: str = ""
    known_gap: str | None = None


def load_cases(path: Path = CASES_PATH) -> list[dict[str, Any]]:
    data = yaml.load(path.read_text(encoding="utf-8"), Loader=_Loader)
    cases = data["cases"]
    ids = [c["id"] for c in cases]
    duplicates = {i for i in ids if ids.count(i) > 1}
    if duplicates:
        raise ValueError(f"duplicate case ids: {sorted(duplicates)}")
    return cases


def _segments(path: str) -> list[tuple[str, str]]:
    """Split 'a.b[key].c' into [('attr','a'), ('attr','b'), ('item','key'), ...]."""
    out = []
    for attr, item in _SEGMENT.findall(path):
        out.append(("attr", attr) if attr else ("item", item))
    return out


def _resolve(target: str) -> Any:
    module_name, _, path = target.partition(":")
    obj: Any = importlib.import_module(module_name)
    for kind, name in _segments(path):
        obj = getattr(obj, name) if kind == "attr" else obj[name]
    return obj


def _build(value: Any) -> Any:
    """Turn a YAML input node into a Python value."""
    if isinstance(value, list):
        return [_build(v) for v in value]
    if not isinstance(value, dict):
        return value
    if "type" in value:
        cls = _resolve(value["type"])
        return cls(*_build(value.get("args", [])), **_build(value.get("kwargs", {})))
    if "enum" in value:
        return _resolve(value["enum"])[value["name"]]
    if "value" in value:
        v = value["value"]
        return float(v) if isinstance(v, str) and v.lower() in {"inf", "-inf"} else v
    return {k: _build(v) for k, v in value.items()}


def _call(case: dict[str, Any]) -> Any:
    target = case["function"]
    module_name, _, path = target.partition(":")
    args = _build(case.get("args", []))
    kwargs = _build(case.get("kwargs", {}))
    if "init" in case:
        owner, _, method = path.rpartition(".")
        instance = _resolve(f"{module_name}:{owner}")(**_build(case["init"]))
        return getattr(instance, method)(*args, **kwargs)
    return _resolve(target)(*args, **kwargs)


def _pick(result: Any, output: str | None) -> Any:
    if not output:
        return result
    for _, name in _segments(output):
        if isinstance(result, (list, tuple)) or (
            hasattr(result, "__getitem__") and name.isdigit() and not isinstance(result, dict)
        ):
            result = result[int(name)]
        elif isinstance(result, dict) or (hasattr(result, "keys") and name in result):
            result = result[name]
        else:
            result = getattr(result, name)
    return result


def _compare(actual: Any, expected: Any, tol: dict[str, float]) -> tuple[bool, float | None]:
    if isinstance(expected, dict):
        expected = expected["value"]
    if isinstance(expected, (bool, str)) or expected is None:
        return actual == expected, None
    actual = float(actual)
    diff = abs(actual - expected)
    rel = diff / abs(expected) if expected else diff
    ok = diff <= tol.get("abs", 0.0) or diff <= tol.get("rel", 0.0) * abs(expected)
    return ok and math.isfinite(actual), rel


def run_case(case: dict[str, Any]) -> Outcome:
    expected = case["expected"]
    try:
        actual = _pick(_call(case), case.get("output"))
        passed, error = _compare(actual, expected, case.get("tolerance", {}))
        message = ""
    except Exception as exc:  # a crash is a failed case, reported with its message
        actual, passed, error, message = None, False, None, f"{type(exc).__name__}: {exc}"
    return Outcome(case["id"], passed, actual, expected, error, message, case.get("known_gap"))


def run(cases: list[dict[str, Any]]) -> list[Outcome]:
    return [run_case(c) for c in cases]


def _fmt(value: Any) -> str:
    if isinstance(value, dict):
        return f"{value['value']:.6g} {value.get('unit', '')}".strip()
    if isinstance(value, float):
        return f"{value:.6g}"
    return repr(value)


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--cases", type=Path, default=CASES_PATH)
    parser.add_argument("--id", action="append", help="run only these case ids")
    opts = parser.parse_args(argv)
    cases = load_cases(opts.cases)
    if opts.id:
        cases = [c for c in cases if c["id"] in set(opts.id)]
    outcomes = run(cases)
    unexpected = 0
    for o in outcomes:
        status = "PASS" if o.passed else ("GAP " if o.known_gap else "FAIL")
        if not o.passed and not o.known_gap:
            unexpected += 1
        err = "" if o.error is None else f"  rel.err {o.error:.2e}"
        gap = f"  [{o.known_gap}]" if o.known_gap and not o.passed else ""
        print(f"{status} {o.case_id}: got {_fmt(o.actual)}, expected {_fmt(o.expected)}"
              f"{err}{gap}{('  ' + o.message) if o.message else ''}")
    passed = sum(o.passed for o in outcomes)
    print(f"\nmooring benchmark: {passed}/{len(outcomes)} cases pass")
    return 1 if unexpected else 0


if __name__ == "__main__":
    sys.exit(main())
