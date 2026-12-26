"""Run the VIV and riser dynamics benchmark cases through the public API.

Usage (from the repository root)::

    python benchmarks/viv/run.py            # all cases
    python benchmarks/viv/run.py --case ID  # one case

Each case in ``cases.yaml`` names a public function or class (``module:attr``),
its inputs with units, an expected value with a tolerance and a source. The
runner prints PASS, FAIL, GAP (a failing case recorded against an open issue)
or ERROR per case, then the pass count. The exit code is 1 when a case fails
that is not a recorded gap, or a recorded gap passes.

Input specs (besides plain YAML scalars and lists):

* ``{value, unit}``: the value (``.nan`` and ``.inf`` are YAML floats);
* ``{numpy: int64, value}``: the value as that NumPy scalar type;
* ``{new: module:Class, fields}``: an object built from field specs;
* ``{enum: module:Enum.MEMBER}``: an enum member;
* ``{repeat: x, times: n}``: a list of ``n`` copies of ``x``;
* ``{call: module:func, inputs, output}``: the output of another public call;
* ``{lookup: module:MAPPING, key}``: one entry of a public mapping.

``expected: {raises: ValueError}`` passes when the call raises that exception
type (or a subclass). A ``known_gap`` records the open issue and what the code
does instead (``observed``: an exception name, or ``value`` when it returns).
"""
from __future__ import annotations

import argparse
import builtins
import importlib
import math
import numbers
import sys
from dataclasses import dataclass
from pathlib import Path
from typing import Any

import numpy as np
import yaml

CASES_FILE = Path(__file__).with_name("cases.yaml")


@dataclass
class Outcome:
    case_id: str
    status: str  # PASS, FAIL, GAP, ERROR
    actual: Any
    expected: Any
    rel_error: float | None
    message: str = ""
    gap_issue: int | None = None


def _resolve(target: str) -> Any:
    module_name, _, attr_path = target.partition(":")
    obj: Any = importlib.import_module(module_name)
    for part in attr_path.split("."):
        obj = getattr(obj, part)
    return obj


def _value(spec: Any) -> Any:
    """Turn a YAML input spec into a Python value (see the module docstring)."""
    if isinstance(spec, list):
        return [_value(item) for item in spec]
    if not isinstance(spec, dict):
        return spec
    if "new" in spec:
        cls = _resolve(spec["new"])
        return cls(**{k: _value(v) for k, v in spec.get("fields", {}).items()})
    if "enum" in spec:
        return _resolve(spec["enum"])
    if "call" in spec:
        result = _resolve(spec["call"])(**{k: _value(v) for k, v in spec.get("inputs", {}).items()})
        return _extract(result, spec.get("output"))
    if "lookup" in spec:
        return _resolve(spec["lookup"])[spec["key"]]
    if "repeat" in spec:
        return [_value(spec["repeat"]) for _ in range(int(spec["times"]))]
    if "numpy" in spec:
        return getattr(np, spec["numpy"])(_value(spec["value"]))
    if "value" in spec:
        return _value(spec["value"])
    raise ValueError(f"unrecognised input spec {spec!r}")


def _extract(result: Any, path: str | None) -> Any:
    if path is None or path == "":
        return result
    for part in str(path).split("."):
        if isinstance(result, dict):
            result = result[part]
        elif part.lstrip("-").isdigit() and hasattr(result, "__getitem__"):
            result = result[int(part)]
        else:
            result = getattr(result, part)
    return result


def evaluate(case: dict[str, Any]) -> Any:
    """Call the case's public function (and method, if any); return the output."""
    func = _resolve(case["function"])
    inputs = {k: _value(v) for k, v in case.get("inputs", {}).items()}
    result = func(**inputs)
    if "method" in case:
        method_inputs = {k: _value(v) for k, v in case.get("method_inputs", {}).items()}
        result = getattr(result, case["method"])(**method_inputs)
    return _extract(result, case.get("output"))


def _expected(case: dict[str, Any]) -> Any:
    spec = case["expected"]
    if isinstance(spec, dict) and "raises" in spec:
        return spec
    return _value(spec)


def _real(value: Any) -> float | None:
    """``value`` as a float when it is a real number, else None.

    Booleans (``bool``, ``numpy.bool_``), durations (``numpy.timedelta64``,
    which NumPy registers as ``numbers.Real``), complex numbers (even with a zero
    imaginary part), strings and arrays of more than one element are not real
    results: ``float()`` would otherwise turn ``True`` into 1.0, drop the
    imaginary part of a NumPy complex scalar or parse ``"0.4"``. Real NumPy
    scalars (``int32``, ``float64``, ...) and 0-d real arrays are kept.
    """
    if isinstance(value, np.ndarray) and value.ndim == 0:
        value = value[()]
    if isinstance(value, (bool, np.bool_, np.timedelta64)) or not isinstance(value, numbers.Real):
        return None
    try:
        return float(value)
    except (TypeError, ValueError, OverflowError):
        return None


def _compare(actual: Any, expected: Any, tol: dict[str, float]) -> tuple[bool, float | None]:
    if expected is None or isinstance(expected, (bool, str)):
        return actual == expected and type(actual) is type(expected), None
    actual = _real(actual)
    if actual is None:
        return False, None
    expected = float(expected)
    if math.isinf(expected) or math.isnan(actual):
        return actual == expected, None
    rel = abs(actual - expected) / abs(expected) if expected != 0.0 else None
    ok = math.isclose(actual, expected, rel_tol=tol.get("rel", 0.0), abs_tol=tol.get("abs", 0.0))
    return ok, rel


def run_case(case: dict[str, Any], defaults: dict[str, Any]) -> Outcome:
    expected = _expected(case)
    tol = case.get("tolerance", defaults.get("tolerance", {"rel": 1e-9}))
    gap = case.get("known_gap")
    gap_issue = gap.get("issue") if isinstance(gap, dict) else None
    observed = str(gap.get("observed", "")) if isinstance(gap, dict) else ""
    wants_raise = isinstance(expected, dict) and "raises" in expected
    try:
        actual = evaluate(case)
    except Exception as exc:  # a raise is a result, not a runner failure
        name = type(exc).__name__
        message = f"{name}: {exc}"
        if wants_raise:
            wanted = getattr(builtins, expected["raises"])
            status = "PASS" if isinstance(exc, wanted) else ("GAP" if gap and name == observed else "ERROR")
            return Outcome(case["id"], status, name, expected["raises"], None, message, gap_issue)
        status = "GAP" if gap and name == observed else "ERROR"
        return Outcome(case["id"], status, name, expected, None, message, gap_issue)
    if wants_raise:
        status = "GAP" if gap and observed == "value" else "FAIL"
        return Outcome(case["id"], status, actual, expected["raises"], None,
                       "returned a value instead of raising", gap_issue)
    ok, rel = _compare(actual, expected, tol)
    if ok:
        status = "PASS"
    else:
        status = "GAP" if gap and observed == "value" else "FAIL"
    return Outcome(case["id"], status, actual, expected, rel, gap_issue=gap_issue)


def load_cases(path: Path = CASES_FILE) -> tuple[list[dict[str, Any]], dict[str, Any]]:
    data = yaml.safe_load(path.read_text(encoding="utf-8"))
    cases = data["cases"]
    ids = [c["id"] for c in cases]
    duplicates = sorted({i for i in ids if ids.count(i) > 1})
    if duplicates:
        raise ValueError(f"duplicate case ids: {duplicates}")
    return cases, data.get("defaults", {})


def run_all(case_id: str | None = None) -> list[Outcome]:
    cases, defaults = load_cases()
    if case_id:
        cases = [c for c in cases if c["id"] == case_id]
        if not cases:
            raise SystemExit(f"no case {case_id!r}")
    return [run_case(c, defaults) for c in cases]


def _fmt(value: Any) -> str:
    if isinstance(value, float):
        return f"{value:.10g}"
    return repr(value)


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--case", help="run one case id")
    args = parser.parse_args(argv)
    outcomes = run_all(args.case)
    width = max(len(o.case_id) for o in outcomes)
    for o in outcomes:
        rel = "" if o.rel_error is None else f"rel_err={o.rel_error:.3e}"
        note = f" issue #{o.gap_issue}" if o.gap_issue and o.status != "PASS" else ""
        msg = f" {o.message}" if o.message and o.status != "PASS" else ""
        print(f"{o.status:5s} {o.case_id:<{width}s} actual={_fmt(o.actual)} "
              f"expected={_fmt(o.expected)} {rel}{note}{msg}")
    passed = sum(o.status == "PASS" for o in outcomes)
    gaps = sum(o.status == "GAP" for o in outcomes)
    print(f"\n{passed}/{len(outcomes)} cases pass; {gaps} recorded gaps; "
          f"{len(outcomes) - passed - gaps} unexpected failures or errors")
    cases = {c["id"]: c for c in load_cases()[0]}
    stale = [o.case_id for o in outcomes if o.status == "PASS" and cases[o.case_id].get("known_gap")]
    if stale:
        print(f"recorded gaps that now pass (update cases.yaml): {stale}")
    unexpected = [o for o in outcomes if o.status in ("FAIL", "ERROR")]
    return 1 if unexpected or stale else 0


if __name__ == "__main__":
    sys.exit(main())
