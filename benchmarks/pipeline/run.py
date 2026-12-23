"""Run the pipeline and riser benchmark cases through the public API.

Usage (from the repository root)::

    python benchmarks/pipeline/run.py            # all cases
    python benchmarks/pipeline/run.py --case ID  # one case

Each case in ``cases.yaml`` names a public function (``module:attr``), its
inputs with units, an expected value with a tolerance and a source. The runner
prints PASS, FAIL, GAP (a failing case recorded against an open issue) or
ERROR per case with the relative error, then the pass count. The exit code is
1 when a case fails that is not a recorded gap, or a recorded gap passes.

This runner serves the pipeline domain only; it is not a shared runner.
"""
from __future__ import annotations

import argparse
import importlib
import math
import sys
from dataclasses import dataclass
from pathlib import Path
from typing import Any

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
    """Turn a YAML input spec into a Python value.

    ``{value, unit}`` gives the value; ``{new, fields}`` builds an object from
    fields that are themselves specs; ``{enum}`` resolves an enum member; a
    list or plain scalar is passed through (lists element by element).
    """
    if isinstance(spec, list):
        return [_value(item) for item in spec]
    if not isinstance(spec, dict):
        return spec
    if "new" in spec:
        cls = _resolve(spec["new"])
        return cls(**{k: _value(v) for k, v in spec.get("fields", {}).items()})
    if "enum" in spec:
        return _resolve(spec["enum"])
    if "value" in spec:
        return _value(spec["value"])
    raise ValueError(f"unrecognised input spec {spec!r}")


def _extract(result: Any, path: str | None) -> Any:
    if not path:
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


def _compare(actual: Any, expected: Any, tol: dict[str, float]) -> tuple[bool, float | None]:
    if isinstance(expected, bool) or isinstance(expected, str):
        return actual == expected, None
    actual = float(actual)
    expected = float(expected)
    rel = abs(actual - expected) / abs(expected) if expected != 0.0 else None
    ok = math.isclose(actual, expected, rel_tol=tol.get("rel", 0.0), abs_tol=tol.get("abs", 0.0))
    return ok, rel


def run_case(case: dict[str, Any], defaults: dict[str, Any]) -> Outcome:
    expected = _value(case["expected"])
    tol = case.get("tolerance", defaults.get("tolerance", {"rel": 1e-6}))
    gap = case.get("known_gap")
    gap_issue = gap.get("issue") if isinstance(gap, dict) else None
    try:
        actual = evaluate(case)
    except Exception as exc:  # a crash is a result, not a runner failure
        return Outcome(case["id"], "ERROR", None, expected, None, f"{type(exc).__name__}: {exc}", gap_issue)
    ok, rel = _compare(actual, expected, tol)
    if ok:
        status = "PASS"
    else:
        status = "GAP" if gap else "FAIL"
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
        msg = f" {o.message}" if o.message else ""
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
