"""Run the production chemistry and flow assurance screens benchmark (scale SI, sour service, CO2 corrosion).

Every case in ``cases.yaml`` goes through the public API of its module. The
script prints one line per case (PASS or FAIL, worst error against tolerance)
and a pass count.

Usage::

    python benchmarks/production_chemistry/run.py [--cases PATH] [--id CASE_ID ...]

Exit status is 0 when the run completes, whatever the pass count: a failing
case is a finding to report, not a broken benchmark. ``--strict`` exits 1 when
any case fails.

Case format (see cases.yaml for the full description):

* ``call``: ``"package.module:function"`` or ``"package.module:Class.method"``.
* ``instance``: constructor spec for a method or property call.
* ``args`` / ``kwargs``: inputs. A value ``{new: "module:Callable", args, kwargs}``
  calls a class or function and passes the result; ``{const: "module:NAME"}``
  reads a module constant; ``{attr: NAME, of: SPEC}`` is an attribute (for
  example a bound method) of a built object; ``{array: [...]}`` is a numpy array;
  ``{linspace: [start, stop, num]}`` is ``numpy.linspace``.
* ``adapter``: name of an adapter below, for cases whose inputs need more than
  one call (a wave built then integrated, a spectrum built then reduced); it
  takes ``inputs`` and returns a dict of outputs.
* ``outputs``: output name -> path into the result. Path steps are separated
  by ``.``; a step is an attribute, a mapping key or an integer index. An
  empty path is the result itself.
* ``expected``: output name -> expected value (number, string, bool or null).
* ``tolerance``: ``{rel: x}`` and/or ``{abs: x}``; a mapping keyed by output
  name overrides it for that output.
* ``units``: unit of every kwarg or adapter input and every expected output.
* ``assumed: true``: the expected value could not be confirmed from two
  independent sources. The case runs and is printed, but it is kept out of
  the pass count (``ASSUMED-PASS`` / ``ASSUMED-FAIL``).
"""

from __future__ import annotations

import argparse
import importlib
import math
import sys
from pathlib import Path
from typing import Any, Callable

import numpy as np
import yaml

HERE = Path(__file__).resolve().parent
DEFAULT_CASES = HERE / "cases.yaml"


# ---------------------------------------------------------------------------
# Resolution of the case description into calls
# ---------------------------------------------------------------------------
def _resolve(target: str) -> Any:
    module_name, _, attr = target.partition(":")
    if not attr:
        raise ValueError(f"target {target!r} must be 'module:name'")
    obj: Any = importlib.import_module(module_name)
    for part in attr.split("."):
        obj = getattr(obj, part)
    return obj


def _build(value: Any) -> Any:
    if isinstance(value, dict):
        if "new" in value:
            factory = _resolve(value["new"])
            return factory(*[_build(v) for v in value.get("args", [])],
                           **{k: _build(v) for k, v in value.get("kwargs", {}).items()})
        if "const" in value:
            return _resolve(value["const"])
        if "attr" in value:
            return getattr(_build(value["of"]), value["attr"])
        if "array" in value:
            return np.asarray(value["array"], dtype=float)
        if "linspace" in value:
            start, stop, num = value["linspace"]
            return np.linspace(float(start), float(stop), int(num))
        return {k: _build(v) for k, v in value.items()}
    if isinstance(value, list):
        return [_build(v) for v in value]
    return value


def _step(obj: Any, step: str) -> Any:
    if step.lstrip("-").isdigit() and isinstance(obj, (list, tuple, np.ndarray)):
        return obj[int(step)]
    if step.lstrip("-").isdigit() and hasattr(obj, "iloc"):  # a pandas column, by row position
        return obj.iloc[int(step)]
    if isinstance(obj, dict):
        return obj[step]
    return getattr(obj, step)


def _extract(result: Any, path: str) -> Any:
    value = result
    for step in path.split("."):
        if step:
            value = _step(value, step)
    value = getattr(value, "value", value)  # enums report their value
    if isinstance(value, np.ndarray) and value.size == 1:
        value = value.reshape(-1)[0]
    if isinstance(value, np.generic):
        value = value.item()
    if isinstance(value, tuple) and all(isinstance(v, str) for v in value):
        value = ",".join(value)  # a tuple of names (grade lists) compares as one string
    return value


# ---------------------------------------------------------------------------
# Adapters: cases that need more than one call
# ---------------------------------------------------------------------------
ADAPTERS: dict[str, tuple[Callable[[dict], dict], dict]] = {}


def adapter(name: str, units: dict[str, str]):
    def register(fn):
        ADAPTERS[name] = (fn, units)
        return fn
    return register


_CHECK_UNITS = {"call": "-", "kwargs": "-", "path": "-", "raises": "-", "is_nan": "-"}


@adapter("call_check", _CHECK_UNITS)
def _call_check(inp: dict) -> dict:
    """Call a public function; report the exception it raises (or "none") and
    whether the value at ``path`` is NaN (null when it raised).

    For refusal cases: a screen that is given NaN, a negative pressure or an
    out-of-range fraction should raise (ValueError or a subclass such as a
    pydantic ValidationError) rather than return a number or a verdict.
    """
    func = _resolve(inp["call"])
    try:  # building the inputs is inside: an input model may be the one that refuses
        result = func(**{k: _build(v) for k, v in inp.get("kwargs", {}).items()})
    except Exception as exc:  # noqa: BLE001 - the exception type is the output
        name = "ValueError" if isinstance(exc, ValueError) else type(exc).__name__
        return {"raises": name, "is_nan": None}
    value = _extract(result, inp.get("path", ""))
    is_nan = isinstance(value, float) and math.isnan(value)
    return {"raises": "none", "is_nan": is_nan}


_DWM_UNITS = {"temperature_c": "degC", "p1_bar": "bar", "p2_bar": "bar", "ph": "-",
              "integer_inputs": "-", "rate_ratio": "-"}


@adapter("de_waard_ratio", _DWM_UNITS)
def _de_waard_ratio(inp: dict) -> dict:
    """Ratio of de_waard_milliams_co2 rates at p2 and p1 (same T and pH).

    With ``integer_inputs`` the second call passes NumPy int64 temperature and
    pressure (p2 = p1), so the ratio must be exactly 1.
    """
    from digitalmodel.cathodic_protection.corrosion_rate import (
        CO2CorrosionInput, de_waard_milliams_co2)

    def rate(t, p):
        return de_waard_milliams_co2(CO2CorrosionInput(
            temperature_c=t, co2_partial_pressure_bar=p, ph=inp.get("ph", 4.0))).corrosion_rate_mm_yr

    t = inp["temperature_c"]
    r1 = rate(t, inp["p1_bar"])
    if inp.get("integer_inputs"):
        r2 = rate(np.int64(t), np.int64(inp["p2_bar"]))
    else:
        r2 = rate(t, inp["p2_bar"])
    return {"rate_ratio": r2 / r1}


# ---------------------------------------------------------------------------
# Comparison and reporting
# ---------------------------------------------------------------------------
def _within(actual: Any, expected: Any, tol: dict) -> tuple[bool, float | None]:
    if isinstance(expected, bool) or isinstance(expected, str) or expected is None:
        return actual == expected, None
    if actual is None or isinstance(actual, (str, bool)):
        return False, None
    actual = float(actual)
    if not math.isfinite(actual):
        return False, math.inf
    error = actual - expected
    rel = abs(error) / abs(expected) if expected else (math.inf if error else 0.0)
    limit_ok = False
    if "abs" in tol and abs(error) <= tol["abs"]:
        limit_ok = True
    if "rel" in tol and rel <= tol["rel"]:
        limit_ok = True
    return limit_ok, rel


def _tolerance_for(case: dict, name: str) -> dict:
    tol = case.get("tolerance", {"rel": 1e-6})
    if name in tol and isinstance(tol[name], dict):
        return tol[name]
    return {k: v for k, v in tol.items() if k in ("rel", "abs")}


def _check_units(case: dict) -> None:
    units = case.get("units") or {}
    keys = set(case.get("expected", {}))
    if "adapter" in case:
        keys |= set(case.get("inputs", {}))
        _, declared = ADAPTERS[case["adapter"]]
        for key in keys:
            if key in units and key in declared and units[key] != declared[key]:
                raise ValueError(f"unit of {key!r} is {units[key]!r}; adapter takes {declared[key]!r}")
    else:
        keys |= set(case.get("kwargs", {}))
    missing = sorted(k for k in keys if k not in units)
    if missing:
        raise ValueError(f"units missing for {missing}")


def _no_numeric_strings(value: Any, where: str) -> None:
    """PyYAML reads 1.0e8 (no exponent sign) as a string; refuse it."""
    if isinstance(value, str):
        try:
            float(value)
        except ValueError:
            return
        raise ValueError(f"{where}: {value!r} is a string; write numbers like 1.0e+8")
    if isinstance(value, dict):
        for key, item in value.items():
            _no_numeric_strings(item, f"{where}.{key}")
    elif isinstance(value, list):
        for index, item in enumerate(value):
            _no_numeric_strings(item, f"{where}[{index}]")


def run_case(case: dict) -> dict:
    """Run one case; return its outputs, comparison rows and verdict."""
    _check_units(case)
    for key in ("args", "kwargs", "inputs", "expected", "instance"):
        _no_numeric_strings(case.get(key), key)
    if "adapter" in case:
        fn, _ = ADAPTERS[case["adapter"]]
        result = fn(dict(case["inputs"]))
        outputs = {name: result[name] for name in case["expected"]}
    else:
        target = case["call"]
        if "instance" in case:
            _module, _, attr = target.partition(":")
            _cls, _, member = attr.rpartition(".")
            obj = getattr(_build(case["instance"]), member)
            result = obj(*[_build(v) for v in case.get("args", [])],
                         **{k: _build(v) for k, v in case.get("kwargs", {}).items()}) \
                if callable(obj) else obj
        else:
            func = _resolve(target)
            result = func(*[_build(v) for v in case.get("args", [])],
                          **{k: _build(v) for k, v in case.get("kwargs", {}).items()})
        paths = case.get("outputs", {})
        outputs = {name: _extract(result, paths.get(name, name if paths else ""))
                   for name in case["expected"]}
    rows = []
    for name, expected in case["expected"].items():
        ok, rel = _within(outputs[name], expected, _tolerance_for(case, name))
        rows.append({"output": name, "expected": expected, "actual": outputs[name],
                     "rel_error": rel, "passes": ok})
    return {"id": case["id"], "passes": all(r["passes"] for r in rows), "rows": rows,
            "assumed": bool(case.get("assumed"))}


def load_cases(path: Path = DEFAULT_CASES) -> list[dict]:
    data = yaml.safe_load(path.read_text(encoding="utf-8"))
    cases = data["cases"]
    ids = [c["id"] for c in cases]
    duplicates = {i for i in ids if ids.count(i) > 1}
    if duplicates:
        raise ValueError(f"duplicate case ids: {sorted(duplicates)}")
    return cases


def run(cases: list[dict]) -> list[dict]:
    results = []
    for case in cases:
        try:
            results.append(run_case(case))
        except Exception as exc:  # a crash is a failing case, reported with its error
            results.append({"id": case["id"], "passes": False, "rows": [],
                            "error": f"{type(exc).__name__}: {exc}",
                            "assumed": bool(case.get("assumed"))})
    return results


def _fmt(value: Any) -> str:
    if isinstance(value, float):
        return f"{value:.6g}"
    return str(value)


def report(results: list[dict], out=sys.stdout) -> int:
    """Print one line per case and the pass count of the scored (non-assumed) cases."""
    scored = [r for r in results if not r.get("assumed")]
    passed = sum(r["passes"] for r in scored)
    for r in results:
        tag = "PASS" if r["passes"] else "FAIL"
        if r.get("assumed"):
            tag = f"ASSUMED-{tag}"
        if "error" in r:
            print(f"{tag}  {r['id']}: {r['error']}", file=out)
            continue
        worst = max((row["rel_error"] or 0.0 for row in r["rows"]), default=0.0)
        print(f"{tag}  {r['id']}  max rel error {worst:.2e}", file=out)
        for row in r["rows"]:
            if not row["passes"]:
                print(f"        {row['output']}: expected {_fmt(row['expected'])}, "
                      f"got {_fmt(row['actual'])}", file=out)
    print(f"\n{passed}/{len(scored)} cases pass "
          f"({len(results) - len(scored)} assumed cases not scored)", file=out)
    return passed


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--cases", type=Path, default=DEFAULT_CASES)
    parser.add_argument("--id", action="append", help="run only these case ids")
    parser.add_argument("--strict", action="store_true", help="exit 1 if any case fails")
    args = parser.parse_args(argv)
    cases = load_cases(args.cases)
    if args.id:
        cases = [c for c in cases if c["id"] in set(args.id)]
    results = run(cases)
    passed = report(results)
    scored = sum(not r.get("assumed") for r in results)
    return 1 if args.strict and passed < scored else 0


if __name__ == "__main__":
    sys.exit(main())
