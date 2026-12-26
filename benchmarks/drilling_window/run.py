"""Run the drilling-window benchmark (pore pressure, wellbore stability, swab and surge, dual gradient).

Every case in ``cases.yaml`` goes through the public API of its module. The
script prints one line per case (PASS or FAIL, worst error against tolerance)
and a pass count over the scored cases.

Usage::

    python benchmarks/drilling_window/run.py [--cases PATH] [--id CASE_ID ...]

Exit status is 0 when the run completes, whatever the pass count: a failing
case is a finding to report, not a broken benchmark. ``--strict`` exits 1 when
any scored case fails or no case was scored. Unknown ids are errors.

Case format (the hydrodynamics benchmark format; see cases.yaml):

* ``call``: ``"package.module:function"`` or ``"package.module:Class.method"``.
* ``instance``: constructor spec for a method or property call.
* ``args`` / ``kwargs``: inputs. A value ``{new: "module:Callable", args, kwargs}``
  calls a class or function and passes the result; ``{const: "module:NAME"}``
  reads a module constant; ``{attr: NAME, of: SPEC}`` is an attribute (for
  example a bound method) of a built object; ``{array: [...]}`` is a numpy array;
  ``{linspace: [start, stop, num]}`` is ``numpy.linspace``. Added here:
  ``{np_int: 7}`` is ``numpy.int64(7)`` and ``{np_float: 7.0}`` is
  ``numpy.float64(7.0)``, for the NumPy scalar input cases.
* ``outputs``: output name -> path into the result. Path steps are separated
  by ``.``; a step is an attribute, a mapping key or an integer index. An
  empty path is the result itself.
* ``expected``: output name -> expected value (number, string, bool or null).
  Added here: ``raises: ExceptionName`` expects the target call
  to raise that exception or a subclass of it; the output is the
  name of the exception raised, or ``returned <value>`` when none was.
* ``tolerance``: ``{rel: x}`` and/or ``{abs: x}``; a mapping keyed by output
  name overrides it for that output.
* ``units``: unit of every kwarg and every expected output.
* ``assumed: true``: the expected value could not be confirmed from two
  sources. The case runs and is reported, but it is kept out of the score.
"""

from __future__ import annotations

import argparse
import importlib
import inspect
import math
import sys
from fractions import Fraction
from functools import partial
from numbers import Integral, Real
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


def _number(value: Any) -> bool:
    return isinstance(value, Real) and not isinstance(value, bool)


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
            items = np.asarray(value["array"], dtype=object)
            if not all(_number(item) for item in items.flat):
                raise ValueError("array needs numeric elements")
            return items.astype(float)
        if "linspace" in value:
            start, stop, num = value["linspace"]
            if not (_number(start) and _number(stop)):
                raise ValueError("linspace needs numeric endpoints")
            return np.linspace(start, stop, _build({"np_int": num}))
        if "np_int" in value:
            n = value["np_int"]
            if isinstance(n, bool) or not isinstance(n, Integral):
                raise ValueError("np_int needs an integer")
            return np.int64(n)
        if "np_float" in value:
            if not _number(value["np_float"]):
                raise ValueError("np_float needs a number")
            return np.float64(value["np_float"])
        return {k: _build(v) for k, v in value.items()}
    if isinstance(value, list):
        return [_build(v) for v in value]
    return value


def _step(obj: Any, step: str) -> Any:
    if step.lstrip("-").isdigit() and isinstance(obj, (list, tuple, np.ndarray)):
        return obj[int(step)]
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
    return value


# ---------------------------------------------------------------------------
# Adapters: cases that need more than one call (none so far; kept for the format)
# ---------------------------------------------------------------------------
ADAPTERS: dict[str, tuple[Callable[[dict], dict], dict]] = {}


def adapter(name: str, units: dict[str, str]):
    def register(fn):
        ADAPTERS[name] = (fn, units)
        return fn
    return register


# ---------------------------------------------------------------------------
# Comparison and reporting
# ---------------------------------------------------------------------------
def _within(actual: Any, expected: Any, tol: dict) -> tuple[bool, float | None]:
    if isinstance(actual, np.generic):
        actual = actual.item()
    if isinstance(expected, np.generic):
        expected = expected.item()
    if not isinstance(tol, dict) or not all(
        k in ("abs", "rel") and _number(t) and 0 <= t < math.inf for k, t in tol.items()
    ):
        return False, None
    if isinstance(expected, (bool, str)) or expected is None:
        return isinstance(actual, type(expected)) and actual == expected, None
    if not (_number(actual) and _number(expected)):
        return False, None
    if not (abs(actual) < math.inf and abs(expected) < math.inf):
        return False, math.inf
    # A float subtraction can erase a unit above 2**53 or overflow near 1e308.
    reference = Fraction(expected)
    error = abs(Fraction(actual) - reference)
    rel = error / abs(reference) if reference else (math.inf if error else 0.0)
    ok = error <= tol.get("abs", -1) or rel <= tol.get("rel", -1)
    return ok, float(rel) if rel <= sys.float_info.max else math.inf


def _tolerance_for(case: dict, name: str) -> dict:
    tol = case.get("tolerance", {"rel": 1e-6})
    if not isinstance(tol, dict) or tol.keys() - {"abs", "rel"} - case["expected"].keys():
        raise ValueError("tolerance must name abs, rel or an expected output")
    if name in tol and name not in ("rel", "abs"):
        if not isinstance(tol[name], dict):
            raise ValueError(f"tolerance for {name!r} needs a mapping")
        return tol[name]
    return {k: v for k, v in tol.items() if k in ("rel", "abs")}


def _input_keys(spec: Any) -> set[str]:
    """Include keyword arguments of nested constructors and bound instances."""
    keys = set()
    if isinstance(spec, dict):
        keys.update(spec.get("kwargs", {}))
        for item in spec.values():
            keys.update(_input_keys(item))
    elif isinstance(spec, list):
        for item in spec:
            keys.update(_input_keys(item))
    return keys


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
        keys |= _input_keys(case)
    missing = sorted(k for k in keys if not isinstance(units.get(k), str) or not units[k].strip())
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


def _prepare_call(case: dict) -> Callable[[], Any]:
    """Resolve and build before catching exceptions from the target API."""
    target = case["call"]
    func = _resolve(target)
    if "instance" in case:
        instance = _build(case["instance"])
        owner, _, name = target.rpartition(".")
        if not owner or not isinstance(instance, _resolve(owner)):
            raise ValueError(f"instance does not match {target!r}")
        if not callable(func):
            if case.get("args") or case.get("kwargs"):
                raise ValueError("a property takes no arguments")
            return lambda: getattr(instance, name)
        func = getattr(instance, name)
    return partial(func, *[_build(v) for v in case.get("args", [])],
                   **{k: _build(v) for k, v in case.get("kwargs", {}).items()})


def _call(case: dict) -> Any:
    return _prepare_call(case)()


def _raised(case: dict) -> str:
    """Name of the expected exception if the call raised it (or a subclass), else what happened."""
    wanted = case["expected"]["raises"]
    if not isinstance(wanted, str) or not wanted.isidentifier():
        raise ValueError("raises needs an exception class name")
    invoke = _prepare_call(case)
    # A binding error occurs before the API can reject the input.
    if wanted in ("TypeError", "Exception", "BaseException"):
        inspect.signature(invoke).bind()
    try:
        result = invoke()
    except Exception as exc:  # the refusal under test
        names = [cls.__name__ for cls in type(exc).__mro__ if issubclass(cls, BaseException)]
        return wanted if wanted in names else type(exc).__name__
    value = _extract(result, "")
    plain = isinstance(value, (int, float, str, bool, type(None)))
    return f"returned {value!r}" if plain else f"returned {type(value).__name__}"


def run_case(case: dict) -> dict:
    """Run one case; return its outputs, comparison rows and verdict."""
    if not case["expected"]:
        raise ValueError("expected must include at least one output")
    if not isinstance(case.get("assumed", False), bool):
        raise ValueError("assumed must be a boolean")
    _check_units(case)
    for key in ("args", "kwargs", "inputs", "expected", "instance"):
        _no_numeric_strings(case.get(key), key)
    if "raises" in case["expected"]:
        outputs = {"raises": _raised(case)}
    elif "adapter" in case:
        fn, _ = ADAPTERS[case["adapter"]]
        result = fn(dict(case["inputs"]))
        outputs = {name: result[name] for name in case["expected"]}
    else:
        result = _call(case)
        paths = case.get("outputs", {})
        outputs = {name: _extract(result, paths.get(name, name if paths else ""))
                   for name in case["expected"]}
    rows = []
    for name, expected in case["expected"].items():
        ok, rel = _within(outputs[name], expected, _tolerance_for(case, name))
        rows.append({"output": name, "expected": expected, "actual": outputs[name],
                     "rel_error": rel, "passes": ok})
    return {"id": case["id"], "passes": all(r["passes"] for r in rows), "rows": rows,
            "scored": not case.get("assumed", False)}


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
                            "scored": case.get("assumed") is not True,
                            "error": f"{type(exc).__name__}: {exc}"})
    return results


def _fmt(value: Any) -> str:
    if isinstance(value, float):
        return f"{value:.6g}"
    return str(value)


def report(results: list[dict], out=sys.stdout) -> int:
    scored = [r for r in results if r["scored"]]
    passed = sum(r["passes"] for r in scored)
    for r in results:
        tag = ("PASS" if r["passes"] else "FAIL") + ("" if r["scored"] else " (assumed, not scored)")
        if "error" in r:
            print(f"{tag}  {r['id']}: {r['error']}", file=out)
            continue
        worst = max((row["rel_error"] or 0.0 for row in r["rows"]), default=0.0)
        print(f"{tag}  {r['id']}  max rel error {worst:.2e}", file=out)
        for row in r["rows"]:
            if not row["passes"]:
                print(f"        {row['output']}: expected {_fmt(row['expected'])}, "
                      f"got {_fmt(row['actual'])}", file=out)
    print(f"\n{passed}/{len(scored)} cases pass", file=out)
    if len(scored) < len(results):
        print(f"{len(results) - len(scored)} assumed case(s) run but not scored", file=out)
    return passed


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--cases", type=Path, default=DEFAULT_CASES)
    parser.add_argument("--id", action="append", help="run only these case ids")
    parser.add_argument("--strict", action="store_true", help="exit 1 if any scored case fails")
    args = parser.parse_args(argv)
    cases = load_cases(args.cases)
    if args.id:
        wanted = set(args.id)
        missing = wanted.difference(c["id"] for c in cases)
        if missing:
            print(f"Unknown case ids: {sorted(missing)}", file=sys.stderr)
            return 2
        cases = [c for c in cases if c["id"] in wanted]
    results = run(cases)
    passed = report(results)
    scored = sum(r["scored"] for r in results)
    return 1 if args.strict and (not scored or passed < scored) else 0


if __name__ == "__main__":
    sys.exit(main())
