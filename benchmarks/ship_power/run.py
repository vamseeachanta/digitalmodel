"""Run the ship power and fuel benchmark (resistance, powering, fuel, tanks, tonnage, IMO arithmetic).

Every case in ``cases.yaml`` goes through the public API of its module. The
script prints one line per case (PASS or FAIL, worst error against tolerance)
and a pass count.

Usage::

    python benchmarks/ship_power/run.py [--cases PATH] [--id CASE_ID ...]

Exit status is 0 when the run completes, whatever the pass count: a failing
case is a finding to report, not a broken benchmark. ``--strict`` exits 1 when
any scored case fails.

Case format (the hydrodynamics benchmark's, see cases.yaml):

* ``call``: ``"package.module:function"`` or ``"package.module:Class.method"``.
* ``instance``: constructor spec for a method or property call.
* ``args`` / ``kwargs``: inputs. A value ``{new: "module:Callable", args, kwargs}``
  calls a class or function and passes the result; ``{const: "module:NAME"}``
  reads a module constant; ``{attr: NAME, of: SPEC}`` is an attribute (for
  example a bound method) of a built object; ``{array: [...]}`` is a numpy array;
  ``{linspace: [start, stop, num]}`` is ``numpy.linspace``; ``{int64: n}`` and
  ``{float64: x}`` are NumPy scalars. ``.nan`` in YAML is a float NaN.
* ``adapter``: name of an adapter below, for cases whose inputs need more than
  one call; it takes ``inputs`` and returns a dict of outputs.
* ``outputs``: output name -> path into the result. Path steps are separated
  by ``.``; a step is an attribute, a mapping key or an integer index. An
  empty path is the result itself.
* ``expected``: output name -> expected value (number, string, bool or null).
  ``{raises: ValueError}`` expects the call to refuse its input with that
  exception class (added for this benchmark: zero, NaN and out-of-range inputs).
  Inputs are built and the target resolved before the exception is expected, so
  a setup error (a typo, an unknown target) is a crash of the case, not a pass.
  For an ``instance`` call the declared class must exist, the instance must be
  of that class and the member must exist (static lookup) before the handler;
  only the method call or property evaluation runs inside it. Static lookup
  also decides method or property: a property's value is the result and is
  never called, even when it is callable.
* ``tolerance``: ``{rel: x}`` and/or ``{abs: x}``; a mapping keyed by output
  name overrides it for that output.
* ``units``: unit of every kwarg or adapter input and every expected output.
* ``assumed: true``: the expected value could not be confirmed from two
  sources; the case is run and reported but kept out of the score.
"""

from __future__ import annotations

import argparse
import functools
import importlib
import inspect
import math
import sys
import types
import warnings
from fractions import Fraction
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
    return isinstance(value, (int, float, np.integer, np.floating)) and not isinstance(value, bool)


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
            array = np.asarray(value["array"], dtype=object)
            if not all(_number(x) for x in array.flat):
                raise ValueError("array requires numeric elements")
            return array.astype(float)
        if "int64" in value:  # a NumPy integer input
            if type(value["int64"]) is not int:
                raise ValueError("int64 requires an integer")
            return np.int64(value["int64"])
        if "float64" in value:
            if not _number(value["float64"]):
                raise ValueError("float64 requires a number")
            return np.float64(value["float64"])
        if "linspace" in value:
            start, stop, num = value["linspace"]
            if not (_number(start) and _number(stop) and type(num) is int):
                raise ValueError("linspace requires numeric endpoints and an integer count")
            return np.linspace(float(start), float(stop), num)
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
# Adapters: cases that need more than one call
# ---------------------------------------------------------------------------
ADAPTERS: dict[str, tuple[Callable[[dict], dict], dict]] = {}


def adapter(name: str, units: dict[str, str]):
    def register(fn):
        ADAPTERS[name] = (fn, units)
        return fn
    return register


_BOG_UNITS = {
    "fuel": "-", "distance_nm": "nmi", "speed_kn": "kn", "shaft_power_kw": "kW",
    "heat_flux_w_per_m2": "W/m2", "ullage_fraction": "-", "length_to_diameter": "-",
    "required_fuel_mass_kg": "kg", "bog_lost_kg": "kg",
}


@adapter("lost_bog_balance", _BOG_UNITS)
def _lost_bog_balance(inp: dict) -> dict:
    """Return required mass and boil-off lost over the voyage, both in kg."""
    from digitalmodel.alt_fuel_ship_sizing import lh2_fuel_chain as fc

    for key, value in inp.items():
        if key != "fuel" and not _number(value):
            raise ValueError(f"{key} requires a number")
    fuel = fc.fuel_preset(inp["fuel"])
    tank = fc.TankParameters(ullage_fraction=inp["ullage_fraction"],
                             length_to_diameter=inp["length_to_diameter"],
                             insulation_heat_flux_w_per_m2=inp["heat_flux_w_per_m2"],
                             bog_handling="lost")
    r = fc.size_fuel_chain(inp["distance_nm"], inp["speed_kn"], inp["shaft_power_kw"], 0.0,
                           1.0, 1.0, tank, fuel, fuel_margin_fraction=0.0)
    # Positive heat flux, tank area and voyage time imply positive loss.
    if not 0 < r.bog_lost_kg < r.required_fuel_mass_kg < math.inf:
        raise ValueError("invalid fuel mass or boil-off loss")
    return {"required_fuel_mass_kg": r.required_fuel_mass_kg, "bog_lost_kg": r.bog_lost_kg}


# ---------------------------------------------------------------------------
# Comparison and reporting
# ---------------------------------------------------------------------------
def _within(actual: Any, expected: Any, tol: dict) -> tuple[bool, float | None]:
    if isinstance(expected, (bool, str)) or expected is None:
        return type(actual) is type(expected) and actual == expected, None
    if not all(_number(x) and -math.inf < x < math.inf for x in (actual, expected)):
        return False, None
    if not isinstance(tol, dict) or not tol or not tol.keys() <= {"rel", "abs"}:
        return False, None
    if not all(_number(x) and 0 <= x < math.inf for x in tol.values()):
        return False, None

    # Compare the decimal values written in the case, including exact limits.
    # Casting all results to float loses integer differences beyond 2**53.
    a, e = Fraction(str(actual)), Fraction(str(expected))
    error = abs(a - e)
    try:
        rel = float(error / abs(e)) if e else (math.inf if error else 0.0)
    except OverflowError:  # Only the displayed error needs to fit in a float.
        rel = math.inf
    limit = max(Fraction(str(tol.get("abs", 0))), abs(e) * Fraction(str(tol.get("rel", 0))))
    return error <= limit, rel


def _tolerance_for(case: dict, name: str) -> dict:
    tol = case.get("tolerance", {"rel": 1e-6})
    if name in tol and name not in ("rel", "abs"):
        if not isinstance(tol[name], dict):
            raise ValueError(f"tolerance for {name} requires a mapping")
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


def _prepare(case: dict, wanted: type[Exception] | None = None) -> Callable[[], Any]:
    """Build inputs and bind the call before testing for an expected refusal."""
    args = [_build(v) for v in case.get("args", [])]
    kwargs = {k: _build(v) for k, v in case.get("kwargs", {}).items()}
    if "instance" in case:
        module, _, attr = case["call"].partition(":")
        owner_name, _, member = attr.rpartition(".")
        if not owner_name:
            raise ValueError(f"instance call {case['call']!r} must be 'module:Class.member'")
        owner = _resolve(f"{module}:{owner_name}")  # the declared class must exist
        instance = _build(case["instance"])
        if not (isinstance(owner, type) and isinstance(instance, owner)):
            raise ValueError(f"instance {type(instance).__name__!r} is not a {module}:{owner_name}")
        # isroutine also matches arbitrary non-data descriptors. Reading
        # one may return a callable which is itself the result.
        found = inspect.getattr_static(instance, member)
        methods = (types.FunctionType, types.MethodType, types.BuiltinMethodType,
                   types.MethodDescriptorType, types.ClassMethodDescriptorType,
                   types.WrapperDescriptorType, staticmethod, classmethod)
        if not isinstance(found, methods):
            if args or kwargs:
                raise ValueError("an attribute read takes no arguments")
            return functools.partial(getattr, instance, member)
        target = getattr(instance, member)
    else:
        target = _resolve(case["call"])
    if not callable(target):
        raise ValueError(f"{case['call']} is not callable")
    # Only a refusal that accepts TypeError can credit a binding error.
    # Some builtins, such as math.log, expose no signature.
    if wanted is not None and issubclass(TypeError, wanted):
        inspect.signature(target).bind(*args, **kwargs)
    return functools.partial(target, *args, **kwargs)


def _call(case: dict) -> Any:
    return _prepare(case)()


def _run_refusal(case: dict) -> dict:
    """A case whose expected result is a refusal: ``expected: {raises: ValueError}``.

    It passes only when the operation under test raises that exception class
    (or a subclass). Inputs are built and the target resolved *before* the
    handler, so a setup error (a typo in an enum value, a bad constructor
    argument, a missing module) is a crash of the case, never a pass. A
    returned value, or another exception from the operation, fails; the
    returned value is formatted outside the handler.
    """
    expected = case["expected"]["raises"]
    wanted = getattr(__import__("builtins"), expected)
    prepared = _prepare(case, wanted)  # setup errors propagate: not a refusal
    returned, value = False, None
    try:
        value = prepared()
        returned = True
    except wanted:
        actual, ok = expected, True
    except Exception as exc:  # another exception is not the refusal asked for
        actual, ok = f"{type(exc).__name__}: {exc}", False
    if returned:
        actual = f"returned {_fmt(_extract(value, case.get('outputs', {}).get('raises', '')))}"
        ok = False
    row = {"output": "raises", "expected": expected, "actual": actual, "rel_error": None, "passes": ok}
    return {"id": case["id"], "passes": ok, "rows": [row]}


def run_case(case: dict) -> dict:
    """Run one case; return its outputs, comparison rows and verdict."""
    expected = case["expected"]
    if not isinstance(expected, dict) or not expected or ("raises" in expected and len(expected) > 1):
        raise ValueError("expected must specify outputs or a single refusal")
    _check_units(case)
    for key in ("args", "kwargs", "inputs", "expected", "instance"):
        _no_numeric_strings(case.get(key), key)
    if "raises" in case["expected"]:
        return _run_refusal(case)
    if "adapter" in case:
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
    return {"id": case["id"], "passes": all(r["passes"] for r in rows), "rows": rows}


def load_cases(path: Path = DEFAULT_CASES) -> list[dict]:
    data = yaml.safe_load(path.read_text(encoding="utf-8"))
    cases = data["cases"]
    if not cases:
        raise ValueError("no benchmark cases")
    if any(type(c.get("assumed", False)) is not bool for c in cases):
        raise ValueError("assumed must be a boolean")
    ids = [c["id"] for c in cases]
    duplicates = {i for i in ids if ids.count(i) > 1}
    if duplicates:
        raise ValueError(f"duplicate case ids: {sorted(duplicates)}")
    return cases


def run(cases: list[dict]) -> list[dict]:
    results = []
    for case in cases:
        try:
            with warnings.catch_warnings():
                warnings.simplefilter("ignore")  # range and standalone-citation notices
                results.append(run_case(case))
        except Exception as exc:  # a crash is a failing case, reported with its error
            results.append({"id": case["id"], "passes": False, "rows": [],
                            "error": f"{type(exc).__name__}: {exc}"})
    return results


def _fmt(value: Any) -> str:
    if isinstance(value, float):
        return f"{value:.6g}"
    return str(value)


def scored(results: list[dict], cases: list[dict]) -> list[dict]:
    """Results that count: a case marked ``assumed`` is reported but not scored."""
    assumed = {c["id"] for c in cases if c.get("assumed") is True}
    return [r for r in results if r["id"] not in assumed]


def report(results: list[dict], out=sys.stdout, cases: list[dict] | None = None) -> int:
    assumed = {c["id"] for c in (cases or []) if c.get("assumed") is True}
    counted = [r for r in results if r["id"] not in assumed]
    if any(type(r["passes"]) is not bool for r in results):
        raise ValueError("case verdicts must be boolean")
    passed = sum(r["passes"] for r in counted)
    for r in results:
        tag = "PASS" if r["passes"] else "FAIL"
        if r["id"] in assumed:
            tag = "ASSUMED-" + tag
        if "error" in r:
            print(f"{tag}  {r['id']}: {r['error']}", file=out)
            continue
        worst = max((row["rel_error"] or 0.0 for row in r["rows"]), default=0.0)
        print(f"{tag}  {r['id']}  max rel error {worst:.2e}", file=out)
        for row in r["rows"]:
            if not row["passes"]:
                print(f"        {row['output']}: expected {_fmt(row['expected'])}, "
                      f"got {_fmt(row['actual'])}", file=out)
    print(f"\n{passed}/{len(counted)} cases pass", file=out)
    if assumed:
        print(f"{len(assumed)} assumed cases reported, not scored", file=out)
    return passed


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--cases", type=Path, default=DEFAULT_CASES)
    parser.add_argument("--id", action="append", help="run only these case ids")
    parser.add_argument("--strict", action="store_true", help="exit 1 if any case fails")
    args = parser.parse_args(argv)
    cases = load_cases(args.cases)
    if args.id:
        requested = set(args.id)
        missing = requested.difference(c["id"] for c in cases)
        if missing:
            parser.error(f"unknown case ids: {sorted(missing)}")
        cases = [c for c in cases if c["id"] in requested]
    results = run(cases)
    passed = report(results, cases=cases)
    return 1 if args.strict and passed < len(scored(results, cases)) else 0


if __name__ == "__main__":
    sys.exit(main())
