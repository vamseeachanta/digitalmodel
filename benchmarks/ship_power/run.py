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
import warnings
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
        if "int64" in value:  # a NumPy integer input
            return np.int64(value["int64"])
        if "float64" in value:
            return np.float64(value["float64"])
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
    """Fuel chain with vented BOG; returns the required mass and its mass balance.

    The balance is required - (burn + BOG generated over the voyage by the tank
    sized for the required mass), evaluated with the module's own cylinder and
    boil-off functions; it is zero at the fixed point.
    """
    from digitalmodel.alt_fuel_ship_sizing import lh2_fuel_chain as fc

    fuel = fc.fuel_preset(inp["fuel"])
    tank = fc.TankParameters(ullage_fraction=inp["ullage_fraction"],
                             length_to_diameter=inp["length_to_diameter"],
                             insulation_heat_flux_w_per_m2=inp["heat_flux_w_per_m2"],
                             bog_handling="lost")
    r = fc.size_fuel_chain(inp["distance_nm"], inp["speed_kn"], inp["shaft_power_kw"], 0.0,
                           1.0, 1.0, tank, fuel, fuel_margin_fraction=0.0)
    return {"required_fuel_mass_kg": r.required_fuel_mass_kg, "bog_lost_kg": r.bog_lost_kg}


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


def _prepare(case: dict) -> tuple[Any, str | None, list, dict]:
    """Resolve the target and build every input; nothing under test runs here.

    Returns ``(target, member, args, kwargs)``. For a function call ``target``
    is the resolved callable and ``member`` is None; for an ``instance`` case
    ``target`` is the built instance and ``member`` is ``(name, is_method)``
    from static lookup. The member is read only in :func:`_invoke` (a property
    getter is under test); a method is then called, a property value is not.
    """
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
        # Static lookup: finds the member without running a property getter,
        # so a missing member is a setup crash, not a refusal pass. It also
        # decides here, before anything runs, whether the member is a method
        # (called) or a property/attribute (its value is the result, never
        # called, even when that value is itself callable).
        found = inspect.getattr_static(instance, member)
        is_method = inspect.isroutine(found) and not isinstance(found, functools.cached_property)
        return instance, (member, is_method), args, kwargs
    return _resolve(case["call"]), None, args, kwargs


def _invoke(target: Any, member: tuple[str, bool] | None, args: list, kwargs: dict) -> Any:
    if member is None:
        return target(*args, **kwargs) if callable(target) else target
    name, is_method = member
    value = getattr(target, name)  # a property getter runs here
    return value(*args, **kwargs) if is_method else value


def _call(case: dict) -> Any:
    return _invoke(*_prepare(case))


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
    prepared = _prepare(case)  # setup errors propagate: not a refusal
    returned, value = False, None
    try:
        value = _invoke(*prepared)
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
    assumed = {c["id"] for c in cases if c.get("assumed")}
    return [r for r in results if r["id"] not in assumed]


def report(results: list[dict], out=sys.stdout, cases: list[dict] | None = None) -> int:
    assumed = {c["id"] for c in (cases or []) if c.get("assumed")}
    counted = [r for r in results if r["id"] not in assumed]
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
        cases = [c for c in cases if c["id"] in set(args.id)]
    results = run(cases)
    passed = report(results, cases=cases)
    return 1 if args.strict and passed < len(scored(results, cases)) else 0


if __name__ == "__main__":
    sys.exit(main())
