"""Run the wind benchmark (air density, profiles, gusts, loads, vortex shedding, turbines, cost).

Every case in ``cases.yaml`` goes through the public API of its module. The
script prints one line per case (PASS or FAIL, worst error against tolerance)
and a pass count.

Usage::

    python benchmarks/wind/run.py [--cases PATH] [--id CASE_ID ...]

Exit status is 0 when the run completes, whatever the pass count: a failing
case is a finding to report, not a broken benchmark. ``--strict`` exits 1 when
any scored case fails or any case (assumed or not) has a harness error, and
exits 2 when nothing was scored (an empty case list, or only assumed cases).
An ``--id`` that names no case exits 2 before anything runs, with or without
``--strict``.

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

Additions for the wind cases (the hydrodynamics format is otherwise unchanged):

* ``{np: int64, value: 8}`` is a NumPy scalar of that type (unusual-input cases);
  ``{item: KEY, of: SPEC}`` is ``SPEC[KEY]`` (a register entry). ``.nan`` in
  YAML is a float NaN.
* ``raises: ValueError`` in place of ``expected``: the case passes when the call
  raises that exception or a subclass, and fails when it returns.
* ``timeout_s``: the case runs in a child Python process (``run.py --child``,
  no ``fork`` needed) and fails if it gives no result within that time (a call
  that never returns is a finding too). A child that ends without a result is
  reported as a harness error (``harness_error: True``), not as a case failure.
  So is a case whose callable or inputs cannot be built (``HarnessError``):
  the callable and every input are built before the call, and only the call
  itself can raise the expected exception of a ``raises`` case. Invalid
  case metadata and output paths are harness errors as well.
* ``assumed: true``: the expected value could not be confirmed from two sources.
  The case runs and is reported, but it is kept out of the pass count.
"""

from __future__ import annotations

import argparse
import importlib
import inspect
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
        if "np" in value:
            return getattr(np, value["np"])(value["value"])
        if "item" in value:
            return _build(value["of"])[value["item"]]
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
    if isinstance(obj, dict):
        return obj[step]
    return getattr(obj, step)


def _extract(result: Any, path: str) -> Any:
    value = result
    if path != "":
        for step in path.split("."):
            if not step:
                raise ValueError(f"empty step in output path {path!r}")
            value = _step(value, step)
    value = getattr(value, "value", value)  # enums report their value
    if isinstance(value, np.ndarray) and value.size == 1:
        value = value.reshape(-1)[0]
    if isinstance(value, np.generic):
        value = value.item()
    return value


# ---------------------------------------------------------------------------
# Adapters: cases that need more than one call (none so far; every wind case
# is a single call through _build). Kept so the case format matches the
# hydrodynamics benchmark.
# ---------------------------------------------------------------------------
ADAPTERS: dict[str, tuple[Callable[[dict], dict], dict]] = {}


# ---------------------------------------------------------------------------
# Comparison and reporting
# ---------------------------------------------------------------------------
def _within(actual: Any, expected: Any, tol: dict) -> tuple[bool, float | None]:
    if isinstance(expected, (bool, str)) or expected is None:
        return type(actual) is type(expected) and actual == expected, None
    if actual is None or isinstance(actual, (str, bool)):
        return False, None
    if not math.isfinite(actual):
        return False, math.inf
    error = actual - expected
    if not error and actual != expected:
        # Mixed float/int subtraction can round distinct integers together above 2**53.
        error = int(actual) - int(expected)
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
    units = case.get("units", {})
    if not isinstance(units, dict) or any(not isinstance(u, str) or not u.strip() for u in units.values()):
        raise ValueError("units must map names to nonempty unit strings")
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


def _exception_type(name: str) -> type:
    import builtins

    exc = getattr(builtins, name, None)
    if not (isinstance(exc, type) and issubclass(exc, Exception)):
        raise ValueError(f"raises: {name!r} is not a built-in exception")
    return exc


def run_case(case: dict) -> dict:
    """Run one case; return its outputs, comparison rows and verdict."""
    if "timeout_s" in case:
        timeout = case["timeout_s"]
        if not _finite_number(timeout) or timeout <= 0:
            raise HarnessError("timeout_s must be finite and positive")
        return _run_with_timeout(case)
    return _run_case(case)


class HarnessError(RuntimeError):
    """The benchmark harness, not the code under test, failed to run a case."""


def _error_result(case: dict, exc: Exception) -> dict:
    """Result for an exception; a HarnessError is flagged, not counted as a case finding."""
    result = {"id": case["id"], "passes": False, "rows": [],
              "error": f"{type(exc).__name__}: {exc}"}
    if isinstance(exc, HarnessError):
        result["harness_error"] = True
    return result


def _child_main() -> int:
    """Child entry point: read a pickled case on stdin, write a pickled result on stdout.

    Started with ``python run.py --child`` so that it works with any start
    method and on any platform (Windows has no ``fork``). Anything the code
    under test prints goes to stderr, so stdout carries only the result.
    """
    import pickle

    out = sys.stdout.buffer
    sys.stdout = sys.stderr
    case = pickle.loads(sys.stdin.buffer.read())
    try:
        result = _run_case(case)
    except Exception as exc:  # a crash of the call is a failing case, as in run()
        result = _error_result(case, exc)
    out.write(pickle.dumps(result))
    out.flush()
    return 0


def _run_with_timeout(case: dict) -> dict:
    """Run the case in a child Python process; a call that does not return fails.

    A child that ends without a readable result is a harness error
    (``harness_error: True``), kept apart from a timeout or a wrong value,
    which are findings about the code under test.
    """
    import pickle
    import subprocess

    timeout = float(case["timeout_s"])
    try:
        done = subprocess.run([sys.executable, str(Path(__file__).resolve()), "--child"],
                              input=pickle.dumps(case), capture_output=True, timeout=timeout,
                              cwd=str(HERE))
    except subprocess.TimeoutExpired:  # subprocess.run kills the child
        return {"id": case["id"], "passes": False, "rows": [],
                "error": f"TimeoutError: no result within {case['timeout_s']} s (the call did not return)"}
    except (OSError, OverflowError, ValueError) as exc:
        return {"id": case["id"], "passes": False, "rows": [], "harness_error": True,
                "error": f"HarnessError: child process did not start: {exc}"}
    try:
        result = pickle.loads(done.stdout) if done.returncode == 0 else None
    except Exception:  # truncated or foreign output
        result = None
    if not isinstance(result, dict):
        tail = done.stderr.decode("utf-8", "replace").strip().splitlines()[-3:]
        return {"id": case["id"], "passes": False, "rows": [], "harness_error": True,
                "error": f"HarnessError: child exited with status {done.returncode} "
                         f"without a result; {' | '.join(tail) or 'no stderr'}"}
    return result


def _finite_number(value: Any) -> bool:
    try:
        return type(value) in (int, float) and math.isfinite(value)
    except OverflowError:
        return False


def _validate_case(case: dict) -> None:
    if not isinstance(case["id"], str) or not case["id"].strip():
        raise ValueError("case id must be a nonempty string")
    if not isinstance(case.get("assumed", False), bool):
        raise ValueError("assumed must be a boolean")
    if ("raises" in case) == ("expected" in case):
        raise ValueError("give either expected or raises")
    if "expected" in case:
        if not isinstance(case["expected"], dict) or not case["expected"]:
            raise ValueError("expected must name at least one output")
        for name, value in case["expected"].items():
            if isinstance(value, (str, bool)) or value is None:
                continue
            if not _finite_number(value):
                raise ValueError(f"expected {name!r} must be finite")
            tol = _tolerance_for(case, name)
            if not tol or tol.keys() - {"abs", "rel"} or any(
                not _finite_number(v) or v < 0 for v in tol.values()
            ):
                raise ValueError(f"invalid tolerance for {name!r}")
    _check_units(case)
    for key in ("args", "kwargs", "inputs", "expected", "instance"):
        _no_numeric_strings(case.get(key), key)


def _run_case(case: dict) -> dict:
    # Only exceptions from invoke() are findings about the tested API.
    try:
        _validate_case(case)
        wanted = _exception_type(case["raises"]) if "raises" in case else None
        invoke = _prepare(case)
    except HarnessError:
        raise
    except Exception as exc:
        raise HarnessError(f"invalid case {case.get('id')!r}: {exc}") from exc

    try:
        result = invoke()
    except Exception as exc:
        if wanted is None or not isinstance(exc, wanted):
            return _error_result(case, exc)
        return {"id": case["id"], "passes": True, "rows": [
            {"output": "raises", "expected": case["raises"], "actual": type(exc).__name__,
             "rel_error": None, "passes": True}]}
    try:
        return _compare(case, result)
    except Exception as exc:
        raise HarnessError(f"cannot check outputs of {case['id']!r}: {exc}") from exc


def _compare(case: dict, result: Any) -> dict:
    if "raises" in case:
        shown = result
        paths = case.get("outputs") or {}
        if paths:
            shown = {name: _extract(result, path) for name, path in paths.items()}
        return {"id": case["id"], "passes": False, "rows": [
            {"output": "raises", "expected": case["raises"], "actual": f"returned {shown!r}",
             "rel_error": None, "passes": False}]}
    if "adapter" in case:
        outputs = {name: result[name] for name in case["expected"]}
    else:
        paths = case.get("outputs", {})
        outputs = {name: _extract(result, paths.get(name, name if paths else ""))
                   for name in case["expected"]}
    rows = []
    for name, expected in case["expected"].items():
        ok, rel = _within(outputs[name], expected, _tolerance_for(case, name))
        rows.append({"output": name, "expected": expected, "actual": outputs[name],
                     "rel_error": rel, "passes": ok})
    return {"id": case["id"], "passes": all(r["passes"] for r in rows), "rows": rows}


def _prepare(case: dict) -> Callable[[], Any]:
    """Resolve the callable and build every input; return the call, not yet made.

    Anything that fails here (an import, a constructor, a missing register
    entry, a bad attribute) is a fault of the case or the harness, not a
    result of the call under test, so it is raised as ``HarnessError``. A
    ``raises`` case can then only be credited by the call itself.
    """
    try:
        if "adapter" in case:
            fn, _ = ADAPTERS[case["adapter"]]
            inputs = dict(case["inputs"])
            return lambda: fn(inputs)
        target = case["call"]
        args = [_build(v) for v in case.get("args", [])]
        kwargs = {k: _build(v) for k, v in case.get("kwargs", {}).items()}
        if "instance" in case:
            owner, _, member = target.rpartition(".")
            obj = _build(case["instance"])
            if not isinstance(obj, _resolve(owner)):
                raise TypeError(f"instance does not match {owner!r}")
            if isinstance(getattr(type(obj), member, None), property):
                if args or kwargs:
                    raise TypeError(f"{member!r} is a property; it takes no inputs")
                return lambda: getattr(obj, member)  # reading the property is the call
            func = getattr(obj, member)
        else:
            func = _resolve(target)
        if not callable(func):
            if args or kwargs:
                raise TypeError(f"{target!r} is not callable; it takes no inputs")
            return lambda: func
        try:
            signature = inspect.signature(func)
        except (TypeError, ValueError):
            pass  # Some extension functions expose no signature.
        else:
            signature.bind(*args, **kwargs)
    except HarnessError:
        raise
    except Exception as exc:
        raise HarnessError(f"setup of case {case.get('id')!r} failed before the call: "
                           f"{type(exc).__name__}: {exc}") from exc
    return lambda: func(*args, **kwargs)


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
            result = run_case(case)
        except Exception as exc:  # a crash is a failing case, reported with its error
            result = _error_result(case, exc)
        result["assumed"] = bool(case.get("assumed"))
        results.append(result)
    return results


def _fmt(value: Any) -> str:
    if isinstance(value, float):
        return f"{value:.6g}"
    return str(value)


def report(results: list[dict], out=None) -> int:
    """Print one line per case and the pass count; return the scored pass count.

    Cases marked ``assumed`` are printed with an ASSUMED tag and left out of
    both numbers of the score.
    """
    out = sys.stdout if out is None else out
    scored = [r for r in results if not r.get("assumed")]
    passed = sum(r["passes"] for r in scored)
    for r in results:
        tag = "PASS" if r["passes"] else "FAIL"
        if r.get("harness_error"):
            tag = "HARNESS-ERROR"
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
    assumed = len(results) - len(scored)
    print(f"\n{passed}/{len(scored)} cases pass", file=out)
    if assumed:
        print(f"{assumed} assumed cases run but not scored "
              f"({sum(r['passes'] for r in results if r.get('assumed'))} of them agree)", file=out)
    return passed


def main(argv: list[str] | None = None) -> int:
    if (argv if argv is not None else sys.argv[1:]) == ["--child"]:
        return _child_main()
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--cases", type=Path, default=DEFAULT_CASES)
    parser.add_argument("--id", action="append", help="run only these case ids")
    parser.add_argument("--strict", action="store_true", help="exit 1 on a scored failure or any harness error; 2 if nothing is scored")
    args = parser.parse_args(argv)
    cases = load_cases(args.cases)
    if args.id:
        # Check every requested id before filtering, so a typo cannot drop a
        # case silently and still give a clean (or strict) pass.
        known = {c["id"] for c in cases}
        missing = [i for i in dict.fromkeys(args.id) if i not in known]
        if missing:
            print(f"unknown case id(s), nothing run: {', '.join(repr(i) for i in missing)}", file=sys.stderr)
            return 2
        cases = [c for c in cases if c["id"] in set(args.id)]
    results = run(cases)
    passed = report(results)
    scored = sum(not r.get("assumed") for r in results)
    if not args.strict:
        return 0
    if any(r.get("harness_error") for r in results):
        return 1  # assumed or not: the harness, not the module, failed
    if scored == 0:
        print("--strict: nothing scored (no case, or only assumed cases)", file=sys.stderr)
        return 2
    return 1 if passed < scored else 0


if __name__ == "__main__":
    sys.exit(main())
