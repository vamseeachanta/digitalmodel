"""Run the process piping, thermal and water pipelines benchmark.

Every case in ``cases.yaml`` goes through the public API of its module. The
script prints one line per case (PASS, FAIL or ASSUMED, worst error against
tolerance) and a pass count over the scored cases.

Usage::

    python benchmarks/process_thermal/run.py [--cases PATH] [--id CASE_ID ...]

Exit status is 0 when the run completes, whatever the pass count: a failing
case is a finding to report, not a broken benchmark. ``--strict`` exits 1 when
any scored case fails.

Case format (the format of benchmarks/hydrodynamics/run.py; see cases.yaml):

* ``call``: ``"package.module:function"`` or ``"package.module:Class.method"``.
* ``instance``: constructor spec for a method or property call.
* ``args`` / ``kwargs``: inputs. A value ``{new: "module:Callable", args, kwargs}``
  calls a class or function and passes the result; ``{const: "module:NAME"}``
  reads a module constant; ``{attr: NAME, of: SPEC}`` is an attribute (for
  example a bound method) of a built object; ``{array: [...]}`` is a numpy array;
  ``{linspace: [start, stop, num]}`` is ``numpy.linspace``; ``{int64: N}`` is a
  ``numpy.int64`` scalar (the unusual-input cases).
* ``adapter``: name of an adapter below, for cases whose inputs need more than
  one call or whose expected result is a refusal; it takes ``inputs`` and
  returns a dict of outputs.
* ``outputs``: output name -> path into the result. Path steps are separated
  by ``.``; a step is an attribute, a mapping key or an integer index. An
  empty path is the result itself.
* ``expected``: output name -> expected value (number, string, bool or null).
* ``tolerance``: ``{rel: x}`` and/or ``{abs: x}``; a mapping keyed by output
  name overrides it for that output.
* ``units``: unit of every kwarg or adapter input and every expected output.
* ``inputs.refuses`` (refusal adapter): the exception, error text, input and a
  valid value for that input; see ``_refusal``.
* ``assumed``: reason the expected value could not be confirmed from two
  sources. The case runs and is printed, but it is left out of the score.
"""

from __future__ import annotations

import argparse
import copy
import importlib
import inspect
import math
import re
import sys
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


class _Built:
    """An input already built (outside the refusal handler); ``_build`` returns it."""

    def __init__(self, value: Any) -> None:
        self.value = value

    def __deepcopy__(self, memo: dict) -> "_Built":
        return self


def _build(value: Any) -> Any:
    if isinstance(value, _Built):
        return value.value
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
        if "int64" in value:
            n = value["int64"]
            if isinstance(n, bool) or not isinstance(n, (int, np.integer)):
                raise ValueError("int64 requires an integer")
            return np.int64(n)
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
# Adapters
# ---------------------------------------------------------------------------
ADAPTERS: dict[str, tuple[Callable[[dict], dict], dict]] = {}


def adapter(name: str, units: dict[str, str]):
    def register(fn):
        ADAPTERS[name] = (fn, units)
        return fn
    return register


#: Exceptions that count as the module refusing an input, when a case gives no
#: ``refuses`` rule (the cases that expect the call to succeed).
REFUSALS = (ValueError, TypeError, KeyError)

_EXCEPTIONS = {"ValueError": ValueError, "TypeError": TypeError, "KeyError": KeyError}


class CaseError(Exception):
    """The case itself is broken (bad signature, invalid control inputs)."""


class _AnySignature:
    """Stands in for a builtin without a signature (math.hypot): binds anything."""

    def bind(self, *args: Any, **kwargs: Any) -> None:
        return None


def _signature(func: Callable) -> Any:
    try:
        return inspect.signature(func)
    except ValueError:  # some builtins publish no signature
        return _AnySignature()


def _check_binding(spec: Any, func: Callable | None = None, kwargs: dict | None = None) -> None:
    """Bind every ``new`` constructor in ``spec`` (and ``func`` to ``kwargs``).

    A misspelt or missing argument raises :class:`CaseError` here, before any
    call, so it can never be mistaken for the module refusing an input.
    """
    if func is not None:
        try:
            _signature(func).bind(**(kwargs or {}))
        except TypeError as exc:
            raise CaseError(f"{getattr(func, '__qualname__', func)}: {exc}") from None
    if isinstance(spec, dict):
        if "new" in spec:
            factory = _resolve(spec["new"])
            try:
                _signature(factory).bind(*spec.get("args", []), **spec.get("kwargs", {}))
            except TypeError as exc:
                raise CaseError(f"{spec['new']}: {exc}") from None
        for value in spec.values():
            _check_binding(value)
    elif isinstance(spec, list):
        for value in spec:
            _check_binding(value)


def _get(spec: dict, path: str) -> Any:
    node: Any = spec
    for step in path.split("."):
        if not isinstance(node, dict) or step not in node:
            raise CaseError(f"{path!r} is not an input of the case")
        node = node[step]
    return node


def _replace(spec: dict, path: str, value: Any) -> dict:
    """Copy of ``spec`` with the input at dotted ``path`` set to ``value``."""
    _get(spec, path)  # the input must exist
    spec = copy.deepcopy(spec)
    *parents, leaf = path.split(".")
    node = spec
    for step in parents:
        node = node[step]
    node[leaf] = value
    return spec


def _fixture(what: str, make: Callable[[], Any]) -> Any:
    """Run ``make``; any exception is a broken case, never a refusal."""
    try:
        return make()
    except CaseError:
        raise
    except Exception as exc:
        raise CaseError(f"{what} raised {type(exc).__name__}: {exc}") from None


def _rule_matches(exc: BaseException, rule: dict) -> bool:
    raises = rule["raises"]
    names = [raises] if isinstance(raises, str) else list(raises)
    types = tuple(_EXCEPTIONS[n] for n in names)
    return isinstance(exc, types) and re.search(rule["match"], str(exc)) is not None


def _build_kwargs(spec: dict, what: str) -> dict:
    return _fixture(what, lambda: {k: _build(v) for k, v in spec.items()})


@adapter("refusal", {"call": "-", "kwargs": "-", "refused": "-"})
def _refusal(inp: dict) -> dict:
    """Call ``inputs.call`` with ``inputs.kwargs``; report whether it refused.

    A case that expects a refusal names it in ``inputs.refuses``:

    * ``raises``: exception name, or list of names (ValueError, TypeError, KeyError);
    * ``match``: regular expression the error text must contain;
    * ``input``: dotted path in ``kwargs`` to the input that must be refused;
    * ``valid``: a valid value for that input;
    * ``by`` (optional): dotted path in ``kwargs`` to a ``new`` constructor that
      holds the input and is the validator meant to refuse it. Without ``by``
      the validator is the called function.

    The signatures of the function and of every constructor are bound first.
    The call is then run once with ``valid`` in place of the bad input (the
    control) and must succeed, so every other input is shown to be valid.
    Next the bad value itself is built (``{int64: ...}`` and the like), and then
    every argument of the validator, all outside the refusal handler: an
    exception there is a broken case (``refused: None``), never a refusal, even
    when its text matches. Only the validator call runs inside the handler, and
    only an exception of a listed type whose text matches counts as a refusal;
    anything else gives ``refused: None`` (a FAIL) with the reason in
    ``result``. When ``by`` names a constructor that accepts the bad value,
    the function is then called with the object it built.

    Without ``refuses`` (cases that expect a result) every input is built
    outside the handler and a ValueError, TypeError or KeyError from the call
    is reported as ``refused: True``.
    ``result`` is the return value when it did not refuse, else the error text.
    """
    func = _resolve(inp["call"])
    spec = inp.get("kwargs", {})
    rule = inp.get("refuses")
    by = rule.get("by") if rule else None
    try:
        _check_binding(spec, func, spec)
        if rule:
            control = _replace(spec, rule["input"], rule["valid"])
            try:
                func(**{k: _build(v) for k, v in control.items()})
            except Exception as exc:
                raise CaseError(f"control call with {rule['input']} = {rule['valid']!r} "
                                f"raised {type(exc).__name__}: {exc}") from None
            bad_spec = _get(spec, rule["input"])
            bad_value = _fixture(f"building {rule['input']} = {bad_spec!r}",
                                 lambda: _build(bad_spec))
            spec = _replace(spec, rule["input"], _Built(bad_value))
        if by is None:
            built = _build_kwargs(spec, "building the arguments of the called function")
            validator: Callable[[], Any] = lambda: func(**built)
        else:
            node = _get(spec, by) if rule["input"].startswith(by + ".") else None
            if not (isinstance(node, dict) and "new" in node):
                raise CaseError(f"refuses.by {by!r} is not a constructor holding "
                                f"{rule['input']!r}")
            factory = _resolve(node["new"])
            t_args = _fixture(f"building the arguments of {node['new']}",
                              lambda: [_build(v) for v in node.get("args", [])])
            t_kwargs = _build_kwargs(node.get("kwargs", {}),
                                     f"building the arguments of {node['new']}")
            validator = lambda: factory(*t_args, **t_kwargs)
    except CaseError as exc:
        return {"refused": None, "result": f"case error: {exc}"}
    try:
        result = validator()
    except Exception as exc:
        text = f"{type(exc).__name__}: {exc}"
        if rule is None and isinstance(exc, REFUSALS):
            return {"refused": True, "result": text}
        if rule is not None and _rule_matches(exc, rule):
            return {"refused": True, "result": text}
        return {"refused": None, "result": f"not the expected refusal: {text}"}
    if by is not None:  # the targeted constructor accepted the bad value
        try:
            built = _build_kwargs(_replace(spec, by, _Built(result)),
                                  "building the arguments of the called function")
            result = func(**built)
        except CaseError as exc:
            return {"refused": None, "result": f"case error: {exc}"}
        except Exception as exc:
            return {"refused": None, "result": f"refused by the function, not by "
                                               f"{node['new']}: {type(exc).__name__}: {exc}"}
    if "output" in inp:
        result = _extract(result, inp["output"])
    return {"refused": False, "result": result}


# ---------------------------------------------------------------------------
# Comparison and reporting
# ---------------------------------------------------------------------------
def _within(actual: Any, expected: Any, tol: dict) -> tuple[bool, float | None]:
    if isinstance(actual, np.generic):
        actual = actual.item()
    if isinstance(expected, (bool, str)) or expected is None:
        return type(actual) is type(expected) and actual == expected, None
    if any(type(v) not in (int, float) for v in (actual, expected, *tol.values())):
        return False, None
    if any(isinstance(v, float) and not math.isfinite(v)
           for v in (actual, expected, *tol.values())):
        return False, math.inf
    if any(v < 0 for v in tol.values()):
        return False, None
    # Exact subtraction preserves int64 differences and avoids float overflow.
    error = abs(Fraction(actual) - Fraction(expected))
    rel = error / abs(Fraction(expected)) if expected else (math.inf if error else 0)
    rel = float(rel) if rel <= sys.float_info.max else math.inf
    ok = error <= tol.get("abs", -1) or rel <= tol.get("rel", -1)
    return ok, rel


def _tolerance_for(case: dict, name: str) -> dict:
    tol = case.get("tolerance", {"rel": 1e-6})
    if name in tol and isinstance(tol[name], dict):
        return tol[name]
    return {k: v for k, v in tol.items() if k in ("rel", "abs")}


def _check_units(case: dict) -> None:
    units = case.get("units") or {}
    keys = set(case.get("expected", {}))
    if "adapter" in case:
        keys |= set(case.get("inputs", {})) - {"output", "refuses"}
        _, declared = ADAPTERS[case["adapter"]]
        for key in keys:
            if key in units and key in declared and units[key] != declared[key]:
                raise ValueError(f"unit of {key!r} is {units[key]!r}; adapter takes {declared[key]!r}")
        if case["adapter"] == "refusal":
            keys |= set(case.get("inputs", {}).get("kwargs", {}))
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
    if not case["expected"]:
        raise ValueError("empty expected outputs")
    target = case["inputs"]["call"] if "adapter" in case else case["call"]
    if case.get("function", target) != target:
        raise ValueError("documented function differs from call")
    _check_units(case)
    for key in ("args", "kwargs", "inputs", "expected", "instance"):
        _no_numeric_strings(case.get(key), key)
    if "adapter" in case:
        fn, _ = ADAPTERS[case["adapter"]]
        inputs = case["inputs"]
        if not isinstance(case["expected"].get("refused"), bool):
            raise ValueError("refusal cases require a boolean refused expectation")
        if case["expected"]["refused"]:
            rule = inputs.get("refuses")
            if not rule or not rule.get("match", "").strip():
                raise ValueError("expected refusal needs a rule with a nonempty match")
        result = fn(dict(inputs))
        outputs = {name: result[name] for name in case["expected"]}
        detail = result.get("result")
    else:
        detail = None
        if "instance" in case:
            cls, _, member = target.rpartition(".")
            instance = _build(case["instance"])
            if not isinstance(instance, _resolve(cls)):
                raise ValueError(f"instance does not match {cls}")
            obj = getattr(instance, member)
            if not callable(obj) and (case.get("args") or case.get("kwargs")):
                raise ValueError(f"property {target} takes no arguments")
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
    out = {"id": case["id"], "passes": all(r["passes"] for r in rows), "rows": rows,
           "assumed": bool(case.get("assumed"))}
    if detail is not None:
        out["detail"] = detail
    return out


def load_cases(path: Path = DEFAULT_CASES) -> list[dict]:
    data = yaml.safe_load(path.read_text(encoding="utf-8"))
    cases = data["cases"]
    if not cases:
        raise ValueError("empty benchmark")
    for case in cases:
        if "assumed" in case:
            reason = case["assumed"]
            if not isinstance(reason, str) or not reason.strip():
                raise ValueError(f"{case['id']}: assumed requires a reason")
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
                            "assumed": bool(case.get("assumed")),
                            "error": f"{type(exc).__name__}: {exc}"})
    return results


def _fmt(value: Any) -> str:
    if isinstance(value, float):
        return f"{value:.6g}"
    return str(value)


def report(results: list[dict], out=sys.stdout) -> int:
    """Print every case and the score; return the number of scored cases passing."""
    scored = [r for r in results if not r["assumed"]]
    passed = sum(r["passes"] for r in scored)
    for r in results:
        tag = "ASSUMED" if r["assumed"] else ("PASS" if r["passes"] else "FAIL")
        if "error" in r:
            print(f"{tag}  {r['id']}: {r['error']}", file=out)
            continue
        worst = max((row["rel_error"] or 0.0 for row in r["rows"]), default=0.0)
        print(f"{tag}  {r['id']}  max rel error {worst:.2e}", file=out)
        for row in r["rows"]:
            if not row["passes"]:
                print(f"        {row['output']}: expected {_fmt(row['expected'])}, "
                      f"got {_fmt(row['actual'])}", file=out)
        if not r["passes"] and "detail" in r:
            print(f"        returned: {_fmt(r['detail'])}", file=out)
    assumed = len(results) - len(scored)
    print(f"\n{passed}/{len(scored)} cases pass ({assumed} assumed, not scored)", file=out)
    return passed


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--cases", type=Path, default=DEFAULT_CASES)
    parser.add_argument("--id", action="append", help="run only these case ids")
    parser.add_argument("--strict", action="store_true", help="exit 1 if any scored case fails")
    args = parser.parse_args(argv)
    cases = load_cases(args.cases)
    if args.id:
        requested = set(args.id)
        unknown = requested - {c["id"] for c in cases}
        if unknown:
            parser.error(f"unknown case ids: {sorted(unknown)}")
        cases = [c for c in cases if c["id"] in requested]
    results = run(cases)
    passed = report(results)
    scored = sum(not r["assumed"] for r in results)
    return 1 if args.strict and passed < scored else 0


if __name__ == "__main__":
    sys.exit(main())
