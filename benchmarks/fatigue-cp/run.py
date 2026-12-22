"""Scored benchmark for fatigue and corrosion protection (fatigue-cp).

Runs every case in ``cases.yaml`` through the public digitalmodel API and
prints, per case, PASS / FAIL / ERROR with the computed value, the expected
value and the relative error. The last line is the score.

    python benchmarks/fatigue-cp/run.py            # all cases
    python benchmarks/fatigue-cp/run.py -k scf     # cases whose id contains "scf"
    python benchmarks/fatigue-cp/run.py --strict   # exit 1 on any non-PASS case

Case format (see README.md):

* ``module`` and ``function`` name a public callable.
* ``inputs`` maps keyword arguments to ``{value, unit}``. A value may be a
  plain YAML scalar or list, or one of the tagged builders below.
* ``output`` is a Python expression on the result ``r`` (default ``r``).
* ``expected`` is ``{value, unit}``; ``tolerance`` is ``{rel}`` or ``{abs}``.
* ``known_gap`` names the GitHub issue of a confirmed discrepancy. The case
  is still run and scored; the pytest wrapper marks it strict-xfail.

Tagged builders: ``{$obj: "pkg.mod:Class", kwargs: {...}}``,
``{$enum: "pkg.mod:Enum.MEMBER"}``, ``{$df: {column: [...]}}``,
``{$array: [...]}``, ``{$linspace: [start, stop, num]}``,
``{$call: "pkg.mod:func", kwargs: {...}, output: "expr on r"}``.
"""

from __future__ import annotations

import argparse
import importlib
import logging
import math
import sys
import warnings
from dataclasses import dataclass
from pathlib import Path
from typing import Any

import yaml

HERE = Path(__file__).resolve().parent
CASES_FILE = HERE / "cases.yaml"


def _resolve(target: str) -> Any:
    module_name, _, attr_path = target.partition(":")
    obj: Any = importlib.import_module(module_name)
    for part in attr_path.split("."):
        obj = getattr(obj, part)
    return obj


def _evaluate(expr: str, r: Any) -> Any:
    import numpy as np

    return eval(expr, {"math": math, "np": np, "__builtins__": __builtins__}, {"r": r})  # noqa: S307


def build(value: Any) -> Any:
    """Turn a YAML input value into the Python object the API takes."""
    if isinstance(value, list):
        return [build(v) for v in value]
    if not isinstance(value, dict):
        return value
    if "$obj" in value:
        cls = _resolve(value["$obj"])
        return cls(**{k: build(v) for k, v in value.get("kwargs", {}).items()})
    if "$enum" in value:
        return _resolve(value["$enum"])
    if "$df" in value:
        import pandas as pd

        return pd.DataFrame({k: build(v) for k, v in value["$df"].items()})
    if "$array" in value:
        import numpy as np

        return np.asarray(build(value["$array"]), dtype=float)
    if "$linspace" in value:
        import numpy as np

        start, stop, num = value["$linspace"]
        return np.linspace(float(start), float(stop), int(num))
    if "$call" in value:
        func = _resolve(value["$call"])
        result = func(**{k: build(v) for k, v in value.get("kwargs", {}).items()})
        return _evaluate(value.get("output", "r"), result)
    if "value" in value:  # {value, unit} wrapper
        return build(value["value"])
    if "$series" in value:
        import pandas as pd

        return pd.Series({k: build(v) for k, v in value["$series"].items()})
    return {k: build(v) for k, v in value.items()}


@dataclass
class Outcome:
    case_id: str
    status: str  # PASS, FAIL or ERROR
    got: Any
    expected: Any
    error: float | None  # relative error (absolute when expected is 0)
    message: str = ""
    known_gap: str | None = None


def _compare(got: Any, expected: Any, tol: dict) -> tuple[bool, float | None]:
    if isinstance(expected, (list, tuple)):
        if not isinstance(got, (list, tuple)) or len(got) != len(expected):
            try:
                got = list(got)
            except TypeError:
                return False, None
            if len(got) != len(expected):
                return False, None
        worst: float | None = 0.0
        ok_all = True
        for g, e in zip(got, expected):
            ok, err = _compare(g, e, tol)
            ok_all &= ok
            if err is None or worst is None:
                worst = None
            else:
                worst = max(worst, err)
        return ok_all, worst
    if isinstance(expected, bool) or isinstance(expected, str) or expected is None:
        if isinstance(got, str) and hasattr(got, "value"):
            got = got.value
        if hasattr(got, "value") and isinstance(expected, str) and not isinstance(got, str):
            got = got.value
        return got == expected, None
    got_f = float(got)
    exp_f = float(expected)
    if math.isinf(exp_f):
        return got_f == exp_f, 0.0 if got_f == exp_f else math.inf
    abs_err = abs(got_f - exp_f)
    rel_err = abs_err / abs(exp_f) if exp_f != 0 else abs_err
    if "abs" in tol:
        ok = abs_err <= float(tol["abs"])
    else:
        ok = rel_err <= float(tol.get("rel", 1e-6))
    return ok, rel_err


def run_case(case: dict) -> Outcome:
    expected = build(case["expected"])
    try:
        func = _resolve(f"{case['module']}:{case['function']}")
        kwargs = {k: build(v) for k, v in (case.get("inputs") or {}).items()}
        with warnings.catch_warnings():
            warnings.simplefilter("ignore")
            result = func(**kwargs)
            got = _evaluate(case.get("output", "r"), result)
    except Exception as exc:  # a crash is a scored result, not a runner fault
        return Outcome(case["id"], "ERROR", None, expected, None,
                       f"{type(exc).__name__}: {exc}", case.get("known_gap"))
    try:
        ok, err = _compare(got, expected, case.get("tolerance", {}))
    except (TypeError, ValueError) as exc:
        return Outcome(case["id"], "ERROR", got, expected, None,
                       f"compare: {exc}", case.get("known_gap"))
    return Outcome(case["id"], "PASS" if ok else "FAIL", got, expected, err,
                   known_gap=case.get("known_gap"))


def load_cases(path: Path = CASES_FILE) -> list[dict]:
    data = yaml.safe_load(path.read_text(encoding="utf-8"))
    cases = data["cases"]
    ids = [c["id"] for c in cases]
    duplicates = {i for i in ids if ids.count(i) > 1}
    if duplicates:
        raise ValueError(f"duplicate case ids: {sorted(duplicates)}")
    return cases


def _fmt(value: Any) -> str:
    if isinstance(value, float):
        return f"{value:.6g}"
    if isinstance(value, (list, tuple)):
        return "[" + ", ".join(_fmt(v) for v in value) + "]"
    text = str(value)
    return text if len(text) <= 40 else text[:37] + "..."


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("-k", default="", help="run only case ids containing this text")
    parser.add_argument("--strict", action="store_true", help="exit 1 on any non-PASS case")
    args = parser.parse_args(argv)
    logging.disable(logging.INFO)  # module INFO banners would interleave with the results

    cases = [c for c in load_cases() if args.k in c["id"]]
    outcomes = [run_case(c) for c in cases]
    width = max((len(o.case_id) for o in outcomes), default=10)
    for o in outcomes:
        err = "" if o.error is None else f"err={o.error:.2e}"
        gap = f"  known gap {o.known_gap}" if o.known_gap else ""
        line = f"{o.status:5} {o.case_id:<{width}}  got={_fmt(o.got)}  expected={_fmt(o.expected)}  {err}{gap}"
        if o.message:
            line += f"  {o.message}"
        print(line)
    passed = sum(o.status == "PASS" for o in outcomes)
    print(f"SCORE fatigue-cp: {passed}/{len(outcomes)} PASS, "
          f"{sum(o.status == 'FAIL' for o in outcomes)} FAIL, "
          f"{sum(o.status == 'ERROR' for o in outcomes)} ERROR")
    return 1 if args.strict and passed != len(outcomes) else 0


if __name__ == "__main__":
    sys.exit(main())
