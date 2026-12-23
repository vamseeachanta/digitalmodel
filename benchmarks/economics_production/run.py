"""Run the economics and production benchmark (decline, reserves, inflow, discounting, payback).

Every case in ``cases.yaml`` goes through the public API of its module. The
script prints one line per case (PASS or FAIL, worst error against tolerance)
and a pass count.

Usage::

    python benchmarks/economics_production/run.py [--cases PATH] [--id CASE_ID ...]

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
  ``{linspace: [start, stop, num]}`` is ``numpy.linspace``; ``{int64: n}`` is a
  ``numpy.int64`` and ``{float64: x}`` a ``numpy.float64`` (NumPy scalar inputs);
  ``{nan: true}`` is ``float("nan")``.
* ``adapter``: name of an adapter below, for cases whose inputs need more than
  one call (a decline history built then fitted, a production history built
  then balanced); it
  takes ``inputs`` and returns a dict of outputs.
* ``outputs``: output name -> path into the result. Path steps are separated
  by ``.``; a step is an attribute, a mapping key or an integer index. An
  empty path is the result itself.
* ``expected``: output name -> expected value (number, string, bool, null or a
  list of numbers). ``.inf`` is matched exactly. A list passes only when the
  result has the same length and every element is within tolerance, in order. The output name ``error`` expects the call to
  raise: its value is the exception class name (for example ``ValueError``),
  and a call that returns instead fails with the returned value shown.
* ``tolerance``: ``{rel: x}`` and/or ``{abs: x}``; a mapping keyed by output
  name overrides it for that output.
* ``units``: unit of every kwarg or adapter input and every expected output.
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
        if "int64" in value:
            return np.int64(value["int64"])
        if "float64" in value:
            return np.float64(value["float64"])
        if "nan" in value:
            return float("nan")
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
    if isinstance(value, (list, tuple, np.ndarray)):
        value = [v.item() if isinstance(v, np.generic) else v for v in value]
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


_FIT_UNITS = {
    "model": "-", "b": "-", "qi": "STB/d", "D": "1/d", "n_points": "-", "step_days": "d",
    "forecast_days": "d", "initial_rate": "STB/d", "decline_rate": "1/d",
    "r_squared": "-", "eur_stb": "STB",
}


@adapter("arps_fit", _FIT_UNITS)
def _arps_fit(inp: dict) -> dict:
    """Exact Arps history (rate at equal day steps) fitted by ProductionForecast.

    This is the fit behind the decline_and_eur MCP tool. The history is the
    closed-form Arps rate, so a correct fit returns the generating qi and D.
    """
    from datetime import datetime, timedelta

    from digitalmodel.marine_ops.reservoir.modeling import ProductionData, ProductionForecast

    b = {"exponential": 0.0, "harmonic": 1.0}.get(inp["model"], inp.get("b", 0.5))
    start = datetime(2024, 1, 1)
    history = []
    for i in range(int(inp["n_points"])):
        t = i * inp["step_days"]
        q = (inp["qi"] * math.exp(-inp["D"] * t) if b == 0
             else inp["qi"] / (1 + b * inp["D"] * t) ** (1 / b))
        history.append(ProductionData(well_id="W1", date=start + timedelta(days=t), oil_rate=q))
    forecast = ProductionForecast()
    forecast.add_production_data(history)
    fit = forecast.arps_decline_analysis(inp["model"], b_factor=inp.get("b", 0.5))
    out = {"initial_rate": fit["initial_rate"], "decline_rate": fit["decline_rate"],
           "r_squared": fit["r_squared"]}
    if "forecast_days" in inp:
        out["eur_stb"] = forecast.forecast_production(int(inp["forecast_days"]))["eur_stb"]
    return out


_MB_UNITS = {
    "Np": "STB", "days": "d", "Bo": "rb/STB", "Boi": "rb/STB", "pi": "psi", "p": "psi",
    "cw": "1/psi", "cf": "1/psi", "Swi": "-", "porosity": "-", "N": "STB",
}


@adapter("material_balance_undersaturated", _MB_UNITS)
def _material_balance_undersaturated(inp: dict) -> dict:
    """Tank material balance above the bubble point, no gas, water or aquifer.

    Cumulative oil Np comes from a constant-rate history over ``days`` (the
    module integrates rates by the trapezoid rule). ``Boi`` is not passed:
    MaterialBalance.tank_material_balance takes no initial oil FVF.
    """
    from datetime import datetime, timedelta

    from digitalmodel.marine_ops.reservoir.modeling import MaterialBalance, ProductionData
    from digitalmodel.marine_ops.reservoir.properties import (
        FluidProperties, PVTProperties, ReservoirProperties, RockProperties)

    reservoir = ReservoirProperties(
        rock=RockProperties(porosity=inp["porosity"], permeability=100.0, compressibility=inp["cf"]),
        fluids=FluidProperties(oil_formation_volume_factor=inp["Bo"], water_compressibility=inp["cw"]),
        pvt=PVTProperties(pressure=inp["p"], temperature=180.0, initial_pressure=inp["pi"]),
        water_saturation=inp["Swi"],
    )
    rate = inp["Np"] / inp["days"]
    start = datetime(2024, 1, 1)
    mb = MaterialBalance(reservoir)
    mb.add_production_data([
        ProductionData(well_id="W1", date=start, oil_rate=rate),
        ProductionData(well_id="W1", date=start + timedelta(days=inp["days"]), oil_rate=rate),
    ])
    return {"N": mb.tank_material_balance(inp["p"])["ooip_estimate"]}


_HORNER_UNITS = {
    "q": "STB/d", "tp": "h", "k": "md", "h": "ft", "mu": "cp", "Bo": "rb/STB", "phi": "-",
    "rw": "ft", "cw": "1/psi", "cf": "1/psi", "co": "1/psi", "Sw": "-", "s": "-", "p_star": "psi",
    "permeability": "md", "skin_factor": "-",
}


@adapter("horner_buildup", _HORNER_UNITS)
def _horner_buildup(inp: dict) -> dict:
    """Ideal Horner buildup (no storage, infinite acting) analysed by WellTestAnalysis.

    Pressures follow p = p* - m log10((tp + dt)/dt) with m = 162.6 q Bo mu / (k h),
    for dt = 1 to 20 h. The first sample (dt = 0.001 h) is the flowing pressure at
    shut-in, from the buildup skin equation (Earlougher 1977, Ch. 5) with p1hr on
    the Horner line and the finite producing-time term:

        s = 1.151 [(p1hr - pwf)/m - log10(k/(phi mu ct rw^2)) + 3.23 + log10((tp + 1)/tp)]

    ct is saturation weighted, ct = So co + Sw cw + cf with So = 1 - Sw, and Sw is
    passed to the reservoir the module reads. q and tp are passed to
    analyze_buildup_test (its required inputs since #5979).
    """
    from digitalmodel.marine_ops.reservoir.modeling import WellData, WellTestAnalysis
    from digitalmodel.marine_ops.reservoir.properties import (
        FluidProperties, ReservoirProperties, RockProperties)

    m = 162.6 * inp["q"] * inp["Bo"] * inp["mu"] / (inp["k"] * inp["h"])
    sw = inp["Sw"]
    ct = (1.0 - sw) * inp["co"] + sw * inp["cw"] + inp["cf"]
    p1hr = inp["p_star"] - m * math.log10((inp["tp"] + 1.0) / 1.0)
    log_term = math.log10(inp["k"] / (inp["phi"] * inp["mu"] * ct * inp["rw"] ** 2))
    time_term = math.log10((inp["tp"] + 1.0) / inp["tp"])
    pwf = p1hr - m * (inp["s"] / 1.151 + log_term - 3.23 - time_term)
    reservoir = ReservoirProperties(
        rock=RockProperties(porosity=inp["phi"], permeability=inp["k"], thickness=inp["h"],
                            compressibility=inp["cf"]),
        fluids=FluidProperties(oil_viscosity=inp["mu"], oil_formation_volume_factor=inp["Bo"],
                               water_compressibility=inp["cw"]),
        water_saturation=sw,
    )
    test = WellTestAnalysis(reservoir, WellData(well_id="W1", x_coord=0.0, y_coord=0.0,
                                                measured_depth=8000.0, wellbore_radius=inp["rw"]))
    test.add_test_data(0.001, pwf)
    for dt in (1.0, 2.0, 3.0, 4.0, 6.0, 8.0, 10.0, 12.0, 16.0, 20.0):
        test.add_test_data(dt, inp["p_star"] - m * math.log10((inp["tp"] + dt) / dt))
    result = test.analyze_buildup_test(flow_rate_stb_d=inp["q"], producing_time_hours=inp["tp"])
    return {"permeability": result["permeability"], "skin_factor": result["skin_factor"]}


# ---------------------------------------------------------------------------
# Comparison and reporting
# ---------------------------------------------------------------------------
def _within(actual: Any, expected: Any, tol: dict) -> tuple[bool, float | None]:
    if isinstance(expected, list):
        # A list (every internal rate, for example) passes only when it has the
        # expected length and each element is within tolerance, in order.
        if not isinstance(actual, (list, tuple)) or len(actual) != len(expected):
            return False, None
        checks = [_within(a, e, tol) for a, e in zip(actual, expected)]
        rels = [rel for _, rel in checks if rel is not None]
        return all(ok for ok, _ in checks), max(rels, default=None)
    if isinstance(expected, bool) or isinstance(expected, str) or expected is None:
        return actual == expected, None
    if isinstance(expected, float) and math.isinf(expected):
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


def _call(case: dict) -> Any:
    """Run the case's call (or adapter) and return the raw result."""
    if "adapter" in case:
        fn, _ = ADAPTERS[case["adapter"]]
        return fn(dict(case["inputs"]))
    target = case["call"]
    if "instance" in case:
        _module, _, attr = target.partition(":")
        _cls, _, member = attr.rpartition(".")
        obj = getattr(_build(case["instance"]), member)
        return obj(*[_build(v) for v in case.get("args", [])],
                   **{k: _build(v) for k, v in case.get("kwargs", {}).items()}) \
            if callable(obj) else obj
    func = _resolve(target)
    return func(*[_build(v) for v in case.get("args", [])],
                **{k: _build(v) for k, v in case.get("kwargs", {}).items()})


def run_case(case: dict) -> dict:
    """Run one case; return its outputs, comparison rows and verdict."""
    _check_units(case)
    for key in ("args", "kwargs", "inputs", "expected", "instance"):
        _no_numeric_strings(case.get(key), key)
    if "error" in case["expected"]:
        try:
            returned = _call(case)
        except Exception as exc:  # the expected outcome: the call refuses the input
            outputs = {"error": type(exc).__name__}
        else:
            outputs = {"error": f"no error (returned {returned!r})"}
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
            results.append(run_case(case))
        except Exception as exc:  # a crash is a failing case, reported with its error
            results.append({"id": case["id"], "passes": False, "rows": [],
                            "error": f"{type(exc).__name__}: {exc}"})
    return results


def _fmt(value: Any) -> str:
    if isinstance(value, list):
        return "[" + ", ".join(_fmt(v) for v in value) + "]"
    if isinstance(value, float):
        return f"{value:.6g}"
    return str(value)


def report(results: list[dict], out=sys.stdout) -> int:
    passed = sum(r["passes"] for r in results)
    for r in results:
        tag = "PASS" if r["passes"] else "FAIL"
        if "error" in r:
            print(f"{tag}  {r['id']}: {r['error']}", file=out)
            continue
        worst = max((row["rel_error"] or 0.0 for row in r["rows"]), default=0.0)
        print(f"{tag}  {r['id']}  max rel error {worst:.2e}", file=out)
        for row in r["rows"]:
            if not row["passes"]:
                print(f"        {row['output']}: expected {_fmt(row['expected'])}, "
                      f"got {_fmt(row['actual'])}", file=out)
    print(f"\n{passed}/{len(results)} cases pass", file=out)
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
    return 1 if args.strict and passed < len(results) else 0


if __name__ == "__main__":
    sys.exit(main())
