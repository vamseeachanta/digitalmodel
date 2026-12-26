"""Run the moored-vessel loads benchmark (passing-ship forces, wind, current, fenders).

Every case in ``cases.yaml`` goes through the public API of its module. The
script prints one line per case (PASS or FAIL, worst error against tolerance)
and a pass count.

Usage::

    python benchmarks/moored_vessel_loads/run.py [--cases PATH] [--id CASE_ID ...]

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
* ``expected: {raises: <name>}``: the call must raise that exception class
  (for example ``ValueError`` for a NaN input); the case passes only if it is
  raised. A value ``{numpy: int64, value: 10}`` passes a NumPy scalar.
* ``assumed: true``: the expected value could not be confirmed from two
  sources; the case runs and is reported but is kept out of the score.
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
        if "numpy" in value:
            return getattr(np, value["numpy"])(value["value"])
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


_OCIMF_UNITS = {
    "table": "-", "displacement": "t", "wind_speed": "m/s", "wind_direction": "deg",
    "current_speed": "m/s", "current_direction": "deg", "air_density": "kg/m3",
    "water_density": "kg/m3", "loa": "m", "beam": "m", "draft": "m",
    "frontal_area_wind": "m2", "lateral_area_wind": "m2", "frontal_area_current": "m2",
    "lateral_area_current": "m2", "CXw": "-", "CYw": "-", "CMw": "-", "CXc": "-",
    "CYc": "-", "CMc": "-", "wind_fx": "N", "wind_fy": "N", "wind_mz": "N m",
    "current_fx": "N", "current_fy": "N", "current_mz": "N m", "total_fx": "N",
    "total_fy": "N", "total_mz": "N m",
}


@adapter("ocimf_forces", _OCIMF_UNITS)
def _ocimf_forces(inp: dict) -> dict:
    """Coefficient table in this folder -> OCIMFDatabase -> EnvironmentalForces.

    Coefficients are read at the wind direction; current coefficients at the
    current direction (the two calls the module makes).
    """
    import warnings

    from digitalmodel.marine_ops.marine_engineering.environmental_loading import ocimf

    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        db = ocimf.OCIMFDatabase(HERE / inp["table"])
        geometry = ocimf.VesselGeometry(**{k: inp[k] for k in (
            "loa", "beam", "draft", "frontal_area_wind", "lateral_area_wind",
            "frontal_area_current", "lateral_area_current") if k in inp})
        conditions = ocimf.EnvironmentalConditions(**{k: inp[k] for k in (
            "wind_speed", "wind_direction", "current_speed", "current_direction",
            "air_density", "water_density") if k in inp})
        total = ocimf.EnvironmentalForces(db).calculate_total_forces(
            conditions, geometry, inp["displacement"])
        wind_c = db.get_coefficients(conditions.wind_direction, inp["displacement"])
        current_c = db.get_coefficients(conditions.current_direction, inp["displacement"])
    return {"CXw": wind_c.CXw, "CYw": wind_c.CYw, "CMw": wind_c.CMw,
            "CXc": current_c.CXc, "CYc": current_c.CYc, "CMc": current_c.CMc,
            "wind_fx": total.wind_fx, "wind_fy": total.wind_fy, "wind_mz": total.wind_mz,
            "current_fx": total.current_fx, "current_fy": total.current_fy,
            "current_mz": total.current_mz, "total_fx": total.total_fx,
            "total_fy": total.total_fy, "total_mz": total.total_mz}


_ROUTER_UNITS = {
    "length": "m", "midship_area": "m2", "water_density": "kg/m3", "passing_velocity": "m/s",
    "separation_distance": "m", "water_depth": "m", "stagger_values": "m",
    "peak_surge_force": "N", "peak_sway_force": "N", "peak_yaw_moment": "N m",
    "peak_sway_stagger": "m", "max_sway_attraction": "N", "max_sway_repulsion": "N",
}


@adapter("passing_ship_forces_router", _ROUTER_UNITS)
def _passing_ship_forces_router(inp: dict) -> dict:
    """The registry workflow passing_ship_forces (equal hulls), CSVs to a scratch folder."""
    import tempfile

    from digitalmodel.passing_ship_forces import router

    vessel = {"length": inp["length"], "midship_area": inp["midship_area"]}
    with tempfile.TemporaryDirectory() as scratch:
        settings = {"moored_vessel": dict(vessel), "passing_vessel": dict(vessel),
                    "water_density": inp["water_density"],
                    "passing_velocity": inp["passing_velocity"],
                    "separation_distance": inp["separation_distance"],
                    "stagger": {"values": list(inp["stagger_values"])},
                    "output_dir": scratch}
        if inp.get("water_depth") is not None:
            settings["water_depth"] = inp["water_depth"]
        out = router({"basename": "passing_ship_forces", "passing_ship_forces": settings})
    return dict(out["passing_ship_forces"])


_SWEEP_UNITS = {
    "mode": "-", "nsteps": "-", "start_step": "-", "direction": "-", "speed_knots": "kn",
    "moored_length_ft": "ft", "moored_beam_ft": "ft", "moored_displacement_kips": "kip",
    "passing_length_ft": "ft", "passing_beam_ft": "ft", "separation_ft": "ft",
    "water_depth_ft": "ft", "current_knots": "kn", "current_direction_deg": "deg",
    "moored_midship_area_ft2": "ft2", "passing_midship_area_ft2": "ft2", "step": "-",
    "x_over_l": "-", "surge_lb": "lbf", "sway_lb": "lbf", "yaw_lb_ft": "lbf ft",
    "n_samples": "-",
}


@adapter("passing_ship_sweep_step", _SWEEP_UNITS)
def _passing_ship_sweep_step(inp: dict) -> dict:
    """DYNMOOR passing-ship force history, read at one time step."""
    from digitalmodel.subsea.mooring_analysis.dynmoor import passing_ship_sweep

    kwargs = {k: v for k, v in inp.items() if k != "step"}
    samples = passing_ship_sweep(**kwargs)
    row = next(s for s in samples if s.step == inp["step"])
    return {"x_over_l": row.x_over_l, "surge_lb": row.surge_lb, "sway_lb": row.sway_lb,
            "yaw_lb_ft": row.yaw_lb_ft, "n_samples": len(samples)}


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


def _expected_error(case: dict, exc: Exception) -> dict:
    name = type(exc).__name__
    ok = name == case["expected"]["raises"]
    return {"id": case["id"], "passes": ok, "assumed": bool(case.get("assumed")),
            "rows": [{"output": "raises", "expected": case["expected"]["raises"], "actual": name,
                      "rel_error": None, "passes": ok}]}


def run_case(case: dict) -> dict:
    """Run one case; return its outputs, comparison rows and verdict."""
    _check_units(case)
    for key in ("args", "kwargs", "inputs", "expected", "instance"):
        _no_numeric_strings(case.get(key), key)
    if "raises" in case["expected"]:
        try:
            result = _call(case)
        except Exception as exc:  # the case names the exception it wants
            return _expected_error(case, exc)
        return {"id": case["id"], "passes": False, "assumed": bool(case.get("assumed")),
                "rows": [{"output": "raises", "expected": case["expected"]["raises"],
                          "actual": f"returned {_fmt(result)}", "rel_error": None,
                          "passes": False}]}
    result = _call(case)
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
    return {"id": case["id"], "passes": all(r["passes"] for r in rows),
            "assumed": bool(case.get("assumed")), "rows": rows}


def _call(case: dict) -> Any:
    if "adapter" in case:
        fn, _ = ADAPTERS[case["adapter"]]
        return fn({k: _build(v) for k, v in case["inputs"].items()})
    target = case["call"]
    args = [_build(v) for v in case.get("args", [])]
    kwargs = {k: _build(v) for k, v in case.get("kwargs", {}).items()}
    if "instance" in case:
        _module, _, attr = target.partition(":")
        _cls, _, member = attr.rpartition(".")
        obj = getattr(_build(case["instance"]), member)
        return obj(*args, **kwargs) if callable(obj) else obj
    return _resolve(target)(*args, **kwargs)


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
                            "assumed": bool(case.get("assumed")),
                            "error": f"{type(exc).__name__}: {exc}"})
    return results


def _fmt(value: Any) -> str:
    if isinstance(value, float):
        return f"{value:.6g}"
    return str(value)


def report(results: list[dict], out=sys.stdout) -> int:
    """Print every case; return the pass count of the scored (not assumed) cases."""
    scored = [r for r in results if not r.get("assumed")]
    passed = sum(r["passes"] for r in scored)
    for r in results:
        tag = ("PASS" if r["passes"] else "FAIL") + (" (assumed)" if r.get("assumed") else "")
        if "error" in r:
            print(f"{tag}  {r['id']}: {r['error']}", file=out)
            continue
        worst = max((row["rel_error"] or 0.0 for row in r["rows"]), default=0.0)
        print(f"{tag}  {r['id']}  max rel error {worst:.2e}", file=out)
        for row in r["rows"]:
            if not row["passes"]:
                print(f"        {row['output']}: expected {_fmt(row['expected'])}, "
                      f"got {_fmt(row['actual'])}", file=out)
    assumed = [r for r in results if r.get("assumed")]
    print(f"\n{passed}/{len(scored)} cases pass", file=out)
    if assumed:
        print(f"{sum(r['passes'] for r in assumed)}/{len(assumed)} assumed cases pass "
              "(not scored)", file=out)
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
