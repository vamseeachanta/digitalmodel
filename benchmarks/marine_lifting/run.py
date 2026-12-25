"""Run the marine lifting benchmark (lift DAF, slings, splash zone, crane tip, weather windows).

Second marine operations set, beside ``benchmarks/marine_operations``: it scores
the functions that set did not reach. Every case in ``cases.yaml`` goes through
the public API of its module. The script prints one line per case (PASS or
FAIL, worst error against tolerance) and a pass count. Cases marked
``assumed: true`` rest on a value that could not be confirmed from two sources;
they run and are printed, but they are kept out of the pass count.

Usage::

    python benchmarks/marine_lifting/run.py [--cases PATH] [--id CASE_ID ...]

Exit status is 0 when the run completes, whatever the pass count: a failing
case is a finding to report, not a broken benchmark. ``--strict`` exits 1 when
any scored case fails.

Case format (the hydrodynamics benchmark format; see cases.yaml):

* ``call``: ``"package.module:function"`` or ``"package.module:Class.method"``.
* ``instance``: constructor spec for a method or property call.
* ``args`` / ``kwargs``: inputs. A value ``{new: "module:Callable", args, kwargs}``
  calls a class or function and passes the result; ``{const: "module:NAME"}``
  reads a module constant; ``{attr: NAME, of: SPEC}`` is an attribute (for
  example a bound method) of a built object; ``{array: [...]}`` is a numpy array;
  ``{linspace: [start, stop, num]}`` is ``numpy.linspace``.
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
* ``assumed``: true when the expected value rests on a source value that could
  not be confirmed from two sources; the case runs but is not scored.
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
# Adapters: cases that need more than one call, or that expect a refusal
# ---------------------------------------------------------------------------
ADAPTERS: dict[str, tuple[Callable[[dict], dict], dict]] = {}


def adapter(name: str, units: dict[str, str]):
    def register(fn):
        ADAPTERS[name] = (fn, units)
        return fn
    return register


_REFUSAL_UNITS = {"target": "-", "args": "-", "kwargs": "-", "refused": "-"}


@adapter("refusal", _REFUSAL_UNITS)
def _refusal(inp: dict) -> dict:
    """Call ``target`` with the inputs; ``refused`` is True when it raises ValueError.

    Used where no finite answer exists (a NaN input, a compressive line load, a
    sling leg at 90 deg): the expected behaviour is a refusal, and a returned
    number, NaN included, fails. Any other exception propagates and is reported
    as an error, not as a refusal. The inputs are built before the call, so a
    ValueError while building them is a broken case, never a refusal.
    """
    func = _resolve(inp["target"])
    args = [_build(v) for v in inp.get("args", [])]
    kwargs = {k: _build(v) for k, v in inp.get("kwargs", {}).items()}
    try:
        func(*args, **kwargs)
    except ValueError:
        return {"refused": True}
    return {"refused": False}


def _vessel(freqs, heave=(1.0, 0.0), roll=(0.0, 0.0), pitch=(0.0, 0.0), tip=(0.0, 0.0, 0.0),
            surge=(0.0, 0.0), sway=(0.0, 0.0), yaw=(0.0, 0.0)):
    """A one-heading Vessel with constant RAOs: (amplitude, phase deg) per DOF.

    Rotational amplitudes are in deg/m, the unit the module converts from.
    """
    from digitalmodel.marine_ops.installation.models import CraneTipConfig, Vessel

    f = np.asarray(freqs, dtype=float).reshape(-1)

    def dof(amp_phase):
        amp, phase = amp_phase
        return {"amplitude": np.full((f.size, 1), float(amp)),
                "phase": np.full((f.size, 1), float(phase))}

    rao = {"surge": dof(surge), "sway": dof(sway), "heave": dof(heave),
           "roll": dof(roll), "pitch": dof(pitch), "yaw": dof(yaw)}
    return Vessel("benchmark vessel", f, np.array([0.0]), rao, CraneTipConfig(*tip))


_SPLASH_UNITS = {
    "length_m": "m", "width_m": "m", "height_m": "m", "mass_air_kg": "kg", "C_s": "-",
    "hs_m": "m", "tp_s": "s", "rho_w": "kg/m3", "crane_tip_velocity_m_s": "m/s",
    "lowering_velocity_m_s": "m/s", "slamming_N": "N", "varying_buoyancy_N": "N",
    "snap_risk": "-",
}


@adapter("splash_case", _SPLASH_UNITS)
def _splash_case(inp: dict) -> dict:
    """splash_zone_assessment on a box structure; the vessel RAOs are not used by it."""
    from digitalmodel.marine_ops.installation.models import (
        InstallationCase, InstallationCriteria, Structure,
    )
    from digitalmodel.marine_ops.installation.splash_zone import splash_zone_assessment

    structure = Structure("box", inp["length_m"], inp["width_m"], inp["height_m"],
                          inp["mass_air_kg"], C_s=inp.get("C_s", 5.0))
    case = InstallationCase(structure, _vessel([0.5]), InstallationCriteria(),
                            _build(inp["hs_m"]), _build(inp["tp_s"]),
                            rho_w_kg_m3=inp.get("rho_w", 1025.0))
    result = splash_zone_assessment(case, _build(inp["crane_tip_velocity_m_s"]),
                                    _build(inp.get("lowering_velocity_m_s", 0.25)))
    return {"slamming_N": result.slamming_force_N,
            "varying_buoyancy_N": result.varying_buoyancy_N,
            "snap_risk": bool(result.details["snap_risk"])}


_TRANSFER_UNITS = {
    "omega_rad_s": "rad/s", "heave": "m/m, deg", "roll": "deg/m, deg", "pitch": "deg/m, deg",
    "tip_m": "m", "heave_amp": "m/m", "heave_phase": "deg", "surge_amp": "m/m",
    "sway_amp": "m/m", "sway_phase": "deg", "heave_vel_amp": "m/s per m",
    "heave_acc_amp": "m/s2 per m",
}


@adapter("tip_transfer", _TRANSFER_UNITS)
def _tip_transfer(inp: dict) -> dict:
    """crane_tip_raos (with derivatives) at one frequency and heading."""
    from digitalmodel.marine_ops.installation.crane_tip_motion import crane_tip_raos

    vessel = _vessel([inp["omega_rad_s"]], heave=tuple(inp["heave"]),
                     roll=tuple(inp.get("roll", (0.0, 0.0))),
                     pitch=tuple(inp.get("pitch", (0.0, 0.0))), tip=tuple(inp["tip_m"]))
    r = crane_tip_raos(vessel, derivatives=True)
    first = lambda dof, key: float(r[dof][key][0, 0])  # noqa: E731
    return {"heave_amp": first("heave", "amplitude"), "heave_phase": first("heave", "phase"),
            "surge_amp": first("surge", "amplitude"), "sway_amp": first("sway", "amplitude"),
            "sway_phase": first("sway", "phase"),
            "heave_vel_amp": first("heave", "velocity_amplitude"),
            "heave_acc_amp": first("heave", "acceleration_amplitude")}


_DERIV_UNITS = {"rao": "m/m", "omega_rad_s": "rad/s", "velocity_amp": "m/s per m",
                "velocity_phase": "deg", "acceleration_amp": "m/s2 per m",
                "acceleration_phase": "deg"}


@adapter("derivative_rao", _DERIV_UNITS)
def _derivative_rao(inp: dict) -> dict:
    """point_derivative_raos for one real displacement RAO; amplitude and phase."""
    from digitalmodel.marine_ops.installation.crane_tip_motion import point_derivative_raos

    vel, acc = point_derivative_raos(np.array([inp["rao"]]), np.array([inp["omega_rad_s"]]))
    v, a = complex(vel[0]), complex(acc[0])
    return {"velocity_amp": abs(v), "velocity_phase": math.degrees(math.atan2(v.imag, v.real)),
            "acceleration_amp": abs(a),
            "acceleration_phase": math.degrees(math.atan2(a.imag, a.real))}


_SPECTRAL_UNITS = {"rao": "m/m", "Hs": "m", "Tp": "s", "spectrum": "-", "w_min": "rad/s",
                   "w_max": "rad/s", "n": "-", "acceleration": "m/s2"}


@adapter("tip_spectral_acceleration", _SPECTRAL_UNITS)
def _tip_spectral_acceleration(inp: dict) -> dict:
    """crane_tip_significant_acceleration for a constant RAO on a uniform grid."""
    from digitalmodel.marine_ops.installation.crane_tip_motion import (
        crane_tip_significant_acceleration,
    )

    w = np.linspace(inp["w_min"], inp["w_max"], int(inp["n"]))
    rao = np.full(w.size, float(inp["rao"]))
    return {"acceleration": float(crane_tip_significant_acceleration(
        rao, _build(inp["Hs"]), inp["Tp"], w, spectrum_type=inp.get("spectrum", "pm")))}


_OPER_UNITS = {"heave_rao": "m/m", "w_min": "rad/s", "w_max": "rad/s", "n": "-",
               "tp_s": "s", "max_heave_m": "m", "max_velocity_m_s": "m/s", "alpha": "-",
               "hs_limit_m": "m", "governing": "-"}


@adapter("operability_constant_heave", _OPER_UNITS)
def _operability_constant_heave(inp: dict) -> dict:
    """compute_operability for a crane tip at CoG with a constant heave RAO."""
    from digitalmodel.marine_ops.installation.models import InstallationCriteria, Structure
    from digitalmodel.marine_ops.installation.operability import compute_operability

    w = np.linspace(inp["w_min"], inp["w_max"], int(inp["n"]))
    vessel = _vessel(w, heave=(inp["heave_rao"], 0.0))
    criteria = InstallationCriteria(max_crane_tip_heave_m=inp["max_heave_m"],
                                    max_crane_tip_velocity_m_s=inp["max_velocity_m_s"],
                                    alpha_operational=inp.get("alpha", 1.0))
    result = compute_operability(vessel, Structure("box", 10.0, 5.0, 2.0, 1.0e5), criteria,
                                 np.asarray(inp["tp_s"], dtype=float))
    return {"hs_limit_m": result.hs_limit_m, "governing": result.governing_criterion}


def _hourly(values, start="2026-01-01", drop=()):
    import pandas as pd

    index = pd.date_range(start, periods=len(values), freq="h")
    series = pd.Series([math.nan if v is None else v for v in values], index=index)
    if drop:
        series = series.drop(index[list(drop)])
    return series, index


_PERSIST_UNITS = {"hs_m": "m", "dtype": "-", "drop_hours": "-", "window_hours": "h",
                  "hs_limit_m": "m", "start_h": "h"}


@adapter("persistence_window", _PERSIST_UNITS)
def _persistence_window(inp: dict) -> dict:
    """find_persistence_window on an hourly record; start_h is hours after the first hour.

    ``hs_m`` entries of null are missing hours (NaN). ``drop_hours`` removes
    those timestamps from the record altogether. ``dtype: int64`` passes the
    Hs record as NumPy int64.
    """
    from digitalmodel.marine_ops.installation.weather_downtime import find_persistence_window

    series, index = _hourly(inp["hs_m"], drop=inp.get("drop_hours", ()))
    if inp.get("dtype") == "int64":
        series = series.astype(np.int64)
    found = find_persistence_window(series, index[0], _build(inp["window_hours"]),
                                    _build(inp["hs_limit_m"]))
    if found is None:
        return {"start_h": None}
    return {"start_h": (found - index[0].tz_localize("UTC")).total_seconds() / 3600}


_CAMPAIGN_UNITS = {"hs_m": "m", "activities": "-", "finish_h": "h", "wait_a_h": "h",
                   "wait_b_h": "h"}


@adapter("hourly_campaign", _CAMPAIGN_UNITS)
def _hourly_campaign(inp: dict) -> dict:
    """HourlyCampaign.simulate from the first hour; activities [name, hours, limit, interruptible]."""
    from digitalmodel.marine_ops.installation.weather_downtime import Activity, HourlyCampaign

    series, index = _hourly(inp["hs_m"])
    acts = [Activity(name, hours, limit, interruptible) for name, hours, limit, interruptible
            in inp["activities"]]
    result = HourlyCampaign(series, acts).simulate(index[0])
    return {"finish_h": (result.finish - index[0].tz_localize("UTC")).total_seconds() / 3600,
            "wait_a_h": result.wait_hours["a"], "wait_b_h": result.wait_hours["b"]}


_DOWNTIME_UNITS = {"wait_h": "h", "attempted": "-", "completed": "-", "p50_days": "d",
                   "p80_days": "d", "p90_days": "d", "mean_days": "d"}


@adapter("downtime_one_month", _DOWNTIME_UNITS)
def _downtime_one_month(inp: dict) -> dict:
    """downtime_by_start_month for daily starts in March 2026; null is a censored start."""
    import pandas as pd

    from digitalmodel.marine_ops.installation.weather_downtime import downtime_by_start_month

    values = [math.nan if v is None else v for v in inp["wait_h"]]
    waits = pd.Series(values, index=pd.date_range("2026-03-01", periods=len(values), freq="D"))
    return downtime_by_start_month(waits)[3]


_WETTOW_UNITS = {"hs_design_m": "m", "wind_m_s": "m/s", "route_m": "m", "speed_m_s": "m/s",
                 "forecast": "m, m/s", "step_h": "h", "hs_alpha": "-", "wind_alpha": "-",
                 "contingency_h": "h", "hs_limit_m": "m", "wind_limit_m_s": "m/s",
                 "tow_h": "h", "longest_h": "h", "margin_h": "h", "first_start_h": "h"}


def _wet_tow_call(inp: dict):
    """Build the WetTow and keyword arguments for tug.jackup_wet_tow.weather_window.

    Forecast entries are [Hs, wind speed]; null is NaN. Only the design Hs, the
    wind speed, the route and the speed enter the window; the other WetTow
    fields are placeholders.
    """
    from datetime import datetime

    from digitalmodel.data_systems.drift_trajectory import ConstantDriftCase
    from digitalmodel.tug.bollard_pull import WindPart
    from digitalmodel.tug.jackup_wet_tow import WetTow, weather_window

    flow = ConstantDriftCase(0.0, 0.0, datetime(2026, 1, 1), 3600.0, 600.0, 0.0, 0.0,
                             float(inp["wind_m_s"]), 0.0, 0.03)
    tow = WetTow(wind_parts=(WindPart(100.0, 1.0, 1.0),), bow_area_m2=200.0,
                 drag_coefficient=1.0, beam_m=40.0, reflection_coefficient=0.67,
                 hs_m=inp["hs_design_m"], flow=flow, wave_east_m_s=0.0, wave_north_m_s=0.0,
                 hazard_distance_m=10000.0, route_m=inp["route_m"], speed_m_s=inp["speed_m_s"])
    forecast = [tuple(math.nan if v is None else v for v in pair) for pair in inp["forecast"]]
    kwargs = dict(forecast=forecast, step_h=_build(inp["step_h"]),
                  hs_alpha=_build(inp["hs_alpha"]), wind_alpha=inp["wind_alpha"],
                  contingency_h=inp["contingency_h"])
    return weather_window, tow, kwargs


@adapter("wet_tow_window", _WETTOW_UNITS)
def _wet_tow_window(inp: dict) -> dict:
    """tug.jackup_wet_tow.weather_window for a tow with an eastward design wind."""
    func, tow, kwargs = _wet_tow_call(inp)
    w = func(tow, **kwargs)
    return {"hs_limit_m": w.hs_limit_m, "wind_limit_m_s": w.wind_limit_m_s, "tow_h": w.tow_h,
            "longest_h": w.longest_h, "margin_h": w.margin_h, "first_start_h": w.first_start_h}


@adapter("wet_tow_window_refusal", {**_WETTOW_UNITS, "refused": "-"})
def _wet_tow_window_refusal(inp: dict) -> dict:
    """As wet_tow_window; ``refused`` is True when weather_window raises ValueError.

    The tow is built before the call, so a ValueError while building it is a
    broken case, never a refusal.
    """
    func, tow, kwargs = _wet_tow_call(inp)
    try:
        func(tow, **kwargs)
    except ValueError:
        return {"refused": True}
    return {"refused": False}


# ---------------------------------------------------------------------------
# Comparison and reporting
# ---------------------------------------------------------------------------
def _within(actual: Any, expected: Any, tol: dict) -> tuple[bool, float | None]:
    if isinstance(expected, bool):
        # 1 or 1.0 is not a flag: only a Python or NumPy bool can match a bool expectation.
        return isinstance(actual, (bool, np.bool_)) and bool(actual) == expected, None
    if isinstance(expected, str) or expected is None:
        return actual == expected, None
    if actual is None or isinstance(actual, (str, bool, np.bool_)):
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
        if value.strip().lower() in ("nan", "inf", "-inf", "infinity"):
            raise ValueError(f"{where}: {value!r} is a string; write .nan or .inf")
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
            "assumed": bool(case.get("assumed", False))}


def load_cases(path: Path = DEFAULT_CASES) -> list[dict]:
    data = yaml.safe_load(path.read_text(encoding="utf-8"))
    cases = data.get("cases") if isinstance(data, dict) else None
    if not isinstance(cases, list):
        raise ValueError(f"{path} must hold a list under 'cases'")
    ids = [c["id"] for c in cases]
    duplicates = {i for i in ids if ids.count(i) > 1}
    if duplicates:
        raise ValueError(f"duplicate case ids: {sorted(duplicates)}")
    return cases


def scored(cases: list[dict]) -> list[dict]:
    """Cases that count towards the pass count (not marked assumed)."""
    return [c for c in cases if not c.get("assumed", False)]


def run(cases: list[dict]) -> list[dict]:
    results = []
    for case in cases:
        try:
            results.append(run_case(case))
        except Exception as exc:  # a crash is a failing case, reported with its error
            results.append({"id": case["id"], "passes": False, "rows": [],
                            "assumed": bool(case.get("assumed", False)),
                            "error": f"{type(exc).__name__}: {exc}"})
    return results


def _fmt(value: Any) -> str:
    if isinstance(value, float):
        return f"{value:.6g}"
    return str(value)


def report(results: list[dict], out=None) -> int:
    """Print every case; return the number of scored (not assumed) cases that pass."""
    out = sys.stdout if out is None else out  # read at call time, so redirect_stdout works
    counted = [r for r in results if not r.get("assumed")]
    passed = sum(r["passes"] for r in counted)
    for r in results:
        tag = "PASS" if r["passes"] else "FAIL"
        if r.get("assumed"):
            tag += " (assumed, not scored)"
        if "error" in r:
            print(f"{tag}  {r['id']}: {r['error']}", file=out)
            continue
        worst = max((row["rel_error"] or 0.0 for row in r["rows"]), default=0.0)
        print(f"{tag}  {r['id']}  max rel error {worst:.2e}", file=out)
        for row in r["rows"]:
            if not row["passes"]:
                print(f"        {row['output']}: expected {_fmt(row['expected'])}, "
                      f"got {_fmt(row['actual'])}", file=out)
    assumed = len(results) - len(counted)
    print(f"\n{passed}/{len(counted)} cases pass ({assumed} assumed cases not scored)", file=out)
    return passed


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--cases", type=Path, default=DEFAULT_CASES)
    parser.add_argument("--id", action="append", help="run only these case ids")
    parser.add_argument("--strict", action="store_true", help="exit 1 if any scored case fails")
    args = parser.parse_args(argv)
    cases = load_cases(args.cases)
    if args.id:
        cases = [c for c in cases if c["id"] in set(args.id)]
    results = run(cases)
    passed = report(results)
    counted = sum(not r.get("assumed") for r in results)
    # An empty selection (for example a mistyped --id) scores nothing, so --strict fails it.
    return 1 if args.strict and (counted == 0 or passed < counted) else 0


if __name__ == "__main__":
    sys.exit(main())
