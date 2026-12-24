"""Run the technical safety and seismic benchmark (impact energy, fire, move-off, SDOF, spectra).

Every case in ``cases.yaml`` goes through the public API of its module. The
script prints one line per case (PASS or FAIL, worst error against tolerance)
and a pass count.

Usage::

    python benchmarks/safety_seismic/run.py [--cases PATH] [--id CASE_ID ...]

Exit status is 0 when the run completes, whatever the pass count: a failing
case is a finding to report, not a broken benchmark. ``--strict`` exits 1 when
any case fails. An ``--id`` that names no case is refused (exit 2) before any
case runs, so a mistyped id cannot shrink a strict run.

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
* ``raises``: an expected output whose value names a built-in exception class;
  the case passes when the call raises that class (or a subclass, so pydantic's
  ValidationError counts as ValueError) and fails when it returns.
* ``raises_match``: optional regular expression the exception message must
  contain (``re.search``), so a case refused for another reason fails.
* ``assumed: true``: the expected value could not be confirmed from two
  sources; the case runs and is reported but is kept out of the score.

Adapter inputs are built like call arguments, so ``{new: "numpy:int64", args: [5]}``
passes a NumPy integer and ``.nan`` a NaN. An expected ``.inf`` matches an
infinite result of the same sign.
"""

from __future__ import annotations

import argparse
import builtins
import importlib
import math
import re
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
# Adapters: cases that need more than one call. Inputs whose unit depends on
# a companion *_unit input (mass, speed, release_time) are not unit-checked
# here; each case states their unit.
# ---------------------------------------------------------------------------
ADAPTERS: dict[str, tuple[Callable[[dict], dict], dict]] = {}
RECORDS = HERE / "records"
LIBRARY_EDITION = "s_dp_001_1996_rev2"  # bundled superseded test values (#3821)


def adapter(name: str, units: dict[str, str]):
    def register(fn):
        ADAPTERS[name] = (fn, units)
        return fn
    return register


def _citation(clause: str = "benchmark"):
    from digitalmodel.foam_system.sizing import Citation

    return Citation(standard="Benchmark project basis", edition="2026", clause=clause)


def _project_criteria(values: dict[str, float]):
    """A caller-supplied ("project") edition holding only the given values."""
    from digitalmodel.technical_safety import CitedValue, EditionCriteria
    from digitalmodel.technical_safety.criteria import expected_unit

    return EditionCriteria(
        standard="Benchmark project basis", edition="2026", status="project",
        values={k: CitedValue(value=v, unit=expected_unit(k), citation=_citation(k))
                for k, v in values.items()},
    )


def _criteria(inp: dict, keys: dict[str, str]):
    """Project criteria from the inputs, or the bundled library edition."""
    from digitalmodel.technical_safety import get_criteria

    if inp.get("library"):
        return get_criteria(LIBRARY_EDITION), True
    values = {key: inp[name] for name, key in keys.items() if name in inp}
    return _project_criteria(values), False


_IMPACT_UNITS = {
    "mass_unit": "-", "speed_unit": "-",
    "Ca": "-", "application": "-", "limit_MJ": "MJ", "library": "-",
    "allow_test_criteria": "-", "E": "MJ", "within": "-", "margin": "MJ",
    "mass_kg": "kg", "speed_m_s": "m/s", "criterion_MJ": "MJ",
}


@adapter("ship_impact", _IMPACT_UNITS)
def _ship_impact(inp: dict) -> dict:
    """ShipImpactInputs.from_units, then screen_ship_impact against one limit."""
    from digitalmodel.technical_safety import ShipImpactInputs, screen_ship_impact

    app = inp.get("application", "supply_vessel")
    key = {"supply_vessel": "supply_vessel_collision_energy",
           "riser_protection": "riser_collision_energy"}.get(app, "supply_vessel_collision_energy")
    criteria, library = _criteria(inp, {"limit_MJ": key})
    inputs = ShipImpactInputs.from_units(
        mass=inp["mass"], mass_unit=inp.get("mass_unit", "kg"), speed=inp["speed"],
        speed_unit=inp.get("speed_unit", "m/s"), added_mass_coefficient=inp["Ca"],
        added_mass_citation=_citation("added mass"))
    r = screen_ship_impact(inputs, criteria, application=app,
                           allow_test_criteria=inp.get("allow_test_criteria", library))
    return {"E": r.energy_mj, "within": r.within_design_energy, "margin": r.margin_mj,
            "mass_kg": inputs.mass_kg, "speed_m_s": inputs.speed_m_s,
            "criterion_MJ": r.criterion.value}


_MOVE_OFF_UNITS = {
    "time_unit": "-", "speed_unit": "-",
    "d_req": "m", "t_req": "s", "library": "-", "t_reach": "s", "d_at_t_req": "m",
    "within": "-", "time_margin": "s", "v_required": "m/s", "speed_m_s": "m/s",
    "release_time_s": "s",
}


@adapter("move_off", _MOVE_OFF_UNITS)
def _move_off(inp: dict) -> dict:
    """MoveOffInputs.from_units, then screen_move_off."""
    from digitalmodel.technical_safety import MoveOffInputs, screen_move_off

    criteria, library = _criteria(inp, {"d_req": "move_off_distance", "t_req": "move_off_time"})
    inputs = MoveOffInputs.from_units(
        release_time=inp["release_time"], time_unit=inp.get("time_unit", "s"),
        transit_speed=inp["speed"], speed_unit=inp.get("speed_unit", "m/s"),
        speed_citation=_citation("transit speed"))
    r = screen_move_off(inputs, criteria, allow_test_criteria=library)
    return {"t_reach": r.time_to_reach_s, "d_at_t_req": r.distance_at_required_time_m,
            "within": r.within_required_time, "time_margin": r.time_margin_s,
            "v_required": r.required_average_speed_m_s, "speed_m_s": inputs.transit_speed_m_s,
            "release_time_s": inputs.release_time_s}


# The nine water-credit conditions the benchmark's project basis requires,
# listed here rather than read from FireWaterEvidence.model_fields, so a
# condition added to or dropped from the module changes the scored counts.
# This is a screening assumption of the project basis, not a Guidance list.
FIRE_WATER_FLAGS = (
    "spray_from_below", "spray_from_both_sides", "spray_from_above",
    "all_surfaces_covered", "supply_survives_accident",
    "immediate_detection_and_activation", "availability_assured",
    "scenario_effectiveness_demonstrated", "equipment_or_piping_target",
)

_FIRE_KEYS = ("jet", "pool_fuel_controlled", "pool_ventilation_controlled")
_FIRE_UNITS = {
    "inventory": "kg", "rate": "kg/s", "phase": "-", "pressurised": "-", "pool": "-",
    "enclosure": "-", "ventilation": "-", "flux_basis": "-", "fluxes": "kW/m2",
    "water_evidence": "-", "library": "-", "types": "-", "n_cases": "-",
    "q_first": "kW/m2", "q_second": "kW/m2", "credit": "-", "n_unmet": "-",
    "unmet_last": "-",
}


@adapter("fire_heat_load", _FIRE_UNITS)
def _fire_heat_load(inp: dict) -> dict:
    """FireScenario -> select_fire_types and screen_fire_heat_load.

    ``fluxes`` maps criterion keys (jet_peak, pool_fuel_controlled_average,
    jet_water_average, ...) to caller values in kW/m2. ``water_evidence`` is
    "all" (every FIRE_WATER_FLAGS entry), "none" (no evidence object) or a list
    of the conditions that are met.
    """
    from digitalmodel.technical_safety import (
        FireScenario, FireWaterEvidence, screen_fire_heat_load, select_fire_types)

    scenario = FireScenario(
        inventory_kg=inp["inventory"], release_rate_kg_s=inp["rate"], phase=inp["phase"],
        pressurised_release=inp["pressurised"], liquid_pool_possible=inp["pool"],
        enclosure=inp["enclosure"], ventilation=inp["ventilation"])
    if inp.get("library"):
        criteria, library = _criteria(inp, {})
    else:
        criteria, library = _project_criteria(inp.get("fluxes", {})), False
    evidence = inp.get("water_evidence", "none")
    if evidence == "none":
        water = None
    elif evidence == "all":
        water = FireWaterEvidence(**{k: True for k in FIRE_WATER_FLAGS})
    else:
        water = FireWaterEvidence(**{k: True for k in evidence})
    results = screen_fire_heat_load(scenario, criteria, flux_basis=inp.get("flux_basis", "peak"),
                                    fire_water=water, allow_test_criteria=library)
    fluxes = [r.heat_flux_kw_m2 for r in results]
    unmet = results[0].unmet_water_conditions if results else ()
    return {"types": ",".join(select_fire_types(scenario)), "n_cases": len(results),
            "q_first": fluxes[0] if fluxes else None,
            "q_second": fluxes[1] if len(fluxes) > 1 else None,
            "credit": results[0].fire_water_credit_used if results else None,
            "n_unmet": len(unmet), "unmet_last": unmet[-1] if unmet else None}


def _time(inp: dict) -> np.ndarray:
    """Uniform time axis 0, dt, ..., n dt (n = duration / dt, rounded)."""
    n = int(round(inp["duration"] / inp["dt"]))
    return np.arange(n + 1) * float(inp["dt"])


def _ground(inp: dict, t: np.ndarray) -> np.ndarray:
    """Ground acceleration: const (A), sine (A sin(2 pi t / Tg)) or zero."""
    kind = inp.get("ground", "zero")
    if kind == "const":
        return np.full(t.size, inp["A"])
    if kind == "sine":
        return inp["A"] * np.sin(2.0 * np.pi * t / inp["Tg"])
    if kind == "zero":
        return np.zeros(t.size)
    raise ValueError(f"unknown ground motion {kind!r}")


_SDOF_UNITS = {
    "T": "s", "zeta": "-", "dt": "s", "duration": "s", "ground": "-", "A": "m/s2",
    "Tg": "s", "u0": "m", "v0": "m/s", "t_out": "s", "u": "m", "time_axis": "-",
}


@adapter("sdof", _SDOF_UNITS)
def _sdof(inp: dict) -> dict:
    """integrate_sdof on a generated record; relative displacement at t_out."""
    from digitalmodel.seismic.sdof import integrate_sdof

    t = _time(inp)
    if inp.get("time_axis") == "nonuniform":
        t = t.copy()
        t[1] += 0.3 * inp["dt"]
    r = integrate_sdof(t, _ground(inp, t), natural_period_s=inp["T"],
                       damping_ratio=inp.get("zeta", 0.0),
                       initial_displacement_m=inp.get("u0", 0.0),
                       initial_velocity_m_s=inp.get("v0", 0.0))
    i = int(round(inp.get("t_out", 0.0) / inp["dt"]))
    return {"u": float(r.relative_displacement_m[i])}


_SPECTRUM_UNITS = {
    "T": "s", "periods": "s", "zeta": "-", "dt": "s", "duration": "s", "ground": "-",
    "A": "m/s2", "Tg": "s", "SD": "m", "PSV": "m/s", "PSA": "m/s2", "SA": "m/s2",
    "PSA_over_A": "-", "SA_over_A": "-", "SD_last": "m",
}


@adapter("response_spectrum", _SPECTRUM_UNITS)
def _response_spectrum(inp: dict) -> dict:
    """elastic_response_spectrum on a generated record; ordinates at the first period."""
    from digitalmodel.seismic.spectrum import elastic_response_spectrum

    t = _time(inp)
    periods = inp["periods"] if "periods" in inp else [inp["T"]]
    s = elastic_response_spectrum(t, _ground(inp, t), periods,
                                  damping_ratio=inp.get("zeta", 0.05))
    amp = abs(inp.get("A", 1.0)) or 1.0
    return {"SD": float(s.sd_m[0]), "PSV": float(s.psv_m_s[0]), "PSA": float(s.psa_m_s2[0]),
            "SA": float(s.sa_m_s2[0]), "PSA_over_A": float(s.psa_m_s2[0]) / amp,
            "SA_over_A": float(s.sa_m_s2[0]) / amp, "SD_last": float(s.sd_m[-1])}


_IM_UNITS = {
    "dt": "s", "duration": "s", "ground": "-", "A": "m/s2", "Tg": "s", "g": "m/s2",
    "nan_at": "-", "dtype": "-", "PGA": "m/s2", "Ia": "m/s", "CAV": "m/s", "D5_95": "s",
}


@adapter("intensity_measures", _IM_UNITS)
def _intensity_measures(inp: dict) -> dict:
    """intensity_measures on a generated record."""
    from digitalmodel.seismic.spectrum import intensity_measures

    t = _time(inp)
    a = _ground(inp, t)
    if inp.get("dtype") == "int64":
        a = a.astype(np.int64)
    if "nan_at" in inp:
        a[int(inp["nan_at"])] = np.nan
    kwargs = {"gravity_m_s2": inp["g"]} if "g" in inp else {}
    m = intensity_measures(t, a, **kwargs)
    return {"PGA": m.pga_m_s2, "Ia": m.arias_intensity_m_s, "CAV": m.cav_m_s,
            "D5_95": m.significant_duration_5_95_s}


_READER_UNITS = {
    "file": "-", "units": "-", "a0": "m/s2", "a1": "m/s2", "a2": "m/s2", "dt": "s",
    "npts": "-", "PGA": "m/s2", "PGA_g": "g",
}


@adapter("ascii_record", _READER_UNITS)
def _ascii_record(inp: dict) -> dict:
    """read_ascii_accelerogram on a committed file under records/."""
    from digitalmodel.seismic import read_ascii_accelerogram

    r = read_ascii_accelerogram(RECORDS / inp["file"], units=inp.get("units"))
    a = r.acceleration_m_s2
    return {"a0": float(a[0]), "a1": float(a[1]), "a2": float(a[2]), "dt": r.dt_s,
            "npts": r.npts, "PGA": r.pga_m_s2, "PGA_g": r.pga_g}


_KIN_UNITS = {
    "dt": "s", "duration": "s", "A": "m/s2", "baseline": "-", "v_end": "m/s", "d_end": "m",
    "offset": "m/s2", "nan_at": "-",
}


@adapter("kinematics", _KIN_UNITS)
def _kinematics(inp: dict) -> dict:
    """compute_kinematics on a generated constant record; end values.

    ``nan_at`` sets that sample to NaN. The record is built directly, not read
    from a file, so a refusal can only come from compute_kinematics itself.
    """
    from pathlib import Path as _Path

    from digitalmodel.seismic import AccelerogramRecord
    from digitalmodel.seismic.response_spectrum import calculations

    t = _time(inp)
    a = np.full(t.size, float(inp["A"]))
    if "nan_at" in inp:
        a[int(inp["nan_at"])] = np.nan
    record = AccelerogramRecord(t, a, "m_s2", _Path("generated"), "-")
    r = calculations.compute_kinematics(record, baseline=inp.get("baseline"))
    end = r.timeseries.iloc[-1]
    return {"v_end": float(end["velocity_m_s"]), "d_end": float(end["displacement_m"]),
            "offset": r.processing_chain[0].get("offset_m_s2")}


# ---------------------------------------------------------------------------
# Comparison and reporting
# ---------------------------------------------------------------------------
def _within(actual: Any, expected: Any, tol: dict) -> tuple[bool, float | None]:
    if isinstance(expected, bool) or isinstance(expected, str) or expected is None:
        return actual == expected, None
    if actual is None or isinstance(actual, (str, bool)):
        return False, None
    actual = float(actual)
    if math.isinf(expected):
        return actual == expected, None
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
    expected_error = case["expected"].get("raises")
    try:
        outputs = _call(case)
        if expected_error is not None:
            outputs["raises"] = None
    except Exception as exc:  # noqa: BLE001 - a crash is reported, or is the expected outcome
        if expected_error is None:
            raise
        cls = getattr(builtins, expected_error)
        outputs = {name: None for name in case["expected"]}
        outputs["raises"] = expected_error if isinstance(exc, cls) else type(exc).__name__
        pattern = case.get("raises_match")
        if pattern is not None and not re.search(pattern, str(exc)):
            outputs["raises"] = f"{type(exc).__name__}: {exc}"
    rows = []
    for name, expected in case["expected"].items():
        ok, rel = _within(outputs[name], expected, _tolerance_for(case, name))
        rows.append({"output": name, "expected": expected, "actual": outputs[name],
                     "rel_error": rel, "passes": ok})
    return {"id": case["id"], "passes": all(r["passes"] for r in rows), "rows": rows,
            "assumed": bool(case.get("assumed"))}


def _call(case: dict) -> dict:
    """Run the case's call or adapter; return output name -> value."""
    names = [n for n in case["expected"] if n != "raises"]
    if "adapter" in case:
        fn, _ = ADAPTERS[case["adapter"]]
        result = fn({k: _build(v) for k, v in case["inputs"].items()})
        return {name: result[name] for name in names}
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
    return {name: _extract(result, paths.get(name, name if paths else ""))
            for name in names}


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


def score(results: list[dict]) -> tuple[int, int]:
    """(passed, scored): assumed cases are kept out of both."""
    scored = [r for r in results if not r.get("assumed")]
    return sum(r["passes"] for r in scored), len(scored)


def report(results: list[dict], out=sys.stdout) -> int:
    passed, scored = score(results)
    for r in results:
        tag = ("PASS" if r["passes"] else "FAIL") + ("*" if r.get("assumed") else " ")
        if "error" in r:
            print(f"{tag}  {r['id']}: {r['error']}", file=out)
            continue
        worst = max((row["rel_error"] or 0.0 for row in r["rows"]), default=0.0)
        print(f"{tag}  {r['id']}  max rel error {worst:.2e}", file=out)
        for row in r["rows"]:
            if not row["passes"]:
                print(f"        {row['output']}: expected {_fmt(row['expected'])}, "
                      f"got {_fmt(row['actual'])}", file=out)
    assumed = len(results) - scored
    print(f"\n{passed}/{scored} cases pass", file=out)
    if assumed:
        print(f"{assumed} assumed cases (*) not scored", file=out)
    return passed


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--cases", type=Path, default=DEFAULT_CASES)
    parser.add_argument("--id", action="append", help="run only these case ids")
    parser.add_argument("--strict", action="store_true", help="exit 1 if any case fails")
    args = parser.parse_args(argv)
    cases = load_cases(args.cases)
    if args.id:
        unknown = sorted(set(args.id) - {c["id"] for c in cases})
        if unknown:
            parser.error(f"unknown case id(s): {', '.join(unknown)}")
        cases = [c for c in cases if c["id"] in set(args.id)]
    results = run(cases)
    passed = report(results)
    return 1 if args.strict and passed < score(results)[1] else 0


if __name__ == "__main__":
    sys.exit(main())
