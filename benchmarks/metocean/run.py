"""Run the metocean benchmark (wave spectra, extreme values, contours, persistence, profiles).

Every case in ``cases.yaml`` goes through the public API of its module. The
script prints one line per case (PASS or FAIL, worst error against tolerance)
and a pass count. Copied from benchmarks/geotechnical/run.py (itself from
benchmarks/hydrodynamics/run.py): the same case format with ``int64``,
``int_array``, ``raises`` and ``assumed`` (below).

Usage::

    python benchmarks/metocean/run.py [--cases PATH] [--id CASE_ID ...]

Exit status is 0 when the run completes, whatever the pass count: a failing
case is a finding to report, not a broken benchmark. ``--strict`` exits 1 when
any case fails. An ``--id`` that names no case is refused (exit 2).

Case format (see cases.yaml for the full description):

* ``call``: ``"package.module:function"`` or ``"package.module:Class.method"``.
* ``instance``: constructor spec for a method or property call.
* ``args`` / ``kwargs``: inputs. A value ``{new: "module:Callable", args, kwargs}``
  calls a class or function and passes the result; ``{const: "module:NAME"}``
  reads a module constant; ``{attr: NAME, of: SPEC}`` is an attribute (for
  example a bound method) of a built object; ``{item: KEY, of: SPEC}`` is
  ``SPEC[KEY]`` (an entry of the wind code-value register); ``{array: [...]}`` is a numpy array;
  ``{linspace: [start, stop, num]}`` is ``numpy.linspace``; ``{int64: n}`` is
  ``numpy.int64(n)``, ``{int_array: [...]}`` an int64 array and
  ``{int32_array: [...]}`` an int32 array, for the NumPy integer cases. YAML ``.nan`` is a NaN.
* ``adapter``: name of an adapter below, for cases whose inputs need more than
  one call (a spectrum built, then reduced to periods). It prepares ``inputs``,
  calls the generator named in ``function`` and reduces the result to a dict of
  outputs. A ``raises`` case through an adapter makes the generator call only.
* ``outputs``: output name -> path into the result. Path steps are separated
  by ``.``; a step is an attribute, a mapping key or an integer index. An
  empty path is the result itself.
* ``expected``: output name -> expected value (number, string, bool or null).
  ``{raises: ValueError}`` expects the call to refuse its input with that
  exception class; any other exception, or a returned value, fails the case.
* ``assumed: true``: the expected value could not be confirmed from two
  sources. The case runs and is reported, but it is kept out of the score.
* ``tolerance``: ``{rel: x}`` and/or ``{abs: x}``; a mapping keyed by output
  name overrides it for that output.
* ``units``: unit of every kwarg or adapter input and every expected output.
"""

from __future__ import annotations

import argparse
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
        if "item" in value:
            return _build(value["of"])[value["item"]]
        if "array" in value:
            return np.asarray(value["array"], dtype=float)
        if "linspace" in value:
            start, stop, num = value["linspace"]
            return np.linspace(float(start), float(stop), int(num))
        if "int64" in value:
            return np.int64(value["int64"])
        if "int_array" in value:
            return np.asarray(value["int_array"], dtype=np.int64)
        if "int32_array" in value:
            return np.asarray(value["int32_array"], dtype=np.int32)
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
ADAPTERS: dict[str, tuple[Callable[[dict], Callable[[], Any]], Callable[[dict, Any], dict], dict]] = {}
# adapter name -> "module:path.{kind}", the full target of the generator it calls
ADAPTER_TARGETS: dict[str, str] = {}


def adapter(name: str, units: dict[str, str], reduce: Callable[[dict, Any], dict],
            target: str):
    """Register an adapter in two steps.

    The decorated function prepares every input and returns the generator call
    (the function the case names), not yet made. ``reduce`` turns what the
    generator returned into the outputs. A ``raises`` case only makes the
    generator call, so an error in a later reducer cannot pass for the refusal.
    ``target`` is the full ``module:path`` of the generator, with ``{kind}`` for
    the case's ``kind``; a refusal case must name exactly that target.
    """
    def register(generate):
        ADAPTERS[name] = (generate, reduce, units)
        ADAPTER_TARGETS[name] = target
        return generate
    return register


_SPECTRUM_UNITS = {
    "kind": "-", "hs": "m", "tp": "s", "gamma": "-", "n_points": "-", "freq_max": "rad/s",
    "Hs": "m", "Tz": "s", "T01": "s", "Te": "s", "Tp_peak": "s", "power": "W/m",
}


def _reduce_wave_spectra(inp: dict, generated: Any) -> dict:
    from digitalmodel.hydrodynamics.wave_spectra import WaveSpectra

    ws = WaveSpectra()
    w, s = generated
    out = {"Hs": ws.significant_height_from_spectrum(w, s)}
    if out["Hs"] > 0:
        m0, m1 = ws.spectral_moment(w, s, 0), ws.spectral_moment(w, s, 1)
        out.update({
            "Tz": ws.zero_crossing_period_from_spectrum(w, s),
            "Te": ws.energy_period_from_spectrum(w, s),
            "T01": 2 * math.pi * m0 / m1,
            "Tp_peak": 2 * math.pi / ws.peak_frequency_from_spectrum(w, s),
            "power": ws.wave_power(w, s),
        })
    return out


@adapter("wave_spectra", _SPECTRUM_UNITS, _reduce_wave_spectra,
         "digitalmodel.hydrodynamics.wave_spectra:WaveSpectra.{kind}")
def _wave_spectra(inp: dict) -> Callable[[], Any]:
    """Build a spectrum with hydrodynamics.wave_spectra.WaveSpectra, then reduce it.

    ``kind`` is jonswap, pierson_moskowitz, bretschneider or issc; the module's
    default grid is used unless ``n_points`` or ``freq_max`` is given. The
    periods come from the module's own reducers: Tz from
    zero_crossing_period_from_spectrum, Te from energy_period_from_spectrum,
    T01 = 2 pi m0 / m1 from spectral_moment, Tp_peak from
    peak_frequency_from_spectrum and power from wave_power.
    """
    from digitalmodel.hydrodynamics.wave_spectra import WaveSpectra

    generator = getattr(WaveSpectra(), inp["kind"])
    kwargs = {k: _build(inp[k]) for k in ("n_points", "freq_max") if k in inp}
    if inp["kind"] == "jonswap":
        kwargs["gamma"] = inp.get("gamma", 3.3)
    hs, tp = _build(inp["hs"]), inp["tp"]
    return lambda: generator(hs, tp, **kwargs)


_ORCAWAVE_UNITS = {
    "kind": "-", "hs": "m", "tp": "s", "tz": "s", "gamma": "-", "w_min": "rad/s",
    "w_max": "rad/s", "n": "-", "m0": "m2", "Hm0": "m", "Tz": "s", "T01": "s",
}


def _reduce_orcawave(inp: dict, s: Any) -> dict:
    from digitalmodel.orcawave import wave_spectrum as ow

    w = np.linspace(inp["w_min"], inp["w_max"], int(inp["n"]))
    moments = ow.compute_spectral_moments(w, s)
    periods = ow.spectral_periods(moments)
    return {"m0": moments.m0, "Hm0": 4 * math.sqrt(moments.m0), "Tz": periods["Tz"],
            "T01": periods["T01"]}


@adapter("orcawave_spectrum", _ORCAWAVE_UNITS, _reduce_orcawave,
         "digitalmodel.orcawave.wave_spectrum:{kind}")
def _orcawave_spectrum(inp: dict) -> Callable[[], Any]:
    """Evaluate an orcawave.wave_spectrum shape on a uniform grid, then reduce it.

    ``kind`` is pierson_moskowitz, jonswap or issc_spectrum (issc takes ``tz``).
    Moments come from compute_spectral_moments and periods from spectral_periods.
    The module attribute is looked up when the call is made, so a patched
    generator is the one scored.
    """
    from digitalmodel.orcawave import wave_spectrum as ow

    w = np.linspace(inp["w_min"], inp["w_max"], int(inp["n"]))
    kind, hs = inp["kind"], inp["hs"]
    if kind == "issc_spectrum":
        args = (w, hs, inp["tz"])
    elif kind == "jonswap":
        args = (w, hs, inp["tp"], inp.get("gamma", 3.3))
    else:
        args = (w, hs, inp["tp"])
    getattr(ow, kind)  # an unknown kind is a broken case, found while preparing
    return lambda: getattr(ow, kind)(*args)


_STATISTICS_UNITS = {
    "kind": "-", "start": "-", "step_hours": "h", "values": "m", "field": "-", "parameter": "-",
    "thresholds": "m", "years": "-", "maxima": "m", "first_year": "-", "last_year": "-",
    "peaks": "-", "threshold": "m", "return_periods": "yr", "distribution": "-",
    "declustering": "-",
}


def _reduce_statistics(inp: dict, result: Any) -> dict:
    """Flatten {T: level} to T<T>, and {threshold: {year: hours}} to below_<thr>_<year>."""
    out = {}
    for key, value in result.items():
        # Retain compact labels such as T10 only when they round-trip.
        label = f"{key:g}"
        if float(label) != key:
            label = repr(float(key))
        if isinstance(value, dict):
            out.update({f"below_{label}_{year}": hours for year, hours in value.items()})
        else:
            out[f"T{label}"] = value
    return out


@adapter("metocean_statistics", _STATISTICS_UNITS, _reduce_statistics,
         "digitalmodel.data_systems.metocean_statistics:{kind}")
def _metocean_statistics(inp: dict) -> Callable[[], Any]:
    """Prepare a statistics case without changing which observations it supplies.

    Hourly records start at an ISO timestamp with a positive step in hours.
    Values and thresholds are finite real measurements in the same units.
    Annual years and maxima are equally long positional sequences, paired
    on 1 July. POT peaks are [day, finite value] pairs on distinct days in
    the inclusive calendar years, with zero elsewhere. Use a date or an
    ISO calendar or week date string including the day. Years are integers.

    The statistics functions enforce finite observations and bounds, return
    periods above one year, valid distributions and positive declustering
    durations (pandas offset strings). Preserve deliberate NaN observations
    and Boolean thresholds for the statistics functions' refusal cases.
    """
    from datetime import date, datetime, timedelta

    import pandas as pd

    from digitalmodel.common import validate
    from digitalmodel.data_systems import metocean_statistics as ms

    kind = inp["kind"]
    func = getattr(ms, kind)
    if kind == "hours_below_threshold":
        start = datetime.fromisoformat(inp["start"])
        step = timedelta(hours=validate.positive("step_hours", inp["step_hours"]))
        field = inp.get("field", "hs")
        records = [{"timestamp": start + i * step, field: validate.real("values", _build(v))}
                   for i, v in enumerate(inp["values"])]
        thresholds = _build(inp["thresholds"])
        # Keep the original types (including the Boolean refusal fixture).
        for bound in thresholds:
            if not isinstance(bound, bool):
                validate.finite("thresholds", bound)
        kwargs = {"parameter": inp.get("parameter", field), "thresholds": thresholds}
        return lambda: func(records, **kwargs)
    periods = validate.finite_values("return_periods", _build(inp["return_periods"]))
    if periods.ndim != 1:
        raise ValueError("return_periods must be a sequence")
    if kind == "annual_maxima_return_levels":
        years, maxima = inp["years"], inp["maxima"]
        if not all(isinstance(col, (list, tuple, np.ndarray)) for col in (years, maxima)):
            raise ValueError("years and maxima must be positional sequences")
        if len(years) != len(maxima):
            raise ValueError("years and maxima must have equal lengths")
        years = validate.finite_values("years", years)
        if years.ndim != 1 or not all(year.is_integer() for year in years):
            raise ValueError("years must be integers")
        index = pd.DatetimeIndex([date(int(year), 7, 1) for year in years])
        values = [validate.real("maximum", _build(value)) for value in maxima]
        series = pd.Series(values, index=index, dtype=float)
        return lambda: func(series, periods, distribution=inp["distribution"])
    first = validate.finite("first_year", inp["first_year"])
    last = validate.finite("last_year", inp["last_year"])
    if not (first.is_integer() and last.is_integer() and first <= last):
        raise ValueError("first_year and last_year must be ordered integer years")
    index = pd.date_range(date(int(first), 1, 1), date(int(last), 12, 31), freq="D")
    series = pd.Series(0.0, index=index)
    seen = set()
    for day, value in inp["peaks"]:
        try:
            # fromisoformat defaults a bare ISO week to Monday.
            if isinstance(day, str):
                if re.fullmatch(r"\d{4}-?W\d{2}", day):
                    raise ValueError
                day = date.fromisoformat(day)
            elif not isinstance(day, date) or isinstance(day, datetime):
                raise ValueError
            stamp = pd.Timestamp(day)
        except ValueError as exc:
            raise ValueError(f"expected a complete peak date, got {day!r}") from exc
        if stamp not in index or stamp in seen:
            raise ValueError(f"peak date must be unique and within the record, got {day!r}")
        seen.add(stamp)
        series[stamp] = validate.finite("peak value", value)
    threshold = validate.finite("threshold", _build(inp["threshold"]))
    declustering = inp.get("declustering", "48h")
    if not isinstance(declustering, str) or pd.isna(pd.Timedelta(declustering)):
        raise ValueError("declustering must be a duration string")
    return lambda: func(series, threshold, periods, distribution=inp["distribution"],
                        declustering=declustering)


def _run_adapter(case: dict) -> dict:
    generate, reduce, _ = ADAPTERS[case["adapter"]]
    inputs = dict(case["inputs"])
    return reduce(inputs, generate(inputs)())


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
        declared = ADAPTERS[case["adapter"]][2]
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


def _outcome_of_refusal(case: dict) -> dict:
    """Run a ``raises`` case: the outcome is the exception class, or what came back.

    The inputs are built first, outside the comparison: an error while building
    them is a broken case (reported as a crash), not the refusal under test.
    """
    try:
        call = _prepare(case)
    except Exception as exc:
        raise RuntimeError(f"input construction failed: {type(exc).__name__}: {exc}") from exc
    try:
        result = call()
    except Exception as exc:  # the class is compared with the expected one
        return {"raises": type(exc).__name__}
    shown = repr(result)
    return {"raises": f"no exception; returned {shown[:160]}"}


def _prepare(case: dict) -> Callable[[], Any]:
    """Build every input of a case; return the call under test, not yet made.

    For an adapter case this is the generator call alone (the function the case
    names); the reduction is not part of a refusal test.
    """
    if "adapter" in case:
        generate = ADAPTERS[case["adapter"]][0]
        inputs = dict(case["inputs"])
        kind = inputs.get("kind")
        if not isinstance(kind, str):
            raise ValueError(f"a refusal case through adapter {case['adapter']!r} needs a "
                             f"string kind, not {kind!r}")
        selected = ADAPTER_TARGETS[case["adapter"]].format(kind=kind)
        if case.get("function") != selected:
            raise ValueError(f"a refusal case through adapter {case['adapter']!r} must name "
                             f"the generator it calls, {selected!r}, not "
                             f"{case.get('function')!r}")
        return generate(inputs)
    target = case["call"]
    args = [_build(v) for v in case.get("args", [])]
    kwargs = {k: _build(v) for k, v in case.get("kwargs", {}).items()}
    if "instance" in case:
        _module, _, attr = target.partition(":")
        _cls, _, member = attr.rpartition(".")
        obj = getattr(_build(case["instance"]), member)
        return (lambda: obj(*args, **kwargs)) if callable(obj) else (lambda: obj)
    func = _resolve(target)
    return lambda: func(*args, **kwargs)


def _call(case: dict) -> Any:
    return _prepare(case)()


def run_case(case: dict) -> dict:
    """Run one case; return its outputs, comparison rows and verdict."""
    _check_units(case)
    for key in ("args", "kwargs", "inputs", "expected", "instance"):
        _no_numeric_strings(case.get(key), key)
    if "raises" in case["expected"]:
        if len(case["expected"]) != 1:
            raise ValueError("a raises case expects nothing else")
        outputs = _outcome_of_refusal(case)
    elif "adapter" in case:
        result = _run_adapter(case)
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
            "assumed": bool(case.get("assumed", False))}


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
                            "assumed": bool(case.get("assumed", False))})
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
    print(f"\n{passed}/{len(scored)} cases pass", file=out)
    if len(scored) < len(results):
        print(f"{len(results) - len(scored)} assumed cases run but not scored", file=out)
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
    scored = sum(not r.get("assumed") for r in results)
    return 1 if args.strict and passed < scored else 0


if __name__ == "__main__":
    sys.exit(main())
