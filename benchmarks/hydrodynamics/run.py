"""Run the hydrodynamics benchmark (waves, dispersion, Morison, coefficients, RAOs, currents).

Every case in ``cases.yaml`` goes through the public API of its module. The
script prints one line per case (PASS or FAIL, worst error against tolerance)
and a pass count.

Usage::

    python benchmarks/hydrodynamics/run.py [--cases PATH] [--id CASE_ID ...]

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
# Adapters: cases that need more than one call
# ---------------------------------------------------------------------------
ADAPTERS: dict[str, tuple[Callable[[dict], dict], dict]] = {}


def adapter(name: str, units: dict[str, str]):
    def register(fn):
        ADAPTERS[name] = (fn, units)
        return fn
    return register


_WAVE_UNITS = {
    "H": "m", "T": "s", "d": "m", "z": "m", "theta_deg": "deg", "stretching": "-",
    "order": "-", "k": "1/m", "L": "m", "c": "m/s", "crest": "m", "trough": "m",
    "u": "m/s", "dudt": "m/s2", "u_crest_z": "m/s", "u_crest_surface": "m/s",
}


@adapter("stream_function", _WAVE_UNITS)
def _stream_function(inp: dict) -> dict:
    """Steady nonlinear wave by Fourier stream function; kinematics under the crest."""
    from digitalmodel.wave_loads.theory import StreamFunctionWave

    wave = StreamFunctionWave(inp["H"], inp["T"], inp["d"], order=inp.get("order", 18))
    crest = wave.top(0.0)
    u_z, _ = wave.kinematics(0.0, np.array([inp.get("z", 0.0)]))
    u_s, _ = wave.kinematics(0.0, np.array([crest]))
    return {"k": wave.k, "L": wave.wavelength, "c": wave.celerity, "crest": crest,
            "trough": float(wave.surface(math.pi)), "u_crest_z": float(u_z[0]),
            "u_crest_surface": float(u_s[0])}


@adapter("airy", _WAVE_UNITS)
def _airy(inp: dict) -> dict:
    """Linear wave: horizontal velocity and local acceleration at (theta, z)."""
    from digitalmodel.wave_loads.theory import AiryWave

    wave = AiryWave(inp["H"], inp["T"], inp["d"], inp.get("stretching", "none"))
    u, dudt = wave.kinematics(math.radians(inp["theta_deg"]), np.array([inp["z"]]))
    return {"u": float(u[0]), "dudt": float(dudt[0]), "k": wave.k, "L": wave.wavelength,
            "c": wave.celerity}


_MORISON_UNITS = {
    "H": "m", "T": "s", "d": "m", "D": "m", "Cd": "-", "Cm": "-", "U": "m/s",
    "stretching": "-", "rho": "kg/m3", "F": "N", "M": "N m", "phase_F_deg": "deg",
}


@adapter("morison_member", _MORISON_UNITS)
def _morison_member(inp: dict) -> dict:
    """Airy wave (optionally with a uniform current) on a vertical cylinder, seabed to surface."""
    from digitalmodel.current_loads.profiles import slab_profile
    from digitalmodel.wave_loads.loads import morison_member_load
    from digitalmodel.wave_loads.theory import AiryWave

    wave = AiryWave(inp["H"], inp["T"], inp["d"], inp.get("stretching", "none"))
    current = slab_profile(inp["U"], inp["d"]) if inp.get("U") else None
    r = morison_member_load(wave, inp["D"], inp["Cd"], inp["Cm"], current=current,
                            rho=inp.get("rho", 1025.0))
    return {"F": r.base_shear, "M": r.overturning_moment,
            "phase_F_deg": math.degrees(r.base_shear_phase)}


_SPECTRUM_UNITS = {
    "Hs": "m", "Tp": "s", "gamma": "-", "freq_min": "rad/s", "freq_max_over_wp": "-",
    "n_points": "-", "Tz_over_Tp": "-", "T1_over_Tp": "-", "Hs_out": "m",
}


@adapter("wave_spectra_periods", _SPECTRUM_UNITS)
def _wave_spectra_periods(inp: dict) -> dict:
    """Spectrum from WaveSpectra, reduced by its own period and height helpers."""
    from digitalmodel.hydrodynamics.wave_spectra import WaveSpectra

    ws = WaveSpectra()
    wp = 2 * math.pi / inp["Tp"]
    kwargs = dict(freq_min=inp["freq_min"], freq_max=inp["freq_max_over_wp"] * wp,
                  n_points=inp["n_points"])
    if "gamma" in inp:
        w, s = ws.jonswap(inp["Hs"], inp["Tp"], gamma=inp["gamma"], **kwargs)
    else:
        w, s = ws.pierson_moskowitz(inp["Hs"], inp["Tp"], **kwargs)
    m0 = ws.spectral_moment(w, s, 0)
    m1 = ws.spectral_moment(w, s, 1)
    return {"Tz_over_Tp": ws.zero_crossing_period_from_spectrum(w, s) / inp["Tp"],
            "T1_over_Tp": 2 * math.pi * m0 / m1 / inp["Tp"],
            "Hs_out": ws.significant_height_from_spectrum(w, s)}


_RESPONSE_UNITS = {
    "rao": "m/m", "S": "m2 s", "w_min": "rad/s", "w_max": "rad/s", "n": "-",
    "m0": "m2", "m2": "m2/s2", "m4": "m2/s4", "s13": "m",
}


@adapter("response_moments", _RESPONSE_UNITS)
def _response_moments(inp: dict) -> dict:
    """Flat wave spectrum times a constant RAO, then seakeeping moments."""
    from digitalmodel.hydrodynamics import seakeeping as sk

    w = np.linspace(inp["w_min"], inp["w_max"], int(inp["n"]))
    response = sk.compute_response_spectrum(np.full(w.size, inp["rao"]), np.full(w.size, inp["S"]))
    m = sk.spectral_moments(w, response, [0, 2, 4])
    return {"m0": m[0], "m2": m[2], "m4": m[4], "s13": sk.significant_amplitude(m[0])}


_DIFFRACTION_UNITS = {
    "result": "-", "w": "rad/s", "A33": "kg", "B33": "N s/m", "Tn_heave": "s",
    "displacement": "m3", "waterplane_area": "m2", "C33": "N/m", "C44": "N m/rad",
}
DIFFRACTION_RESULTS = HERE / "diffraction"


@adapter("diffraction_result", _DIFFRACTION_UNITS)
def _diffraction_result(inp: dict) -> dict:
    """Committed common-schema result of one diffraction program, read at one frequency.

    The files come from diffraction/generate_cylinder.py (Capytaine, pyHAMS);
    licensed-program results join them under #1825.
    """
    import json
    import numbers

    def positive_finite(v) -> bool:  # NumPy scalars count; bool, NaN and inf do not
        return isinstance(v, numbers.Real) and not isinstance(v, bool) and math.isfinite(v) and v > 0

    # Check before matching: a NaN wins min() (every comparison with it is false)
    # and a NaN distance passes the "> 1e-9" test, so another frequency would be read.
    if not positive_finite(inp["w"]):
        raise ValueError(f"{inp['result']}: omega {inp['w']!r} is not a positive finite number")
    data = json.loads((DIFFRACTION_RESULTS / f"{inp['result']}.json").read_text(encoding="utf-8"))
    bad = [t for t in data["periods_s"] if not positive_finite(t)]
    if bad or not data["periods_s"]:
        raise ValueError(f"{inp['result']}: periods_s holds invalid periods {bad!r}")
    omegas = [2 * math.pi / t for t in data["periods_s"]]
    i = min(range(len(omegas)), key=lambda j: abs(omegas[j] - inp["w"]))
    if abs(omegas[i] - inp["w"]) > 1e-9:
        raise ValueError(f"{inp['result']}: omega {inp['w']} rad/s is not on the grid")
    out = {"A33": data["added_mass"]["heave"][i], "B33": data["damping"]["heave"][i],
           "Tn_heave": data["natural_periods_s"]["heave"]}
    hs = data.get("hydrostatics") or {}
    out.update({"displacement": hs.get("displacement_m3"), "waterplane_area": hs.get("waterplane_area_m2"),
                "C33": hs.get("C33"), "C44": hs.get("C44")})
    return out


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
