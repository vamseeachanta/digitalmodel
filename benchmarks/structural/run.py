"""Run the structural benchmark (members, plates, joints, lifting points).

Every case in ``cases.yaml`` goes through the public API of its module. The
script prints one line per case (PASS or FAIL, worst error against tolerance)
and a pass count.

Usage::

    python benchmarks/structural/run.py [--cases PATH] [--id CASE_ID ...]

Exit status is 0 when the run completes, whatever the pass count: a failing
case is a finding to report, not a broken benchmark. ``--strict`` exits 1 when
any case fails.

Case format (see cases.yaml for the full description):

* ``call``: ``"package.module:function"`` or ``"package.module:Class.method"``.
* ``instance``: constructor spec for a method call.
* ``args`` / ``kwargs``: inputs. A value ``{new: "module:Class", args, kwargs}``
  builds an object; ``{const: "module:NAME"}`` reads a module constant.
* ``adapter``: name of an adapter below, for cases stated in other units than
  the module works in; it takes ``inputs`` and returns a dict of outputs.
* ``outputs``: output name -> path into the result. Path steps are separated
  by ``.``; a step is an attribute, a mapping key, an integer index, or
  ``name=VALUE`` to pick the list item whose ``name`` equals VALUE.
* ``expected``: output name -> expected value (number, string or bool).
* ``tolerance``: ``{rel: x}`` and/or ``{abs: x}``; a mapping keyed by output
  name overrides it for that output.
* ``units``: unit of every input key and every expected output.
"""

from __future__ import annotations

import argparse
import importlib
import math
import sys
import tempfile
from pathlib import Path
from typing import Any, Callable

import yaml

HERE = Path(__file__).resolve().parent
DEFAULT_CASES = HERE / "cases.yaml"

KSI_MPA = 6.894757  # MPa per ksi
INCH_MM = 25.4  # mm per inch
KIP_MN = 1.0 / 224.8089  # MN per kip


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
            cls = _resolve(value["new"])
            return cls(*[_build(v) for v in value.get("args", [])],
                       **{k: _build(v) for k, v in value.get("kwargs", {}).items()})
        if "const" in value:
            return _resolve(value["const"])
        if "citation_basis" in value:
            return _citation_basis(value["citation_basis"])
        return {k: _build(v) for k, v in value.items()}
    if isinstance(value, list):
        return [_build(v) for v in value]
    return value


_TMP_DIRS: list[tempfile.TemporaryDirectory] = []


def _citation_basis(spec: dict) -> Any:
    """A synthetic method basis for stiffened_panel_interaction (arithmetic only).

    The module requires a resolved citation page; the benchmark writes a
    clearly synthetic one in a temporary directory, as its own tests do.
    """
    from digitalmodel.citations.schema import Citation
    from digitalmodel.structural.structural_analysis.stiffened_panel_interaction import (
        validate_panel_method_basis,
    )

    tmp = tempfile.TemporaryDirectory()
    _TMP_DIRS.append(tmp)
    root = Path(tmp.name)
    page = root / "wikis" / "benchmark-method.md"
    page.parent.mkdir(parents=True)
    page.write_text(
        "---\ncode_id: benchmark-method\npublisher: benchmark\nrevision: synthetic\n---\n"
        f"{spec}\n",
        encoding="utf-8",
    )
    citation = Citation("benchmark-method", "benchmark", "synthetic", str(spec),
                        "wikis/benchmark-method.md", source_sibling="generic")
    return validate_panel_method_basis(citation, wiki_root=root)


def _step(obj: Any, step: str) -> Any:
    if "=" in step:
        key, _, wanted = step.partition("=")
        for item in obj:
            value = item.get(key) if isinstance(item, dict) else getattr(item, key, None)
            if str(getattr(value, "value", value)) == wanted:
                return item
        raise KeyError(f"no item with {key}={wanted}")
    if isinstance(obj, (list, tuple)) and step.lstrip("-").isdigit():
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
    return value


# ---------------------------------------------------------------------------
# Adapters: cases stated in SI against modules that work in US units
# ---------------------------------------------------------------------------
ADAPTERS: dict[str, tuple[Callable[[dict], dict], dict]] = {}


def adapter(name: str, units: dict[str, str]):
    def register(fn):
        ADAPTERS[name] = (fn, units)
        return fn
    return register


def _tubular(inp: dict):
    from digitalmodel.structural.jacket_topside.member_checks import TubularSection

    sec = TubularSection(
        outer_diameter=inp["D"] / INCH_MM,
        wall_thickness=inp["t"] / INCH_MM,
        yield_strength=inp["Fy"] / KSI_MPA,
        elastic_modulus=inp.get("E", 200_000.0) / KSI_MPA,
    )
    if inp.get("KL_over_r"):
        sec.effective_length = inp["KL_over_r"] * sec.radius_of_gyration
    if inp.get("KL"):
        sec.effective_length = inp["KL"] * 1000.0 / INCH_MM
    return sec


_MEMBER_UNITS = {
    "D": "mm", "t": "mm", "Fy": "MPa", "E": "MPa", "KL_over_r": "-", "KL": "m",
    "fa": "MPa", "fb": "MPa", "N": "MN", "M": "MN m", "Cm": "-", "is_tension": "-",
    "z": "m", "gamma_w": "MN/m3", "L_unstiffened": "mm", "sf_axial_compression": "-",
    "one_third_increase": "-",
    "Ft": "MPa", "Fa": "MPa", "Fb": "MPa", "Fxe": "MPa", "Fxc": "MPa", "uc": "-",
    "M_geom": "-", "Fhe": "MPa", "fh": "MPa", "uc_hoop": "-", "uc_eq_3_3_4_1": "-",
    "uc_eq_3_3_4_3": "-", "equation": "-", "governing_equation": "-", "passes": "-",
}


@adapter("api2a_member", _MEMBER_UNITS)
def _api2a_member(inp: dict) -> dict:
    """API RP 2A-WSD member checks with SI inputs; stresses returned in MPa."""
    mc = importlib.import_module("digitalmodel.structural.jacket_topside.member_checks")

    sec = _tubular(inp)
    check = inp["check"]
    if check == "tension":
        r = mc.axial_tension_uc(sec, inp["fa"] / KSI_MPA)
        return {"Ft": r.allowable_stress * KSI_MPA, "uc": r.unity_check}
    if check == "compression":
        r = mc.axial_compression_uc(sec, inp.get("fa", 1.0) / KSI_MPA)
        return {"Fa": r.allowable_stress * KSI_MPA, "Fxe": r.details["Fxe"] * KSI_MPA,
                "Fxc": r.details["Fxc"] * KSI_MPA, "equation": r.details["equation"]}
    if check == "bending":
        r = mc.bending_uc(sec, inp.get("fb", 1.0) / KSI_MPA)
        return {"Fb": r.allowable_stress * KSI_MPA}
    if check == "combined":
        area = math.pi / 4 * ((inp["D"] / 1000) ** 2 - ((inp["D"] - 2 * inp["t"]) / 1000) ** 2)
        inertia = math.pi / 64 * ((inp["D"] / 1000) ** 4 - ((inp["D"] - 2 * inp["t"]) / 1000) ** 4)
        modulus = inertia / (inp["D"] / 2000)
        loads = mc.MemberLoads(fa=inp["N"] / area / KSI_MPA, fb=inp["M"] / modulus / KSI_MPA,
                               Cm=inp.get("Cm", 0.85), is_tension=inp.get("is_tension", False))
        r = mc.combined_axial_bending_uc(sec, loads)
        return {"uc": r.unity_check, "governing_equation": r.details["governing_equation"],
                "passes": r.passes}
    if check in ("hydrostatic", "member_checks"):
        loads = mc.MemberLoads(
            fa=inp.get("fa", 0.0) / KSI_MPA, fb=inp.get("fb", 0.0) / KSI_MPA,
            hydrostatic_pressure=inp["gamma_w"] * inp["z"] / KSI_MPA,
            unstiffened_length=inp["L_unstiffened"] / INCH_MM,
            sf_axial_compression=inp.get("sf_axial_compression"),
            one_third_increase=inp.get("one_third_increase", False),
        )
        if check == "member_checks":
            r = mc.member_checks(sec, loads)
        else:
            r = mc.hydrostatic_pressure_checks(sec, loads)
        hoop = r["hydrostatic_collapse"]
        out = {"M_geom": hoop.details["M"], "Fhe": hoop.details["Fhe"] * KSI_MPA,
               "fh": hoop.applied_stress * KSI_MPA, "uc_hoop": hoop.unity_check}
        part = r["axial_pressure"].details.get("3.3.4")
        if part:
            out["uc_eq_3_3_4_1"] = part["uc_eq_3_3_4_1"]
            out["uc_eq_3_3_4_3"] = part["uc_eq_3_3_4_3"]
        if check == "member_checks":
            out["uc"] = r["governing"].unity_check
        return out
    raise ValueError(f"unknown api2a_member check {check!r}")


_JOINT_UNITS = {
    "kind": "-", "D": "in", "T": "in", "d": "in", "t": "in", "theta": "deg", "gap": "in",
    "Fy": "ksi", "P": "kips", "M_ipb": "kip in", "M_opb": "kip in", "classification": "-",
    "Pa": "kips", "Ma_ipb": "kip in", "Ma_opb": "kip in", "uc": "-", "joint_type": "-",
    "D_mm": "mm", "T_mm": "mm", "d_mm": "mm", "t_mm": "mm", "gap_mm": "mm", "Fy_mpa": "MPa",
    "Pa_MN": "MN",
}


@adapter("api2a_joint", _JOINT_UNITS)
def _api2a_joint(inp: dict) -> dict:
    """API RP 2A-WSD Sec. 4.3 simple joint; inputs in in/ksi or mm/MPa."""
    from digitalmodel.structural.jacket_topside import joint_checks as jc

    si = "D_mm" in inp
    conv = (lambda v: v / INCH_MM) if si else (lambda v: v)
    D, T = conv(inp["D_mm" if si else "D"]), conv(inp["T_mm" if si else "T"])
    d, t = conv(inp["d_mm" if si else "d"]), conv(inp["t_mm" if si else "t"])
    fy = inp["Fy_mpa"] / KSI_MPA if si else inp["Fy"]
    gap_key = "gap_mm" if si else "gap"
    kind = inp["kind"]
    n = 1 if kind == "T/Y" else 2
    geom = jc.JointGeometry(
        D, T, [inp.get("theta", 90.0)] * n, [d] * n, [t] * n,
        gap=conv(inp[gap_key]) if gap_key in inp else None,
        braces_on_same_side=(kind != "X"),
    )
    loads = jc.JointLoads(axial_load=inp.get("P", 1.0), ipb_moment=inp.get("M_ipb", 0.0),
                          opb_moment=inp.get("M_opb", 0.0))
    kwargs = {}
    if inp.get("classification"):
        kwargs["classification"] = {inp["classification"]: 1.0}
    r = jc.joint_strength_uc(geom, loads, fy, jc.ChordLoads(0.0, 0.0, 0.0), **kwargs)
    out = {"Pa": r.allowable_axial, "Ma_ipb": r.allowable_ipb_moment,
           "Ma_opb": r.allowable_opb_moment, "uc": r.unity_check,
           "joint_type": r.joint_type.value, "Pa_MN": r.allowable_axial * KIP_MN}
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
    error = actual - expected
    rel = abs(error) / abs(expected) if expected else math.inf if error else 0.0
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
        keys |= set(case.get("inputs", {})) - {"check"}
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
            module, _, attr = target.partition(":")
            _cls, _, method = attr.rpartition(".")
            func = getattr(_build(case["instance"]), method)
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
    for tmp in _TMP_DIRS:
        tmp.cleanup()
    return 1 if args.strict and passed < len(results) else 0


if __name__ == "__main__":
    sys.exit(main())
