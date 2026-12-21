#!/usr/bin/env python3
"""Static audit of unit suffixes across call borders in ``src/digitalmodel`` (#5434).

For every call to a function name that is defined exactly once in the package,
each argument is paired with its parameter (by position or keyword). When both
names end in a unit suffix (``_mm``, ``_kn``, ``_psi``, ``_te_m`` ...) and the
units differ, the call is reported with the factor between the two units, or
as a dimension mismatch. A unit change at a border is the defect class of
#5429 and #5428 (kg/m read as N/m, te/m read as kg/m).

Bare suffixes that also name non-units are not used: ``_s``, ``_t``, ``_h``,
``_n``, ``_min`` and ``_max``. Names resolved through ``getattr``, ``**kwargs``
or dictionaries are outside this static check.

Usage: python scripts/audits/unit_borders.py [--json OUT]
"""

from __future__ import annotations

import argparse
import ast
from collections import defaultdict
from dataclasses import asdict, dataclass
import json
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = ROOT / "src" / "digitalmodel"

# suffix -> (dimension, factor to SI). Dimension labels are only compared.
UNITS = {
    "mm": ("length", 1e-3), "cm": ("length", 1e-2), "m": ("length", 1.0),
    "km": ("length", 1e3), "in": ("length", 0.0254), "ft": ("length", 0.3048),
    "kn": ("force", 1e3), "mn": ("force", 1e6), "kip": ("force", 4448.2216),
    "kips": ("force", 4448.2216), "lbf": ("force", 4.4482216), "tonf": ("force", 9964.016),
    "pa": ("pressure", 1.0), "kpa": ("pressure", 1e3), "mpa": ("pressure", 1e6),
    "gpa": ("pressure", 1e9), "psi": ("pressure", 6894.757), "ksi": ("pressure", 6.894757e6),
    "bar": ("pressure", 1e5),
    "kg": ("mass", 1.0), "te": ("mass", 1e3), "tonne": ("mass", 1e3), "tonnes": ("mass", 1e3),
    "lb": ("mass", 0.45359237), "lbm": ("mass", 0.45359237),
    "deg": ("angle", 0.017453293), "rad": ("angle", 1.0),
    "hz": ("frequency", 1.0), "rad_s": ("angular velocity", 1.0),
    "m_s": ("speed", 1.0), "knots": ("speed", 0.51444444),
    "kg_m": ("mass per length", 1.0), "te_m": ("mass per length", 1e3),
    "n_m": ("force per length", 1.0), "kn_m": ("force per length", 1e3),
    "kg_m3": ("density", 1.0), "te_m3": ("density", 1e3),
    "m2": ("area", 1.0), "mm2": ("area", 1e-6), "in2": ("area", 6.4516e-4),
}
_ORDERED = sorted(UNITS, key=lambda key: (-key.count("_"), -len(key)))


@dataclass(frozen=True)
class Border:
    caller: str
    callee: str
    parameter: str
    argument: str
    parameter_unit: str
    argument_unit: str
    factor: float | None  # argument unit / parameter unit; None for another dimension


def unit_of(name: str | None) -> str | None:
    """Return the unit suffix of an identifier, or None."""
    if not name:
        return None
    low = name.lower().replace("_per_", "_")
    for key in _ORDERED:
        if low.endswith("_" + key) and len(low) > len(key) + 1:
            return key
    return None


def _argument_name(node: ast.AST) -> str | None:
    if isinstance(node, ast.Name):
        return node.id
    if isinstance(node, ast.Attribute):
        return node.attr
    if (isinstance(node, ast.Subscript) and isinstance(node.slice, ast.Constant)
            and isinstance(node.slice.value, str)):
        return node.slice.value
    return None


def _arguments(call: ast.Call):
    """Keep positions until a starred argument, and explicit keywords throughout."""
    for index, argument in enumerate(call.args):
        if isinstance(argument, ast.Starred):
            break
        yield index, _argument_name(argument)
    for keyword in call.keywords:
        if keyword.arg:
            yield keyword.arg, _argument_name(keyword.value)


def scan(package: Path = PACKAGE) -> list[Border]:
    """Return every call border whose argument and parameter units differ."""
    # Resolve calls after seeing all definitions, including duplicates in later
    # files. Keep only argument names and locations so each tree can be released.
    arguments, definitions = [], defaultdict(list)
    for path in sorted(package.rglob("*.py")):
        try:
            tree = ast.parse(path.read_text(encoding="utf-8"))
        except (SyntaxError, UnicodeDecodeError):
            continue
        for node in ast.walk(tree):
            if isinstance(node, (ast.FunctionDef, ast.AsyncFunctionDef)):
                params = [a.arg for a in node.args.posonlyargs + node.args.args]
                if params and params[0] in {"self", "cls"}:
                    params = params[1:]
                definitions[node.name].append((path, node.lineno, params))
            elif isinstance(node, ast.Call):
                func = node.func
                name = func.id if isinstance(func, ast.Name) else (
                    func.attr if isinstance(func, ast.Attribute) else None)
                if name:
                    for slot, argument in _arguments(node):
                        if argument:
                            arguments.append((path, node.lineno, name, slot, argument))

    root = package.parents[1]
    found = []
    for path, line, name, slot, argument in arguments:
        candidates = definitions.get(name, ())
        if len(candidates) != 1:
            continue
        def_path, def_line, params = candidates[0]
        if isinstance(slot, int):
            if slot >= len(params):
                continue
            parameter = params[slot]
        else:
            parameter = slot
        a_unit, p_unit = unit_of(argument), unit_of(parameter)
        if not (a_unit and p_unit) or a_unit == p_unit:
            continue
        (a_dim, a_si), (p_dim, p_si) = UNITS[a_unit], UNITS[p_unit]
        factor = a_si / p_si if a_dim == p_dim else None
        if factor is not None and abs(factor - 1) < 1e-6:
            continue
        found.append(Border(
            f"{path.relative_to(root).as_posix()}:{line}",
            f"{def_path.relative_to(root).as_posix()}:{def_line} {name}",
            parameter, argument, p_unit, a_unit, factor,
        ))
    return found


def main(argv=None) -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--json", type=Path)
    args = parser.parse_args(argv)
    borders = scan()
    for border in borders:
        size = "another dimension" if border.factor is None else f"factor {border.factor:.6g}"
        print(f"{border.caller}: {border.argument} [{border.argument_unit}] -> "
              f"{border.callee}({border.parameter} [{border.parameter_unit}]): {size}")
    if args.json:
        args.json.write_text(json.dumps([asdict(b) for b in borders], indent=2) + "\n",
                             encoding="utf-8")
    print(f"{len(borders)} border(s) with a unit change")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
