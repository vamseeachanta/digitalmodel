#!/usr/bin/env python3
"""Write pytest checks for one numeric argument of a pure Python function.

Run from the project root. The JSON record names a top-level function in
src/ or the project root, the argument to vary and any fixed keyword arguments.
Generation reads the signature without importing or calling the target.
Run the resulting tests only against trusted project code.

Supply three nonzero samples in order of magnitude (small, typical, large).
The domain controls whether zero and the opposite sign are legal. Invalid
inputs must raise ValueError. Choose real, positive, negative, nonnegative
or nonpositive. Set array to true for elementwise NumPy APIs. Supply rtol
for array, scale or symmetry comparisons (relative tolerance, zero absolute).
Each result must be a finite real number or array: a numpy.ma result, even
with no masked entry, fails, as do boolean, time, text and complex results.

Optional properties:
  monotonic   increasing, decreasing, nondecreasing or nonincreasing
  scale       {"input": k, "output": m} means f(k*x) = m*f(x) at typical x
  symmetry    even or odd under sign reversal (real domain only)

Example with synthetic inputs:
  python scripts/reusable/property_tests.py examples/property_tests/column.json tests/test_column_properties.py
  python -m pytest tests/test_column_properties.py
"""

import argparse
import ast
import json
import keyword
import math
import re
from pathlib import Path

ORDER = {
    "increasing": "<",
    "decreasing": ">",
    "nondecreasing": "<=",
    "nonincreasing": ">=",
}
DOMAINS = ("real", "nonnegative", "positive", "nonpositive", "negative")


def unique_keys(pairs):
    obj = {}
    for key, value in pairs:
        if key in obj:
            raise ValueError(f"duplicate key {key!r}")
        obj[key] = value
    return obj


def identifier(name):
    if not isinstance(name, str) or not name.isidentifier() or keyword.iskeyword(name):
        raise ValueError(f"invalid Python identifier {name!r}")


def check_signature(target, supplied):
    """Check direct definitions only. Importing an input path can run arbitrary code."""
    if not isinstance(target, str) or "." not in target:
        raise ValueError("function must be a dotted module.function name")
    *module, name = target.split(".")
    for part in (*module, name):
        identifier(part)
    for root in (Path("src"), Path(".")):
        base = root.joinpath(*module)
        path = base / "__init__.py" if base.is_dir() else base.with_suffix(".py")
        if path.is_file() and path.resolve().is_relative_to(Path.cwd()):
            break
    else:
        raise ValueError(f"cannot find local module for {target}")

    tree = ast.parse(path.read_bytes(), filename=str(path))
    for node in tree.body:
        if isinstance(node, ast.FunctionDef) and node.name == name:
            args = node.args
            break
    else:
        raise ValueError(f"no top-level function {name} in {path}")

    allowed = {a.arg for a in args.args + args.kwonlyargs}
    positional = args.posonlyargs + args.args
    required = {a.arg for a in positional[: len(positional) - len(args.defaults)]}
    required.update(
        a.arg
        for a, default in zip(args.kwonlyargs, args.kw_defaults)
        if default is None
    )
    if supplied - allowed or required - supplied:
        raise ValueError(
            f"{target}: unknown keywords {sorted(supplied - allowed)}, "
            f"missing arguments {sorted(required - supplied)}"
        )


def number(value, field):
    if type(value) not in (int, float) or not math.isfinite(value):
        raise ValueError(f"{field} must be a finite number")
    if isinstance(value, int) and float(value) != value:
        raise ValueError(f"{field} loses precision as a float")
    return float(value)


def validate(record):
    required = {"function", "vary", "fixed", "domain", "samples", "array"}
    if not isinstance(record, dict):
        raise ValueError("expected a JSON object")
    missing = required - record.keys()
    extra = record.keys() - required - {"monotonic", "scale", "symmetry", "rtol"}
    if missing or extra:
        raise ValueError(
            f"missing fields {sorted(missing)}, unknown fields {sorted(extra)}"
        )

    vary, fixed = record["vary"], record["fixed"]
    identifier(vary)
    if not isinstance(fixed, dict) or vary in fixed:
        raise ValueError("fixed must be an object excluding the varying argument")
    for key, value in fixed.items():
        identifier(key)
        if not isinstance(value, (str, bool)) and value is not None:
            number(value, key)
    check_signature(record["function"], {vary, *fixed})

    domain = record["domain"]
    if domain not in DOMAINS:
        raise ValueError(f"domain must be one of {DOMAINS}")
    if type(record["array"]) is not bool:
        raise ValueError("array must be true or false")
    if "monotonic" in record and record["monotonic"] not in tuple(ORDER):
        raise ValueError(f"monotonic must be one of {tuple(ORDER)}")
    if "symmetry" in record and (
        domain != "real" or record["symmetry"] not in ("even", "odd")
    ):
        raise ValueError("symmetry requires even or odd and the real domain")

    if record["array"] or "scale" in record or "symmetry" in record or "rtol" in record:
        if not 0 <= number(record.get("rtol"), "rtol") < 1:
            raise ValueError("rtol must be in [0, 1)")

    samples = record["samples"]
    if not isinstance(samples, list) or len(samples) != 3:
        raise ValueError("samples must contain small, typical and large values")
    small, typical, large = [number(x, "sample") for x in samples]
    if not 0 < abs(small) < abs(typical) < abs(large):
        raise ValueError("samples must increase in magnitude from a nonzero value")
    if domain != "real":
        negative = domain in ("negative", "nonpositive")
        if any((x < 0) != negative for x in samples):
            raise ValueError(f"samples outside {domain} domain")

    if "scale" in record:
        scale = record["scale"]
        if not isinstance(scale, dict) or set(scale) != {"input", "output"}:
            raise ValueError("scale requires input and output factors")
        factor = number(scale["input"], "scale input")
        output = number(scale["output"], "scale output")
        scaled = number(typical * factor, "scaled sample")
        if factor <= 0 or output <= 0 or scaled in (0, typical):
            raise ValueError(
                "scale needs positive factors and a distinct nonzero sample"
            )


def render(record):
    validate(record)
    module, name = record["function"].rsplit(".", 1)
    vary, domain = record["vary"], record["domain"]
    samples = [float(x) for x in record["samples"]]
    typical = samples[1]
    valid = samples.copy()
    invalid = ["np.nan", "np.inf", "-np.inf"]
    if domain in ("positive", "negative"):
        invalid.append("0.0")
    else:
        valid.append(0.0)
    if domain != "real":
        invalid.append(repr(-typical))
    if "symmetry" in record:
        valid.extend(-x for x in samples)
    points = sorted(set(valid))
    rtol = record.get("rtol")
    source = f'''"""Generated by property_tests.py for {record["function"]}."""

import numpy as np
import pytest

from digitalmodel.common.validate import finite_values
from {module} import {name} as target

POINTS = {points!r}
FIXED = {dict(sorted(record["fixed"].items()))!r}


def call(value):
    return target({vary}=value, **FIXED)


def checked(raw, value):
    """Return finite real results; refuse masked, boolean, time, text and complex ones."""
    # np.asarray drops a numpy.ma mask and reads the hidden number.
    assert raw is not None and not np.ma.isMaskedArray(raw), (value, raw)
    assert np.asarray(raw).dtype.kind in "iuf", (value, raw)
    try:
        return finite_values("result", raw)
    except ValueError as exc:
        raise AssertionError((value, raw)) from exc


def scalar(value):
    result = checked(call(value), value)
    assert result.shape == (), (value, result)
    return result.item()


@pytest.mark.parametrize("value", POINTS)
def test_limits(value):
    scalar(value)


@pytest.mark.parametrize("value", [{", ".join(invalid)}])
def test_refuses_invalid_{vary}(value):
    with pytest.raises(ValueError):
        call(value)
'''
    if "monotonic" in record:
        op = ORDER[record["monotonic"]]
        source += f"""

@pytest.mark.parametrize("left, right", zip(POINTS, POINTS[1:]))
def test_monotonic(left, right):
    assert scalar(left) {op} scalar(right)
"""
    if "scale" in record:
        scale = record["scale"]
        source += f"""

def test_unit_scaling():
    expected = scalar({typical!r}) * {scale["output"]!r}
    assert np.isfinite(expected)
    assert scalar({typical!r} * {scale["input"]!r}) == pytest.approx(expected, abs=0, rel={rtol!r})
"""
    if "symmetry" in record:
        sign = "-" if record["symmetry"] == "odd" else ""
        source += f"""

@pytest.mark.parametrize("value", {samples!r})
def test_symmetry(value):
    assert scalar(-value) == pytest.approx({sign}scalar(value), abs=0, rel={rtol!r})
"""
        if record["symmetry"] == "odd":
            source += """

def test_symmetry_at_zero():
    assert scalar(0.0) == 0
"""
    if record["array"]:
        source += f"""

def test_array_agrees_with_scalars():
    expected = [scalar(x) for x in POINTS]
    actual = checked(call(np.array(POINTS)), POINTS)
    assert actual.shape == (len(POINTS),)
    np.testing.assert_allclose(actual, expected, rtol={rtol!r}, atol=0)
"""
    return source


def main():
    parser = argparse.ArgumentParser(
        description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter
    )
    parser.add_argument("record", type=Path, help="JSON property record")
    parser.add_argument(
        "output", type=Path, help="new test_*.py in an existing directory"
    )
    parser.add_argument(
        "--dry", action="store_true", help="print source without writing"
    )
    args = parser.parse_args()
    path = args.output
    try:
        if not args.record.is_file():
            raise ValueError(f"missing record file {args.record}")
        record = json.loads(
            args.record.read_text(encoding="utf-8"), object_pairs_hook=unique_keys
        )
        source = render(record)
        compile(source, str(path), "exec")
        if not re.fullmatch(r"test_\w+\.py", path.name) or not path.parent.is_dir():
            raise ValueError("output must be test_*.py in an existing directory")
        if ".." in path.parts or path.resolve() != path.absolute() or path.is_symlink():
            raise ValueError("refusing traversal or symbolic links in output")
        if path.exists():
            if not path.is_file() or path.read_bytes() != source.encode("utf-8"):
                raise ValueError(f"refusing to overwrite {path}")
        elif not args.dry:
            with path.open("x", encoding="utf-8", newline="\n") as stream:
                stream.write(source)
        if args.dry:
            print(source, end="")
        else:
            print(path)
    except (
        OSError,
        ValueError,
        SyntaxError,
        OverflowError,
        RecursionError,
        RuntimeError,
    ) as exc:
        parser.error(str(exc))


if __name__ == "__main__":
    main()
