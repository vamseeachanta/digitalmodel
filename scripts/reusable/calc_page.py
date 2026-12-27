#!/usr/bin/env python3
"""Run a registered public calculation and write a one-page HTML and Markdown report.

Supply keyword arguments as one JSON object in the function's declared units.
Only repository contracts in tests/contracts/*_functions.yaml can select code.
A contract needs path, parameters, standard, source, units and output. Output
can be "return", a public field or a list of dotted fields. For multiple
fields use "field unit; field unit" in units.output. Reductions require a
documented wrapper. A reference comparison is separate from design acceptance.
"""

import argparse
import importlib
import inspect
import json
import math
import re
import sys
import warnings
from dataclasses import asdict, is_dataclass
from html import escape
from pathlib import Path

import yaml

# Run directly from the checkout as well as under pytest.
sys.path.insert(0, str(Path(__file__).resolve().parents[2]))
sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "src"))

from digitalmodel.common.calculation_sheet import UNKNOWN, display_unit, source_text
from scripts.reporting.calc_report_css import BASE_CSS, TABLE_CSS
from scripts.reporting.generate_calc_report import _md_table
from scripts.reports.module_report_kit import table

CONTRACTS = Path(__file__).resolve().parents[2] / "tests/contracts"
NOTICE = "Screening result. Verify with a qualified engineer before use."


def required(value, label):
    if not isinstance(value, str) or source_text(value).lower() in {
        UNKNOWN,
        "none",
        "tbc",
    }:
        raise ValueError(f"missing {label}")
    return value.strip()


def public_path(path):
    return all(
        part.isidentifier() and not part.startswith("_") for part in path.split(".")
    )


def contract(path):
    """Check the trusted registry before importing anything named on the command line."""
    if not path.startswith("digitalmodel.") or not public_path(path):
        raise ValueError("expected a public digitalmodel function path")
    matches = []
    for file in sorted(CONTRACTS.glob("*_functions.yaml")):
        registry = yaml.safe_load(file.read_text(encoding="utf-8"))
        for entry in registry["functions"]:
            if entry["path"] == path and entry.get("units"):
                matches.append((entry, file.name))
    if len(matches) != 1:
        raise ValueError(f"{path} needs one unambiguous function contract with units")
    return matches[0]


def output_units(entry):
    """Require explicit units, including for dimensionless results."""
    fields = entry["output"]
    spec = required(entry["units"].get("output"), "output units")
    if isinstance(fields, str):
        fields = [fields]
    if (
        not isinstance(fields, list)
        or not fields
        or any(not public_path(name) for name in fields)
    ):
        raise ValueError(
            "output must name public fields or return, without a reduction"
        )
    if len(fields) != len(set(fields)):
        raise ValueError("duplicate output fields")
    if len(fields) == 1 and ";" not in spec:
        name = fields[0]
        if spec == name or "," in spec or " and " in spec:
            raise ValueError(f"missing or ambiguous output unit for {name}")
        return {name: required(spec.removeprefix(name + " "), f"unit for {name}")}
    units = {}
    for item in spec.split(";"):
        key, _, unit = item.strip().partition(" ")
        if key in units:
            raise ValueError(f"ambiguous output unit for {key}")
        units[key] = required(unit, f"output unit for {key}")
    result = {}
    for name in fields:
        key = name.rsplit(".", 1)[-1]
        result[name] = required(
            units.get(name, units.get(key)), f"output unit for {name}"
        )
    return result


def unique_keys(pairs):
    obj = {}
    for name, value in pairs:
        if name in obj:
            raise ValueError(f"duplicate input {name}")
        obj[name] = value
    return obj


def read_inputs(file):
    if not file.is_file():
        raise ValueError(f"expected an input file at {file}")
    values = json.loads(file.read_text(encoding="utf-8"), object_pairs_hook=unique_keys)
    if not isinstance(values, dict):
        raise ValueError("inputs must be a JSON object of keyword arguments")
    for name, value in values.items():
        if value is None:
            raise ValueError(f"missing value for {name}")
        # Also catch overflow such as 1e999 and non-finite numbers in arrays.
        try:
            json.dumps(value, allow_nan=False)
        except ValueError as exc:
            raise ValueError(f"{name} requires finite values") from exc
    return values


def field(result, name):
    if name == "return":
        return result
    for key in name.split("."):
        if not isinstance(result, dict) or key not in result:
            raise ValueError(f"result is missing {name}")
        result = result[key]
    return result


def show(value):
    if isinstance(value, str):
        return value
    return json.dumps(value, sort_keys=True, ensure_ascii=False, allow_nan=False)


def reference_check(entry, inputs, outputs):
    if inputs != entry.get("inputs") or "expected" not in entry:
        return "Reference not evaluated for these inputs"
    expected = entry["expected"]
    if not isinstance(expected, list):
        expected = [expected]
    # Relative tolerance from the MCP function contract tests.
    for (name, value), target in zip(outputs.items(), expected, strict=True):
        if isinstance(target, bool):
            matches = value is target
        else:
            matches = not isinstance(value, bool) and math.isclose(
                value, target, rel_tol=1e-9
            )
        if not matches:
            raise ValueError(f"{name} differs from the registered worked case")
    return "Matched the registered worked case (relative tolerance 1e-9)"


def calculate(path, inputs):
    entry, registry = contract(path)
    standard = required(entry.get("standard"), "method source")
    required(entry.get("source"), "worked case source")
    units = entry["units"]
    for name in entry["parameters"]:
        required(units.get(name), f"input unit for {name}")
    results = output_units(entry)

    module, _, name = path.rpartition(".")
    fn = getattr(importlib.import_module(module), name)
    if not inspect.isfunction(fn) or fn.__module__ != module:
        raise ValueError(f"{path} must be a public module function")
    summary = required(inspect.getdoc(fn), "function docstring").split("\n\n")[0]
    signature = inspect.signature(fn)
    if list(signature.parameters) != entry["parameters"]:
        raise ValueError(f"stale registry signature for {path}")
    bound = signature.bind(**inputs)
    bound.apply_defaults()
    rows = []
    for key, value in bound.arguments.items():
        if isinstance(value, bool) and units[key] not in {"bool", "boolean"}:
            raise ValueError(f"{key} does not declare a boolean input")
        if value is not None:
            origin = "File" if key in inputs else "Default"
            rows.append((key, show(value), display_unit(units[key]), origin))

    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always")
        result = fn(**inputs)
    if is_dataclass(result):
        result = asdict(result)
    outputs = {key: field(result, key) for key in results}
    for key, value in outputs.items():
        if not isinstance(value, (int, float)) or not math.isfinite(value):
            raise ValueError(f"{key} requires a finite scalar result")
        if isinstance(value, bool) != (results[key] in {"bool", "boolean"}):
            raise ValueError(f"{key} does not match its declared unit")
    check = reference_check(entry, inputs, outputs)
    notes = report_notes(result, check, caught, entry, registry, summary, standard)
    return (
        [
            (key, show(value), display_unit(results[key]))
            for key, value in outputs.items()
        ],
        rows,
        notes,
    )


def report_notes(result, check, caught, entry, registry, summary, standard):
    checks = [check]
    ratios = []
    assumptions = [entry.get("known_limits")]
    alerts = [str(w.message) for w in caught]
    if isinstance(result, dict):
        for key, value in result.items():
            if value is None:
                continue
            if "utilisation" in key.lower().replace("utilization", "utilisation"):
                if (
                    isinstance(value, bool)
                    or not isinstance(value, (float, int))
                    or not math.isfinite(value)
                ):
                    raise ValueError(f"{key} requires a finite utilisation")
                ratios.append(f"{key} = {show(value)}")
            elif key in {"checks", "check", "status", "verdict"} or key.endswith(
                ("_check", "_flag")
            ):
                checks.append(f"{key} = {show(value)}")
            elif key in {"assumptions", "limits"} or (
                key == "note" and not entry.get("known_limits")
            ):
                assumptions.extend(
                    map(show, value if isinstance(value, list) else [value])
                )
            elif key in {"warning", "warnings"} and value:
                alerts.extend(map(show, value if isinstance(value, list) else [value]))
    return {
        "Utilisation": " · ".join(ratios)
        or "not established (no utilisation returned)",
        "Checks": " · ".join(checks),
        "Method": " ".join(summary.split()),
        "Source": f"{standard} (tests/contracts/{registry})",
        "Assumptions and limits": " · ".join(filter(None, assumptions))
        or "not established (none stated)",
        "Warnings": " · ".join([*alerts, NOTICE]),
    }


def markdown(text):
    # Keep all dynamic content literal, including table delimiters and links.
    return re.sub(
        r"([\\|`*\[\]~])", r"\\\1", escape(" ".join(text.splitlines()), quote=False)
    )


def render(path, results, inputs, notes):
    style = (
        BASE_CSS
        + TABLE_CSS
        + """
    main{max-width:54rem;margin:2rem auto;background:var(--panel);padding:2rem;
         overflow-wrap:anywhere;box-shadow:var(--shadow)}
    h1,h2,strong{color:var(--accent)}h1{font-size:1.3em}h2{font-size:1.1em}
    p,h2{margin:.5em 0}table{margin:.4em 0}td:nth-child(2){font-variant-numeric:tabular-nums}
    @page{size:A4;margin:12mm}
    @media print{body,main{background:white;margin:0;padding:0;box-shadow:none;
      font-size:10pt;line-height:1.25}td,th{padding:3px!important}tr{break-inside:avoid}}
    """
    )
    html = [
        '<!doctype html><html lang="en"><meta charset="utf-8">',
        '<meta name="viewport" content="width=device-width, initial-scale=1">',
        f"<title>{escape(path)}</title><style>{style}</style><body><main><h1>{escape(path)}</h1>",
    ]
    md = [f"# {markdown(path)}"]
    for title, headers, rows in [
        ("Result", ["Quantity", "Value", "Unit"], results),
        ("Inputs", ["Parameter", "Value", "Unit or basis", "Origin"], inputs),
    ]:
        html.append(f"<h2>{title}</h2>")
        html.append(table(headers, [list(map(escape, row)) for row in rows], ""))
        md.extend(
            [
                f"## {title}",
                _md_table(headers, [list(map(markdown, row)) for row in rows]),
            ]
        )
    for title, text in notes.items():
        html.append(f"<p><strong>{title}</strong> · {escape(text)}</p>")
        md.append(f"**{title}** · {markdown(text)}")
    html.append("</main></body></html>")
    return "\n".join(html) + "\n", "\n\n".join(md) + "\n"


def write_reports(stem, html, md):
    """Preflight both destinations. Repeats are no-ops, never replace other files."""
    pending = {}
    for suffix, content in [(".html", html), (".md", md)]:
        target = Path(str(stem) + suffix)
        data = content.encode("utf-8")
        if target.is_symlink() or (
            target.exists() and (not target.is_file() or target.read_bytes() != data)
        ):
            raise ValueError(f"refusing to overwrite {target}, choose another --out")
        if not target.exists():
            pending[target] = data
    stem.parent.mkdir(parents=True, exist_ok=True)
    for target, data in pending.items():
        with target.open("xb") as stream:
            stream.write(data)


def main(argv=None):
    parser = argparse.ArgumentParser(
        description=__doc__,
        formatter_class=argparse.RawDescriptionHelpFormatter,
        epilog="Example\n  python scripts/reusable/calc_page.py digitalmodel.geotechnical.pipe_embedment.static_embedment examples/reporting/static_embedment.json --out reports/embedment",
    )
    parser.add_argument("function", help="fully qualified public function name")
    parser.add_argument("inputs", type=Path, help="JSON file of keyword arguments")
    parser.add_argument("--out", type=Path, help="output stem, required unless --dry")
    parser.add_argument(
        "--dry",
        action="store_true",
        help="compute and print Markdown without writing files",
    )
    args = parser.parse_args(argv)
    if not args.dry and not args.out:
        parser.error("--out is required unless --dry")
    try:
        inputs = read_inputs(args.inputs)
        html, md = render(args.function, *calculate(args.function, inputs))
        if args.dry:
            print(md, end="")
        else:
            write_reports(args.out, html, md)
    except (
        OSError,
        ValueError,
        TypeError,
        ArithmeticError,
        LookupError,
        AttributeError,
        ImportError,
        RuntimeError,
        yaml.YAMLError,
    ) as exc:
        parser.error(str(exc))


if __name__ == "__main__":
    main()
