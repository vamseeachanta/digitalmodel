"""Compare one explicit case across the editions registered in code_sensitivity."""

from __future__ import annotations

import argparse
from html import escape
import json
import math
from pathlib import Path
import sys

if __name__ == "__main__":
    sys.dont_write_bytecode = True
    sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "src"))

from digitalmodel.code_sensitivity import REGISTRY, code_sensitivity


def unique_object(pairs):
    obj = {}
    for key, value in pairs:
        if key in obj:
            raise ValueError(f"duplicate key {key!r}")
        obj[key] = value
    return obj


def read_case(path):
    if not path.is_file():
        raise ValueError(f"expected a regular input file at {path}")
    return json.loads(path.read_text(encoding="utf-8"), object_pairs_hook=unique_object)


def validate(case):
    if not isinstance(case, dict) or case.keys() != {"module", "code", "inputs"}:
        raise ValueError("expected a JSON object with exactly module, code and inputs")
    module, code, inputs = case["module"], case["code"], case["inputs"]
    if not isinstance(module, str) or module not in REGISTRY:
        raise ValueError(f"unknown module {module!r}, see --help")
    if not isinstance(code, str) or not code.strip():
        raise ValueError("code must name a reference edition")
    if not isinstance(inputs, dict):
        raise ValueError("inputs must be an object")
    # Make even default engineering assumptions explicit. Only absent optional
    # values (e.g. no capacity to check against) may resolve to None.
    fields = REGISTRY[module].shared_inputs
    missing = [k for k, default in fields.items() if default is not None and inputs.get(k) is None]
    if missing:
        raise ValueError(f"missing inputs {missing}, see --describe {module}")
    for key, value in inputs.items():
        default = fields.get(key)
        if value is None and default is None:
            continue
        if isinstance(default, bool):
            if not isinstance(value, bool):
                raise ValueError(f"{key} must be boolean")
        elif isinstance(default, str) and not isinstance(value, str):
            raise ValueError(f"{key} must be text")
        elif isinstance(value, str):
            if not value.strip() or not value.isprintable() or isinstance(default, (int, float)):
                raise ValueError(f"invalid text for {key}")
        elif type(value) not in (int, float) or not math.isfinite(value):
            raise ValueError(f"{key} must be a finite number")


def compare(case):
    validate(case)
    result = code_sensitivity(**case)
    pool = [r for r in result["codes"] if r["available"] and r["comparable"]]
    if len(pool) < 2:
        reasons = ", ".join(f"{r['code']} ({r['reason']})" for r in result["not_comparable"])
        raise ValueError(f"fewer than two comparable results. Excluded {reasons}")
    low, high = result["lowest"]["value"], result["highest"]["value"]
    if low <= 0:
        raise ValueError("percentage spread needs a positive minimum comparable result")
    percent = (high - low) / low * 100
    if not math.isfinite(percent):
        raise ValueError("percentage spread exceeds the finite numeric range")

    higher = result["higher_is_more_onerous"]
    extreme = high if higher else low
    governing = [r["code"] for r in pool if r["value"] == extreme]
    direction = "highest" if higher else "lowest"
    reason = f"The {direction} comparable value governs for {result['quantity']}."
    if high == low:
        reason += " All comparable results are equal."
    else:
        # The engine reports step differences relative to the reference. When
        # it governs, explain the opposite extreme relative to it instead.
        opposite = low if higher else high
        target = opposite if result["chosen_code"] in governing else extreme
        row = next(r for r in pool if r["value"] == target)
        step = row["main_cause"]
        if step:
            diff = next(d for d in row["differences"] if d["step"] == step)
            unit = f" {diff['unit']}" if diff["unit"] else ""
            reason += (f" The main reported difference is {step} ({diff['chosen']:.6g}{unit} for {result['chosen_code']} "
                       f"vs {diff['this_code']:.6g}{unit} for {row['code']}).")
        else:
            reason += " Cause not established from the shared calculation steps."
    return {**result, "spread_percent": percent, "spread_basis": "100 * (max - min) / min",
            "governing_codes": governing, "reason": reason}


def cell(value):
    return escape(str(value), quote=False).replace("|", "&#124;").replace("\n", " ")


def display(value, unit):
    if value is None:
        return "not evaluated"
    return format(value, ".3f" if unit == "mm" else ".6g")


def markdown(result):
    unit = result["unit"]
    high = result["highest"]["value"]
    extreme = result["highest"] if result["higher_is_more_onerous"] else result["lowest"]
    lines = [
        f"# {result['title']}", "",
        f"**Governing** — {', '.join(result['governing_codes'])} "
        f"at {display(extreme['value'], unit)} {unit}. {result['reason']}", "",
        f"**Spread** — {result['spread_percent']:.6g}% (maximum minus minimum, divided by minimum).",
        f"Reference — {result['chosen_code']}. Only comparable editions enter the spread and chart.", "",
        f"| Code or edition | Result ({unit}) | Verdict | Basis | Difference from reference or exclusion |",
        "| --- | ---: | --- | --- | --- |",
    ]
    bars = []
    for row in result["codes"]:
        value = row["value"]
        shown = display(value, unit)
        verdict = {None: "not established", True: "PASS", False: "FAIL"}[row["verdict"]]
        if row["comparable"] and row["available"]:
            width = round(32 * (value / high))
            bar = "#" * width if width else "."
            bars.append(f"{bar:32}  {shown:>12}  {row['code']}")
            if row["code"] == result["chosen_code"]:
                detail = "reference"
            else:
                detail = row["main_cause"] or ("cause not established" if row["cause_not_separable"]
                                               else "no material difference")
        else:
            verdict = "excluded"
            detail = row["reason"]
        columns = [row["code"], shown, verdict, row["basis"] or "not established", detail]
        lines.append("| " + " | ".join(map(cell, columns)) + " |")
    lines.extend(["", f"{result['quantity']} ({unit}). Bars start at zero and scale to the maximum.",
                  "", "```text", *bars, "```", ""])
    reported = {r["code"] for r in result["codes"]}
    for row in result["not_comparable"]:
        if row["code"] in reported:
            continue
        lines.append(f"- Excluded {cell(row['code'])} — {cell(row['reason'])}")
    for row in result["codes"]:
        for note in row["notes"]:
            lines.append(f"- {cell(row['code'])} — {cell(note)}")
    lines.extend(["", "Shared inputs", "", "```json", json.dumps(result["inputs"], indent=2, sort_keys=True),
                  "```", "", result["statement"], ""])
    return "\n".join(lines)


def main(argv=None):
    parser = argparse.ArgumentParser(
        description=__doc__, usage="%(prog)s (case | --describe MODULE) [--json] [-o OUTPUT] [--dry]",
        formatter_class=argparse.RawDescriptionHelpFormatter,
        epilog=("Example\n  python scripts/reusable/code_spread.py examples/code_sensitivity/towline.json"
                "\n\nRegistered checks\n  " + "\n  ".join(sorted(REGISTRY))),
    )
    source = parser.add_mutually_exclusive_group(required=True)
    source.add_argument("case", nargs="?", type=Path,
                        help="JSON with module, code (reference) and explicit inputs in registry units")
    source.add_argument("--describe", choices=sorted(REGISTRY), metavar="MODULE", help="show input fields, units and editions")
    parser.add_argument("--json", action="store_true", help="return full results instead of Markdown")
    parser.add_argument("-o", "--output", type=Path, help="write a new file instead of stdout")
    parser.add_argument("--dry", action="store_true", help="compute and print without writing files")
    args = parser.parse_args(argv)
    try:
        if args.describe:
            entry = REGISTRY[args.describe]
            data = {"module": entry.module, "codes": [c.code for c in entry.codes],
                    "other_codes": {c.code: c.reason for c in entry.other_codes},
                    "inputs": {k: {"unit": entry.input_units.get(k), "required": v is not None}
                               for k, v in entry.shared_inputs.items()}}
        else:
            data = compare(read_case(args.case))
        if args.json or args.describe:
            text = json.dumps(data, indent=2, sort_keys=True, allow_nan=False) + "\n"
        else:
            text = markdown(data)
        if args.output and not args.dry:
            # Replaying a case is a no-op. Never overwrite a different file.
            payload = text.encode("utf-8")
            if args.output.is_symlink():
                raise ValueError("output must not be a symlink")
            if args.output.is_file() and args.output.stat().st_size == len(payload):
                if args.output.read_bytes() == payload:
                    return
            with args.output.open("xb") as stream:
                stream.write(payload)
        else:
            sys.stdout.write(text)
    except (OSError, ValueError, TypeError, ArithmeticError, LookupError, ImportError, RuntimeError) as exc:
        parser.error(str(exc))


if __name__ == "__main__":
    main()
