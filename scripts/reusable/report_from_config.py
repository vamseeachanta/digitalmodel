#!/usr/bin/env python3
"""Build a checked, offline module report from one YAML file.

Copy examples/reporting/modules/marine_analysis.yaml for the schema. Each functions key
selects a reviewed call in scripts/reusable/report_functions/<module>.py. The value
overrides named inputs for that call only, in the same units. To expose a new
pure calculation, export FUNCTIONS (public name to callable) with UNITS (argument
to unit) and RESULT_UNITS (result to unit) in its own module. A callable returns a scalar or a flat result mapping.
No import paths, Python expressions or output paths are accepted from YAML.

For files changed since reviewed_revision, reviewed_digests maps declared source
paths to their lowercase SHA-256 digests at that revision. Other sources are unchanged.
Ranges constrain inputs, including overrides. Use min/max for closed bounds
and gt/lt for open bounds. Optional samples give one-at-a-time sweeps. For a
sweep chart use {vary: input_name, result: output_name} instead of a list.
Checks are [expected, unit, label, reference] in canonical result units. Charts compare like units.
In prose, use {result}, {result:3} for fixed decimals or {result:g3} for
grouped digits. Backticks mark code. All substitutions use computed results.
"""

from __future__ import annotations

import argparse
import hashlib
import inspect
import json
import math
import operator
import re
import shutil
import sys
import tempfile
from html import escape
from importlib import import_module
from pathlib import Path
from typing import Annotated

import yaml
from pydantic import BaseModel, ConfigDict, Field, FiniteFloat, StringConstraints

if __name__ == "__main__":
    sys.dont_write_bytecode = True

ROOT = Path(__file__).resolve().parents[2]
sys.path[:0] = [str(ROOT), str(ROOT / "src")]
from scripts.reports import module_report_kit as kit  # noqa: E402

SCRIPT = Path(__file__).resolve().relative_to(ROOT).as_posix()
Text = Annotated[str, StringConstraints(strip_whitespace=True, min_length=1)]
Name = Annotated[str, Field(pattern=r"^[A-Za-z][A-Za-z0-9_]*$")]
Call = Annotated[str, Field(pattern=r"^[a-z][a-z0-9_]*\.[A-Za-z][A-Za-z0-9_]*$")]
Check = Annotated[
    tuple[FiniteFloat | bool | Text, Text, Text, Text], Field(strict=False)
]


class StrictModel(BaseModel):
    model_config = ConfigDict(extra="forbid", strict=True, allow_inf_nan=False)


class Input(StrictModel):
    value: FiniteFloat
    unit: Text


class Bounds(StrictModel):
    min: FiniteFloat | None = None
    max: FiniteFloat | None = None
    gt: FiniteFloat | None = None
    lt: FiniteFloat | None = None

    samples: list[FiniteFloat] = Field(default_factory=list, max_length=100)

    def limits(self):
        return self.model_dump(exclude_none=True, exclude={"samples"})

    def validate_value(self, key, value):
        limits = self.limits()
        if not limits and not self.samples:
            raise ValueError(f"{key}: empty range")
        for op, limit in limits.items():
            compare = {
                "min": operator.ge,
                "max": operator.le,
                "gt": operator.gt,
                "lt": operator.lt,
            }
            if not compare[op](value, limit):
                raise ValueError(f"{key} = {value} outside range ({op} {limit})")


class Sweep(StrictModel):
    vary: Name
    result: Name


class Revision(StrictModel):
    revision: Text
    date: Text
    change: Text


class Config(StrictModel):
    slug: Name
    title: Text
    subtitle: Text
    reviewed_revision: Annotated[str, Field(pattern=r"^[a-f0-9]{40}$")]
    reviewed_digests: dict[Text, Annotated[str, Field(pattern=r"^[a-f0-9]{64}$")]] = Field(
        default_factory=dict
    )
    changes: list[Revision] = Field(min_length=1)
    report_test: Text
    sources: dict[Text, Text] = Field(min_length=1)
    functions: dict[Call, dict[Name, FiniteFloat]] = Field(min_length=1)
    inputs: dict[Name, Input] = Field(min_length=1)
    ranges: dict[Name, Bounds]
    checks: dict[Name, Check] = Field(min_length=1)
    relative_tolerance: Annotated[FiniteFloat, Field(ge=0, lt=1)]
    charts: dict[Text, list[Name] | Sweep] = Field(min_length=1)
    summary: Text
    basis: Text
    method: Text
    worked: Text
    limits: Text
    next_step: Text


class Loader(yaml.SafeLoader):
    """Reject duplicate keys and aliases before interpreting any call."""

    def compose_node(self, parent, index):
        if self.check_event(yaml.AliasEvent):
            raise ValueError("YAML aliases are not supported")
        return super().compose_node(parent, index)

    def construct_scalar(self, node):
        value = super().construct_scalar(node)
        # Inspect the token before YAML 1.1 converts 020000 or 3:00:00.
        if node.tag == "tag:yaml.org,2002:int" and not re.fullmatch(
            r"[+-]?(?:0|[1-9][0-9]*)", value
        ):
            raise ValueError(f"Use a decimal integer at line {node.start_mark.line + 1}")
        if node.tag == "tag:yaml.org,2002:float" and ":" in value:
            raise ValueError(f"Use a decimal number at line {node.start_mark.line + 1}")
        return value

    def construct_mapping(self, node, deep=False):
        result = super().construct_mapping(node, deep)
        if len(result) != len(node.value):
            raise ValueError(f"Duplicate key near line {node.start_mark.line + 1}")
        return result


def source(path):
    if not re.fullmatch(r"(?:src/digitalmodel|tests|docs)/[\w./-]+", path):
        raise ValueError(f"Invalid source path: {path}")
    file = ROOT / path
    if file.resolve() != file or not file.is_file():
        raise ValueError(f"Missing or unsafe source: {path}")
    return path


def binding(key):
    module, name = key.split(".")
    path = f"scripts/reusable/report_functions/{module}.py"
    file = ROOT / path
    if file.resolve() != file or not file.is_file():
        raise ValueError(f"Unknown calculation module: {module}")
    provider = import_module(f"scripts.reusable.report_functions.{module}")
    if name not in provider.FUNCTIONS:
        raise ValueError(f"Unknown function: {key}")
    function = provider.FUNCTIONS[name]
    params = inspect.signature(function).parameters
    names = (
        provider.UNITS
        if any(p.kind == p.VAR_KEYWORD for p in params.values())
        else params
    )
    return function, {k: provider.UNITS[k] for k in names}, provider.RESULT_UNITS, path


class Report:
    def __init__(self, path):
        path = Path(path).resolve()
        if not path.is_file() or path.stat().st_size > 256_000:
            raise ValueError(f"Expected a YAML file up to 256 kB: {path}")
        raw = path.read_bytes()
        self.digest = hashlib.sha256(raw).hexdigest()
        cfg = self.cfg = Config.model_validate(yaml.load(raw, Loader=Loader))
        sources = [source(p) for p in cfg.sources]
        if cfg.reviewed_digests.keys() - cfg.sources.keys():
            raise ValueError("Reviewed digests must refer to declared sources")
        self.calls = []
        used = set()
        for key, overrides in cfg.functions.items():
            function, units, results, path = binding(key)
            if path not in sources:
                sources.append(path)
            if overrides.keys() - units.keys():
                raise ValueError(
                    f"{key}: unknown overrides {overrides.keys() - units.keys()}"
                )
            for name, unit in units.items():
                if name not in cfg.inputs or cfg.inputs[name].unit != unit:
                    raise ValueError(f"{key} requires {name} in {unit}")
            self.calls.append((key, function, units, results, overrides))
            used.update(units.keys() - overrides.keys())
        if used != cfg.inputs.keys() or cfg.ranges.keys() - used:
            raise ValueError(
                f"Unused inputs or ranges: {(cfg.inputs.keys() | cfg.ranges.keys()) - used}"
            )
        self.spec = kit.ReportSpec(
            slug=cfg.slug,
            title=cfg.title,
            subtitle=cfg.subtitle,
            package="src/digitalmodel",
            reviewed_revision=cfg.reviewed_revision,
            builder=SCRIPT,
            report_test=source(cfg.report_test),
            sources=sources,
            changes=[row.model_dump() for row in cfg.changes],
            readme_intro=cfg.subtitle,
        )

    def calculate(self, scratch=None):
        if scratch is not None:
            kit.check_scratch(scratch)
        cfg = self.cfg
        inputs = {k: v.value for k, v in cfg.inputs.items()}
        values = self.evaluate(inputs)
        for name, (expected, unit, _, _) in cfg.checks.items():
            actual = values[name]
            if type(expected) is float:
                matches = math.isclose(actual, expected, rel_tol=cfg.relative_tolerance)
            else:
                matches = expected == actual
            if not matches:
                raise ValueError(
                    f"{name}: computed {actual} {unit}, expected {expected} {unit}"
                )

        data = {"inputs": inputs, **values}
        for name, bounds in cfg.ranges.items():
            if bounds.samples:
                if "sweeps" in values:
                    raise ValueError("sweeps is reserved for range calculations")
                data.setdefault("sweeps", {})[name] = [
                    {"input": sample, "results": self.evaluate(inputs | {name: sample})}
                    for sample in bounds.samples
                ]
        return kit.canonical(data)

    def evaluate(self, inputs):
        cfg = self.cfg
        data = {}
        for name, bounds in cfg.ranges.items():
            bounds.validate_value(name, inputs[name])
        for key, function, units, results, overrides in self.calls:
            args = {k: inputs[k] for k in units} | overrides
            for name in overrides.keys() & cfg.ranges.keys():
                cfg.ranges[name].validate_value(name, args[name])
            values = kit.canonical(function(**args))
            if not isinstance(values, dict):
                values = {key.split(".")[1]: values}
            if not values or "inputs" in values or values.keys() & data.keys():
                raise ValueError(f"{key}: empty or duplicate results")
            for name in values:
                if name not in cfg.checks:
                    raise ValueError(f"{key}: missing check for {name}")
                if name not in results or cfg.checks[name][1] != results[name]:
                    raise ValueError(f"{key}: incorrect unit for {name}")
            data.update(values)
        mismatch = data.keys() ^ cfg.checks.keys()
        if mismatch:
            raise ValueError(f"Missing results or checks: {sorted(mismatch)}")
        for name, value in data.items():
            if type(value) is not type(cfg.checks[name][0]) and not (
                type(value) in (int, float) and type(cfg.checks[name][0]) is float
            ):
                raise ValueError(
                    f"{name}: unexpected result type {type(value).__name__}"
                )
        return data

    def sections(self, data):
        cfg = self.cfg
        inputs = []
        for name, arg in cfg.inputs.items():
            limits = cfg.ranges.get(name)
            bounds = limits.limits() if limits else {}
            inputs.append(
                (
                    name,
                    str(arg.value),
                    escape(arg.unit),
                    ", ".join(f"{k} {v}" for k, v in bounds.items()),
                )
            )
        calls = []
        for key, overrides in cfg.functions.items():
            detail = ", ".join(
                f"{k} = {v} {cfg.inputs[k].unit}" for k, v in overrides.items()
            )
            calls.append((key, escape(detail)))
        results, checks = [], []
        for name, (expected, unit, label, ref) in cfg.checks.items():
            label, unit = escape(label), escape(unit)
            results.append((label, escape(str(data[name])), unit, escape(ref)))
            checks.append((label, escape(str(data[name])), escape(str(expected)), unit))
        inventory = [
            (p.removeprefix("src/digitalmodel/")[:-3], desc)
            for p, desc in cfg.sources.items()
            if p.startswith("src/digitalmodel/")
            and p.endswith(".py")
            and not p.endswith("__init__.py")
        ]
        references = "".join(
            f"<li>{kit.source_link(p)} — {escape(desc)}</li>"
            for p, desc in cfg.sources.items()
        )
        revision = f"<p>Reviewed source revision <code>{cfg.reviewed_revision}</code></p>"
        if cfg.reviewed_digests:
            changed = ", ".join(f"<code>{escape(p)}</code>" for p in sorted(cfg.reviewed_digests))
            revision = (
                f"<p>Reviewed baseline <code>{cfg.reviewed_revision}</code>. "
                f"Changed since review: {changed}. The manifest identifies the sources used for this calculation.</p>"
            )
        return [
            prose(cfg.summary, data),
            revision
            + (kit.inventory(self.spec.package, inventory) if inventory else ""),
            prose(cfg.basis, data)
            + kit.table(
                ["Input", "Value", "Unit", "Range"], inputs, "Inputs before overrides."
            )
            + kit.table(
                ["Function", "Overrides"], calls, "Calls in calculation order."
            ),
            prose(cfg.method, data),
            prose(cfg.worked, data),
            f"<p>Relative tolerance {cfg.relative_tolerance:g} for numbers. "
            "Text and flags must match exactly.</p>"
            + kit.table(
                ["Quantity", "Computed", "Reference", "Unit"],
                checks,
                f"Hand checks from {kit.source_link(cfg.report_test)}.",
            ),
            kit.table(
                ["Quantity", "Value", "Unit", "Source"], results, "Computed results."
            )
            + "".join(
                chart(title, names, cfg, data) for title, names in cfg.charts.items()
            )
            + '<p><a href="results.json">Canonical results</a> carry 13 significant digits.</p>',
            prose(cfg.limits, data),
            prose(cfg.next_step, data),
            f"<ul>{references}</ul>",
        ]

    def write(self, data, output_dir, *, dry=False):
        out = Path(output_dir).absolute()
        if out.resolve() != out or out == ROOT or ".git" in out.parts:
            raise ValueError(f"Unsafe output directory: {out}")
        original = None
        if out.exists():
            original = {}
            for file in out.iterdir():
                if (
                    file.is_symlink()
                    or file.name not in kit.ARTIFACTS
                    or not file.is_file()
                ):
                    raise ValueError(f"Refusing unrelated output: {file}")
                original[file.name] = file.read_bytes()
            if original:
                if original.keys() != set(kit.ARTIFACTS):
                    raise ValueError(
                        "Expected an empty directory or a previous module report"
                    )
                previous = json.loads(original["manifest.json"])
                if (
                    not isinstance(previous, dict)
                    or previous.get("kit") != "scripts/reports/module_report_kit.py"
                ):
                    raise ValueError(f"Unrecognized report in {out}")
                if previous.get("slug") != self.cfg.slug and previous.get(
                    "generator"
                ) != (f"scripts/reports/build_{self.cfg.slug}_module_report.py"):
                    raise ValueError(f"Different module report in {out}")
        sections = self.sections(data)
        if dry:
            kit.render(self.spec, sections, data)
            return
        out.parent.mkdir(parents=True, exist_ok=True)
        with tempfile.TemporaryDirectory(dir=out.parent) as directory:
            stage = Path(directory) / "report"
            kit.build(self.spec, data, sections, stage)
            # The kit's default instructions assume a Python builder per report.
            config = f"examples/reporting/modules/{self.cfg.slug}.yaml"

            guide = (
                f"# {escape(self.cfg.title)}\n\n[index.html](index.html) — {escape(self.cfg.subtitle)}\n\n"
                f"Rebuild from the repository root in the test environment. Save the input YAML at the path shown below.\n\n"
                f"```sh\npython {SCRIPT} {config} --output-dir docs/reports/modules/{self.cfg.slug}\n```\n\n"
                f"Use `--dry` to run the calculations and checks without writing files. "
                f"Run `{self.cfg.report_test}` for the independent hand checks. "
                "The manifest binds the input YAML, sources and delivered files.\n"
            )
            (stage / "README.md").write_bytes(guide.encode())
            manifest = stage / "manifest.json"
            record = json.loads(manifest.read_bytes())
            if self.cfg.reviewed_digests:
                current = record["sources"]
                if any(current[p] == d for p, d in self.cfg.reviewed_digests.items()):
                    raise ValueError("Only changed sources belong in reviewed_digests")
                record["reviewed_sources"] = current | self.cfg.reviewed_digests
                record["changed_since_review"] = sorted(self.cfg.reviewed_digests)
            record["config_sha256"] = self.digest
            record["slug"] = self.cfg.slug
            record["artifacts"]["README.md"] = hashlib.sha256(
                guide.encode()
            ).hexdigest()
            manifest.write_text(kit.json_text(record), encoding="utf-8", newline="\n")
            if original is None:
                stage.rename(out)
                return

            # Keep the complete old directory until the new one is in place.
            # Leave the backup outside the temporary stage if recovery fails.
            if any(not (out / name).stat().st_mode & 0o222 for name in original):
                raise PermissionError(f"Read-only report file in {out}")
            stage.chmod(out.stat().st_mode)
            backup = stage.parent.with_suffix(".previous")
            out.rename(backup)
            try:
                if {p.name for p in backup.iterdir()} != original.keys() or any(
                    (backup / name).is_symlink() or (backup / name).read_bytes() != content
                    for name, content in original.items()
                ):
                    raise ValueError(f"Report changed during rebuild: {out}")
                stage.replace(out)
            except BaseException:
                backup.rename(out)
                raise
            shutil.rmtree(backup)


def prose(text, data):
    def replace(match):
        name, grouped, digits = match.groups()
        if name not in data or name in {"inputs", "sweeps"}:
            raise ValueError(f"Unknown result in text: {name}")
        value = data[name]
        if not digits:
            return escape(str(value))
        if type(value) not in (float, int):
            raise ValueError(f"Cannot format {name} as a number")
        if grouped:
            return f"{value:,.{digits}f}".replace(",", " ").replace("-", "−")
        return f"{value:.{digits}f}"

    text = re.sub(r"`([^`]+)`", r"<code>\1</code>", escape(text))
    text = re.sub(r"\{(\w+)(?::(g?)(\d{1,2}))?\}", replace, text)
    if "{" in text or "}" in text:
        raise ValueError("Invalid result placeholder in report text")
    return "".join(f"<p>{line}</p>" for line in text.splitlines() if line)


def chart(title, names, cfg, data):
    checks = cfg.checks
    heading = "Quantity"
    if isinstance(names, Sweep):
        key, result = names.vary, names.result
        if key not in data.get("sweeps", {}) or result not in checks:
            raise ValueError(f"{title}: unknown result or missing range samples")
        heading = f"{key} ({cfg.inputs[key].unit})"
        points = [
            (str(row["input"]), row["results"][result]) for row in data["sweeps"][key]
        ]
        names = [result]
    else:
        if not names or set(names) - checks.keys():
            raise ValueError(f"{title}: chart needs known results")
        points = [(checks[k][2], data[k]) for k in names]
    units = {checks[k][1] for k in names}
    if len(units) != 1 or any(type(v) not in (float, int) for _, v in points):
        raise ValueError(f"{title}: chart requires numbers with the same unit")
    peak = max(abs(v) for _, v in points)
    rows = []
    for label, value in points:
        bar = (
            f'<meter min="0" max="{peak}" value="{abs(value)}"></meter>' if peak else ""
        )
        rows.append((escape(label), bar, str(value)))
    return kit.table([heading, "Magnitude", units.pop()], rows, escape(title))


def main(argv=None, *, config=None):
    parser = argparse.ArgumentParser(
        description=__doc__,
        formatter_class=argparse.RawDescriptionHelpFormatter,
        epilog=f"Example: python {SCRIPT} examples/reporting/modules/drilling.yaml --output-dir build/drilling",
    )
    if config is None:
        parser.add_argument("config", type=Path)
    else:
        parser.add_argument("--scratch", type=Path, required=True)
    parser.add_argument("--output-dir", type=Path, required=True)
    parser.add_argument(
        "--dry", action="store_true", help="calculate and validate without writing"
    )
    args = parser.parse_args(argv)
    try:
        report = Report(config or args.config)
        scratch = getattr(args, "scratch", None)
        if scratch is not None and scratch.resolve().is_relative_to(ROOT):
            raise ValueError("Calculation scratch must be outside the checkout")
        data = report.calculate(None if args.dry else scratch)
        report.write(data, args.output_dir, dry=args.dry)
    except (
        OSError,
        ValueError,
        TypeError,
        ArithmeticError,
        KeyError,
        ImportError,
        RecursionError,
        yaml.YAMLError,
    ) as error:
        parser.error(str(error))
    print(
        f"{report.cfg.title}: {len(report.cfg.checks)} checks matched"
        + (" (dry run)" if args.dry else f", wrote {args.output_dir}")
    )


if __name__ == "__main__":
    main()
