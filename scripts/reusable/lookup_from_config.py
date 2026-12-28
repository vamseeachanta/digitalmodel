#!/usr/bin/env python3
"""Build a screening lookup table from one YAML file.

Generalises the sweep, check, save and chart workflow in
scripts/lookup/build_free_span_table.py. See examples/lookup/ for the schema.
Use native units (no conversion), finite numeric inputs and one numeric output
(mapping key, dataclass field or 'value' for a scalar). List all governing
fields in flags, even when the list is empty. Omit only optional None inputs.

Every edge midpoint and cell centre is checked by direct calculation.
nonlinear_abs marks deviations from multilinear interpolation. max_abs_error
rejects the build above that error within a regime. Both are absolute in the
output unit. Mixed corner flags require direct calculation. If a probe
contradicts a uniform corner flag, the build fails regardless of error.
Optional valid_min and valid_max bound the calculation's output domain.
Probe errors describe sampled points only. Use direct calls for design.
"""

from __future__ import annotations

import argparse
import hashlib
import inspect
import itertools
import json
import math
import re
import sys
from copy import deepcopy
from dataclasses import fields, is_dataclass
from importlib import import_module
from numbers import Integral, Real
from pathlib import Path
from tempfile import TemporaryDirectory

import yaml

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "src"))

from digitalmodel.common.validate import finite  # noqa: E402
from digitalmodel.lookup import NoNaN, check, lookup, read_csv, save, sweep  # noqa: E402

# YAML 1.1 reads 12:30 as 750 (base 60), 050 as 40 (octal), 0x10 as 16 and
# 1_000 as 1000. Only plain decimal integers and floats are accepted.
PLAIN_INT = re.compile(r"[-+]?(?:0|[1-9][0-9]*)")
PLAIN_FLOAT = re.compile(
    r"[-+]?(?:[0-9]+(?:\.[0-9]*)?|\.[0-9]+)(?:[eE][-+]?[0-9]+)?"
    r"|[-+]?\.(?:inf|Inf|INF)|\.(?:nan|NaN|NAN)"
)


class ConfigLoader(yaml.SafeLoader):
    """Refuse ambiguous input before YAML can silently convert or replace it."""

    def _plain(self, node, pattern):
        if not pattern.fullmatch(node.value):
            mark = node.start_mark
            raise ValueError(
                f"ambiguous YAML number {node.value!r} at line {mark.line + 1},"
                f" column {mark.column + 1}: write a plain decimal number"
            )

    def construct_yaml_int(self, node):
        self._plain(node, PLAIN_INT)
        return super().construct_yaml_int(node)

    def construct_yaml_float(self, node):
        self._plain(node, PLAIN_FLOAT)
        return super().construct_yaml_float(node)

    def construct_mapping(self, node, deep=False):
        data = super().construct_mapping(node, deep)
        if len(data) != len(node.value) or not all(isinstance(k, str) for k in data):
            raise ValueError("expected unique text keys in YAML")
        return data

    def compose_node(self, parent, index):
        if self.check_event(yaml.AliasEvent):
            raise ValueError("YAML aliases are not supported")
        return super().compose_node(parent, index)


ConfigLoader.add_constructor("tag:yaml.org,2002:int", ConfigLoader.construct_yaml_int)
ConfigLoader.add_constructor(
    "tag:yaml.org,2002:float", ConfigLoader.construct_yaml_float
)


def require_keys(data, expected, label):
    if not isinstance(data, dict):
        raise ValueError(f"{label} must be a mapping")
    missing = sorted(set(expected) - data.keys())
    extra = sorted(data.keys() - set(expected))
    if missing or extra:
        raise ValueError(
            f"{label} has missing keys {missing} and unexpected keys {extra}"
        )


def number(value, name):
    """Accept a finite real scalar (Python or NumPy); refuse bool, NaN, text, time."""
    return finite(name, value)


def grid_from_config(cfg):
    require_keys(
        cfg, "function source axes fixed output flags units limits".split(), "YAML"
    )
    axes, fixed, flags = cfg["axes"], cfg["fixed"], cfg["flags"]
    if not isinstance(axes, dict) or len(axes) not in (2, 3):
        raise ValueError("axes must name two or three inputs")
    if not isinstance(fixed, dict) or not isinstance(flags, list):
        raise ValueError("expected a fixed mapping and a flags list")
    names = [*axes, *fixed, cfg["output"], *flags]
    if not all(isinstance(n, str) and re.fullmatch(r"[A-Za-z]\w*", n) for n in names):
        raise ValueError("inputs, output and flags must be public field names")
    if len(set(names)) != len(names):
        raise ValueError("inputs, output and flags must be distinct")
    require_keys(cfg["units"], [*axes, *fixed, cfg["output"]], "units")
    for name, text in [*cfg["units"].items(), ("source", cfg["source"])]:
        if not isinstance(text, str) or not text.strip():
            raise ValueError(f"missing source or unit for {name}")
    for name, value in fixed.items():
        number(value, name)

    limits = cfg["limits"]
    if not isinstance(limits, dict):
        raise ValueError("limits must be a mapping")
    bounds = limits.keys() & {"valid_min", "valid_max"}
    require_keys(
        limits, {"max_cells", "nonlinear_abs", "max_abs_error"} | bounds, "limits"
    )
    for key in sorted(bounds):
        number(limits[key], key)
    if len(bounds) == 2 and limits["valid_min"] > limits["valid_max"]:
        raise ValueError("valid_min exceeds valid_max")
    cap = limits["max_cells"]
    if type(cap) is not int or not 1 <= cap <= 20_000:
        raise ValueError("max_cells must be an integer from 1 to 20000")
    for key in ("nonlinear_abs", "max_abs_error"):
        if number(limits[key], key) < 0:
            raise ValueError(f"{key} cannot be negative")

    grid = {}
    size = 1
    for name, spec in axes.items():
        require_keys(spec, ["min", "max", "count"], name)
        lo, hi = (number(spec[k], name) for k in ("min", "max"))
        n = spec["count"]
        if type(n) is not int or n < 2 or not lo < hi or not math.isfinite(hi - lo):
            raise ValueError(f"{name} needs min < max and integer count >= 2")
        size *= n
        if size > cap:
            raise ValueError(f"grid exceeds max_cells={cap}")
        grid[name] = [lo + (hi - lo) * (i / (n - 1)) for i in range(n - 1)] + [hi]
        for a, b in itertools.pairwise(grid[name]):
            if not a < a + (b - a) / 2 < b:
                raise ValueError(f"{name} has no representable midpoint")
    return grid


def resolve(path, allowed):
    """Resolve a public digitalmodel function named by a dotted path.

    An exact match with the optional extra path allows a function outside
    the public contracts. With allowed=None only the contracts apply.
    """
    pattern = r"digitalmodel(?:\.[a-zA-Z]\w*){2,}"
    if not isinstance(path, str) or not re.fullmatch(pattern, path):
        raise ValueError("function must be a public digitalmodel module function")
    if allowed is not None and (
        not isinstance(allowed, str) or not re.fullmatch(pattern, allowed)
    ):
        raise ValueError(
            "--allow-function requires a public digitalmodel function path"
        )
    if path != allowed:
        contracts = ROOT / "tests/contracts"
        if not any(
            entry["path"] == path
            for file in ("mcp_ported_functions.yaml", "mcp_candidate_functions.yaml")
            for entry in yaml.safe_load((contracts / file).read_text(encoding="utf-8"))[
                "functions"
            ]
        ):
            raise ValueError(f"{path} is outside the public calculation contracts")
    module, name = path.rsplit(".", 1)
    func = getattr(import_module(module), name)
    if not inspect.isfunction(func) or func.__module__ != module:
        raise ValueError(f"{path} must be a function defined in {module}")
    return func


def calculation(cfg, func):
    params = inspect.signature(func)
    supplied = cfg["fixed"].keys() | cfg["axes"].keys()
    params.bind(**dict.fromkeys(supplied))
    for name, param in params.parameters.items():
        if name not in supplied and param.default is not None:
            raise ValueError(f"specify {name} explicitly in fixed or axes")
    output = cfg["output"]

    def evaluate(**inputs):
        try:
            result = func(**inputs)
            if is_dataclass(result):
                result = {f.name: getattr(result, f.name) for f in fields(result)}
            elif isinstance(result, Real):
                result = {"value": result}
            value = number(result[output], output)
            limits = cfg["limits"]
            if (
                not limits.get("valid_min", value)
                <= value
                <= limits.get("valid_max", value)
            ):
                raise ValueError(f"{output}={value} outside the declared valid range")
            row = {output: value}
            for key in cfg["flags"]:
                flag = result[key]
                if not isinstance(flag, (str, bool)) or not str(flag).strip():
                    raise ValueError(f"{key} needs a boolean or text flag")
                row[key] = flag
            return row
        except Exception as exc:
            raise ValueError(f"{cfg['function']} at {inputs}: {exc}") from exc

    return evaluate


def probe_points(axes):
    mids = {
        k: [a + (b - a) / 2 for a, b in itertools.pairwise(v)] for k, v in axes.items()
    }
    for varying in [(k,) for k in axes] + [tuple(axes)]:
        ranges = [mids[k] if k in varying else axes[k] for k in axes]
        for coords in itertools.product(*ranges):
            yield dict(zip(axes, coords))


def build(cfg, allowed=None):
    """Check a two- or three-axis configuration with an optional extra function path.

    Fixed inputs, increasing axis bounds, optional output bounds and the
    calculated output are finite real scalars. Error limits are finite and
    nonnegative. Counts and the grid cap are plain integers, with at least
    two nodes per axis and at most 20,000 nodes overall. Governing flags
    are nonempty text or booleans. Function paths follow resolve().
    """
    grid = grid_from_config(cfg)
    # Validate before converting (NumPy timedeltas are Integral). Pass native
    # numbers to calculations and JSON without changing the caller's config.
    cfg = deepcopy(cfg)
    for section in (cfg["fixed"], *cfg["axes"].values(), cfg["limits"]):
        for key, value in section.items():
            if type(value) not in (int, float):
                section[key] = (
                    int(value) if isinstance(value, Integral) else finite(key, value)
                )

    func = resolve(cfg["function"], allowed)
    evaluate = calculation(cfg, func)
    limits, output = cfg["limits"], cfg["output"]
    table = sweep(
        evaluate,
        grid,
        cfg["fixed"],
        flags=cfg["flags"],
        refine=False,
        max_cells=limits["max_cells"],
    )
    report = check(table, [NoNaN()])
    if not report.ok:
        raise ValueError(report.violations[0])
    # Wall time is not part of the dataset identity.
    del table.meta["build_seconds"]
    table.meta.update(
        cfg,
        checked=report.checked,
        method_sha256=digest(Path(inspect.getfile(func))),
        intended_use="Screening result. Verify with a qualified engineer before use.",
        interpolation_policy="Diagnostics only. Use direct calls across flag changes.",
    )

    probes = []
    for point in probe_points(table.axes):
        direct = evaluate(**table.fixed, **point)
        estimate = lookup(table, point)
        # Only a boundary visible from the saved corners survives CSV readback.
        for flag, uniform in estimate.flags.items():
            if direct[flag] != uniform:
                raise ValueError(
                    f"{point}: direct {flag}={direct[flag]!r} contradicts "
                    f"uniform corner value {uniform!r}"
                )
        if not estimate.trusted and not estimate.flag_boundary:
            raise ValueError(f"untrusted interpolation at {point}")
        error = finite("absolute error", abs(estimate.values[output] - direct[output]))
        if not estimate.flag_boundary and error > limits["max_abs_error"]:
            raise ValueError(
                f"{point}: error {error} exceeds max_abs_error={limits['max_abs_error']}"
            )
        probes.append(
            dict(
                point=point,
                direct=direct,
                abs_error=error,
                nonlinear=error > limits["nonlinear_abs"],
                flag_boundary=estimate.flag_boundary,
            )
        )
    within = [p["abs_error"] for p in probes if not p["flag_boundary"]]
    table.meta["interpolation"] = {
        "method": "Multilinear vs direct at every edge midpoint and cell centre",
        "probes": len(probes),
        "flag_changes": len(probes) - len(within),
        "nonlinear": sum(p["nonlinear"] for p in probes),
        "max_abs_error_within_regime": max(within, default=None),
        "max_abs_error_all": max(p["abs_error"] for p in probes),
    }
    return table, probes


def chart(table, probes, path):
    from matplotlib.figure import Figure

    x, y, *third = table.inputs
    output = table.outputs[0]
    units = table.meta["units"]

    def label(key):
        return f"{key} [{units[key]}]"

    def scatter(ax, rows, **kwargs):
        return ax.scatter([r[x] for r in rows], [r[y] for r in rows], **kwargs)

    fig = Figure(figsize=(10, 4.8), layout="constrained")
    values, marks = fig.subplots(1, 2, sharex=True, sharey=True)
    rows = table
    title = "Calculated nodes"
    if third:
        z = third[0]
        level = table.axes[z][len(table.axes[z]) // 2]
        rows = [r for r in table if r[z] == level]
        title += f" at {z} = {level:g} {units[z]}"
    nodes = scatter(
        values, rows, c=[r[output] for r in rows], cmap="viridis", marker="s", s=58
    )
    fig.colorbar(nodes, ax=values, label=label(output))
    values.set_title(title)
    marks.set_title("Midpoint checks" + (" across all slices" if third else ""))
    scatter(marks, [p["point"] for p in probes], s=7, color="#bccbd5", label="Checked")
    for key, marker, color, text in [
        ("nonlinear", "o", "#c35d00", "Nonlinear"),
        ("flag_boundary", "x", "#732877", "Case change"),
    ]:
        points = [p["point"] for p in probes if p[key]]
        if points:
            scatter(marks, points, marker=marker, color=color, s=24, label=text)
    marks.legend(loc="upper center", bbox_to_anchor=(0.5, -0.18), ncol=3, fontsize=8)
    for ax in (values, marks):
        ax.set_xlabel(label(x))
    values.set_ylabel(label(y))
    fixed = ", ".join(f"{k} = {v} {units[k]}" for k, v in table.fixed.items())
    fig.suptitle(
        table.meta["function"].split(".")[-1] + ("\n" + fixed if fixed else "")
    )
    fig.savefig(path, dpi=120)


def digest(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def contents(folder):
    return {p.name: digest(p) for p in sorted(folder.iterdir())}


def publish(table, probes, out):
    """Publish only a complete build. An identical second run is a no-op."""
    if out.is_symlink() or (out.exists() and not out.is_dir()):
        raise ValueError(f"expected an output directory at {out}")
    out.parent.mkdir(parents=True, exist_ok=True)
    with TemporaryDirectory(dir=out.parent) as temp:
        stage = Path(temp)
        files = save(table, stage / "table")
        if read_csv(files["csv"]) != table:
            raise ValueError("CSV readback differs from calculated rows")
        chart(table, probes, stage / "chart.png")
        (stage / "probes.json").write_text(
            json.dumps(probes, allow_nan=False) + "\n", encoding="utf-8"
        )
        hashes = contents(stage)
        summary = {**table.meta, "sha256": hashes}
        (stage / "summary.json").write_text(
            json.dumps(summary, indent=2, allow_nan=False) + "\n", encoding="utf-8"
        )
        if out.exists() and any(out.iterdir()):
            if (
                {p.name for p in out.iterdir()} != {p.name for p in stage.iterdir()}
                or any(p.is_symlink() or not p.is_file() for p in out.iterdir())
                or contents(out) != contents(stage)
            ):
                raise ValueError(f"{out} contains different files, choose a new --out")
            return
        stage.rename(out)


def main(argv=None):
    parser = argparse.ArgumentParser(
        description=__doc__,
        formatter_class=argparse.RawDescriptionHelpFormatter,
        epilog="Example: python scripts/reusable/lookup_from_config.py examples/lookup/seismic_force.yaml",
    )
    parser.add_argument("config", type=Path)
    parser.add_argument(
        "--out", type=Path, help="new directory (default reports/lookup/<config stem>)"
    )
    parser.add_argument(
        "--dry", action="store_true", help="compute and check without writing files"
    )
    parser.add_argument(
        "--allow-function",
        metavar="PATH",
        help="explicitly trust one reviewed, pure digitalmodel function outside MCP contracts",
    )
    args = parser.parse_args(argv)
    try:
        if not args.config.is_file() or args.config.stat().st_size > 65536:
            raise ValueError(f"expected a YAML file up to 64 KiB at {args.config}")
        cfg = yaml.load(args.config.read_text(encoding="utf-8"), Loader=ConfigLoader)
        table, probes = build(cfg, args.allow_function)
        out = args.out or ROOT / "reports/lookup" / args.config.stem
        if not args.dry:
            publish(table, probes, out)
        print(
            json.dumps(
                dict(
                    out=str(out),
                    dry=args.dry,
                    cells=len(table),
                    **table.meta["interpolation"],
                )
            )
        )
    except Exception as exc:
        parser.error(str(exc))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
