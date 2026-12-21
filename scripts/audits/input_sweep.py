#!/usr/bin/env python3
"""Offline, opt-in audit of numeric inputs to public digitalmodel functions.

Run with Python 3.12 on Linux. Only the controller writes the CSV. Tests are
parsed, never imported. The child guards are for trusted repository code, not
a sandbox for untrusted Python.
"""

from __future__ import annotations

import argparse
import ast
import csv
import dataclasses
import importlib
import inspect
import math
import multiprocessing as mp
import os
import re
import signal
import sys
import typing
import warnings
from collections import Counter, defaultdict
from collections.abc import Sequence
from concurrent.futures import ProcessPoolExecutor
from numbers import Integral, Real
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CSV = ROOT / "docs/audits/input-sweep-2026-12-20.csv"
COLUMNS = (
    "module",
    "function",
    "input",
    "kind",
    "result",
    "valid result",
    "effect",
    "status",
)
EFFECTS = ("pass from fail", "zero", "changed number", "unchanged")
KINDS = ("NaN", "negative")
# Skip external jobs and side effects even when a default would disable them.
UNSAFE = re.compile(
    r"^(?:write|save|export|download|upload|fetch|post|send|publish|delete|"
    r"launch|run|solve|simulate|start|submit|execute|render|plot|draw|generate_report|"
    r"to_csv|to_excel|to_parquet|savefig|dump|mkdir|makedirs|touch|unlink|rename|"
    r"remove|system|popen|fork|connect|urlopen|request|calculatestatics|runsimulation|"
    r"create_mesh|calculate_warping_properties|main|cli|router)(?:_|$)",
    re.I,
)
SOLVERS = {
    "OrcFxAPI",
    "OrcFxAPIConfig",
    "ansys",
    "gmsh",
    "sectionproperties",
    "openseespy",
    "abaqus",
    "bpy",
    "FreeCAD",
    "capytaine",
}


def discover(source):
    """Exclude unsafe definitions and local wrappers before importing anything."""
    for path in sorted(source.rglob("*.py")):
        parts = path.relative_to(source.parent).with_suffix("").parts
        if parts[-1] == "__init__":
            parts = parts[:-1]
        if not all(p.isidentifier() for p in parts):
            continue
        module = ".".join(parts)
        try:
            tree = ast.parse(path.read_bytes())
        except SyntaxError:
            continue
        calls = {}
        for node in tree.body:
            if isinstance(node, ast.FunctionDef):
                calls[node.name] = {
                    c.func.attr if isinstance(c.func, ast.Attribute) else c.func.id
                    for c in ast.walk(node)
                    if isinstance(c, ast.Call)
                    and isinstance(c.func, (ast.Name, ast.Attribute))
                }
        blocked = {
            name
            for name, targets in calls.items()
            if UNSAFE.match(name)
            or any(UNSAFE.match(t) for t in targets)
            or targets & {"Popen", "open", "Model", "compute_section_properties"}
        }
        while (
            more := {n for n, targets in calls.items() if targets & blocked} - blocked
        ):
            blocked.update(more)
        names = [n for n in calls if not n.startswith("_") and n not in blocked]
        if names:
            yield module, names


class Record(typing.NamedTuple):
    """An unevaluated constructor. Only matching dataclass hints can build it."""

    name: str
    args: list
    kwargs: dict


def arguments(call, constants):
    args = [literal(a, constants) for a in call.args]
    kwargs = {}
    for kw in call.keywords:
        value = literal(kw.value, constants)
        if kw.arg:
            kwargs[kw.arg] = value
        elif isinstance(value, dict):
            kwargs.update(value)
        else:
            raise ValueError
    return args, kwargs


def literal(node, constants):
    """Resolve simple constants and arithmetic, without eval or test execution."""
    if isinstance(node, ast.Name):
        return constants[node.id]
    if isinstance(node, ast.BinOp):
        a, b = literal(node.left, constants), literal(node.right, constants)
        if type(a) in (int, float) and type(b) in (int, float):
            return {
                ast.Add: lambda: a + b,
                ast.Sub: lambda: a - b,
                ast.Mult: lambda: a * b,
                ast.Div: lambda: a / b,
            }[type(node.op)]()
    if isinstance(node, ast.Call) and isinstance(node.func, ast.Name):
        name = node.func.id
        if name == "dict" and not node.args:
            return arguments(node, constants)[1]
        if name[0].isupper():
            return Record(name, *arguments(node, constants))
    return ast.literal_eval(node)


def examples(tests, modules):
    """Index literal calls by qualified function, including package re-exports."""
    owners = defaultdict(list)
    for mod, names in modules.items():
        for name in names:
            owners[name].append(mod)
    cases = defaultdict(list)
    for path in sorted(tests.rglob("*.py")):
        if not (path.name.startswith("test_") or path.stem.endswith("_test")):
            continue
        try:
            tree = ast.parse(path.read_bytes())
        except SyntaxError:
            continue
        aliases, constants = {}, {}
        for node in ast.walk(tree):
            if isinstance(node, ast.ImportFrom) and node.module:
                for alias in node.names:
                    aliases[alias.asname or alias.name] = node.module + "." + alias.name
            elif isinstance(node, ast.Import):
                for alias in node.names:
                    if alias.asname:
                        aliases[alias.asname] = alias.name
        # Use only module constants and direct assignments in the same test.
        scopes = [tree] + [n for n in ast.walk(tree) if isinstance(n, ast.FunctionDef)]
        for scope in scopes:
            if isinstance(scope, ast.FunctionDef) and re.search(
                r"reject|invalid|raises|nonfinite|_nan|_negative", scope.name
            ):
                continue
            local = constants.copy() if scope is not tree else constants
            for stmt in scope.body:
                if isinstance(stmt, (ast.With, ast.FunctionDef, ast.ClassDef)):
                    continue
                if isinstance(stmt, ast.Assign) and isinstance(
                    stmt.targets[0], ast.Name
                ):
                    key = stmt.targets[0].id
                    local.pop(key, None)
                    try:
                        local[key] = literal(stmt.value, local)
                    except (KeyError, ValueError, TypeError, ArithmeticError):
                        pass
                for call in (c for c in ast.walk(stmt) if isinstance(c, ast.Call)):
                    if not isinstance(call.func, (ast.Name, ast.Attribute)):
                        continue
                    root, dot, tail = ast.unparse(call.func).partition(".")
                    target = aliases.get(root, root) + dot + tail
                    package, _, name = target.rpartition(".")
                    matches = [
                        m
                        for m in owners.get(name, ())
                        if m == package or m.startswith(package + ".")
                    ]
                    if package in matches:
                        matches = [package]
                    if len(matches) != 1:
                        continue
                    samples = cases[matches[0], name]
                    if len(samples) >= 6:
                        continue
                    try:
                        args, kwargs = arguments(call, local)
                    except (KeyError, ValueError, TypeError, ArithmeticError):
                        continue
                    if (args, kwargs) not in samples:
                        samples.append((args, kwargs))
    return cases


def guard(event, args):
    """Deny indirect writes, network access, external processes and solver APIs."""
    if (
        event == "open"
        and args[2] & (os.O_WRONLY | os.O_RDWR | os.O_CREAT | os.O_TRUNC)
        or event == "import"
        and args[0].split(".")[0] in SOLVERS
        or event.startswith(
            ("socket.", "subprocess.", "os.exec", "os.spawn", "os.posix_spawn")
        )
        or event
        in {
            "os.system",
            "os.remove",
            "os.rename",
            "os.rmdir",
            "os.mkdir",
            "os.chmod",
            "os.truncate",
            "os.link",
            "os.symlink",
            "os.chdir",
        }
    ):
        raise PermissionError(event)


def child(pipe, fn, args, seconds):
    # Also bound the innermost call if the containing module hits its deadline.
    signal.signal(signal.SIGALRM, signal.SIG_DFL)
    signal.setitimer(signal.ITIMER_REAL, seconds + 1)
    try:
        pipe.send(fn(*args))
    except BaseException as exc:
        pipe.send(type(exc).__name__)
    finally:
        pipe.close()


def isolated(seconds, fn, *args):
    """Fork from a single-threaded worker. The parent owns the wall clock."""
    context = mp.get_context("fork")
    reader, writer = context.Pipe(duplex=False)
    process = context.Process(target=child, args=(writer, fn, args, seconds))
    with reader, writer:
        process.start()
        writer.close()
        try:
            if not reader.poll(seconds):
                return "timeout"
            return reader.recv()
        except EOFError:
            return "crash"
        finally:
            if process.is_alive():
                process.kill()
            process.join()
            process.close()


def guess(annotation, name, depth=0):
    """Small, finite fallback samples, including simple input records."""
    if depth > 2:
        raise ValueError
    args = typing.get_args(annotation)
    if typing.get_origin(annotation) is typing.Literal:
        return args[0]
    if args and type(None) in args:
        return guess(next(a for a in args if a is not type(None)), name, depth + 1)
    if annotation is bool:
        return False
    if annotation is int:
        return 3
    if annotation is float or annotation is inspect.Parameter.empty:
        if name == "tp_s":
            return 8.0
        if re.search(r"ratio|fraction|coefficient|porosity|efficiency|^nu$|^mu$", name):
            return 0.3
        if re.search(r"thickness|^wt$|^t$", name):
            return 0.05
        return 1.0
    if getattr(annotation, "__name__", "") == "ndarray":
        import numpy as np

        return np.array([0.2, 0.5, 0.8, 1.0])
    if args and typing.get_origin(annotation) in (list, tuple, Sequence):
        if args[0] in (float, int):
            return (1, 2, 3) if typing.get_origin(annotation) is tuple else [1, 2, 3]
    if isinstance(annotation, type) and dataclasses.is_dataclass(annotation):
        hints = typing.get_type_hints(annotation)
        return annotation(
            **{
                f.name: guess(hints[f.name], f.name, depth + 1)
                for f in dataclasses.fields(annotation)
                if f.init and f.default is f.default_factory is dataclasses.MISSING
            }
        )
    raise ValueError


def fixture_calls(fn):
    """Test-based inputs for #5364 that need fixtures or a nonzero response."""
    key = fn.__module__ + "." + fn.__name__
    if key in {
        "digitalmodel.structural.structural_analysis.plate_metal_loss_ffs.assess_plate_uniform_loss",
        "digitalmodel.structural.structural_analysis.plate_metal_loss_ffs.assess_plate_local_loss",
    }:
        # test_plate_metal_loss_ffs.py, ship_plate and the local patch.
        from digitalmodel.structural.structural_analysis.models import (
            STEEL_AH36,
            PlateGeometry,
        )

        plate = PlateGeometry(2400.0, 800.0, 16.0)
        patch = [4.0, 400.0, 300.0] if "local" in key else [6.0]
        yield [plate, STEEL_AH36, *patch], {"sigma_x": 150.0}
    elif (
        key
        == "digitalmodel.structural.jacket_topside.member_checks.axial_compression_uc"
    ):
        # test_jacket_topside.py tubular dimensions at the default effective length.
        yield [Record("TubularSection", [24.0, 0.75, 36.0], {}), 28.8], {}
    elif (
        key
        == "digitalmodel.subsea.flexible_pipes.design_checks_17J.verify_flexible_pipe"
    ):
        # test_flexible_pipes.py, test_verify_mbr_violation_fails.
        armour = Record("TensileArmour", [0.002, 30.0, 1400e6, 0.12, 0.006], {})
        yield [armour, 300e3, 3.0, 4.0], {"edition": "2008"}
    elif key == "digitalmodel.subsea.mooring_analysis.dynmoor.pership_forces":
        # test_dynmoor.py, in-range stagger from test_pership_matches_oracle.
        yield [600.0, 30000.0, 650.0, 35.0, 140000.0, -25.0, 10.5772, 50.0, 800.0], {}
    elif key == "digitalmodel.code_checks.dnv_os_f101.collapse_pressure":
        # test_dnv_os_f101.py, the case above the minimum ovality.
        yield [500.0, 20.0, 450.0, 210000.0], {"ovality": 0.02}
    elif key == "digitalmodel.subsea.connectors.bending_analysis.bending_from_radius":
        # test_connector_design.py section fixture below its limiting radius.
        yield (
            [Record("PipeSection", [0.273, 0.020], {}), 50.0],
            {"allowable_stress": 300e6},
        )


def inputs(fn, samples):
    sig = inspect.signature(fn)
    try:
        hints = typing.get_type_hints(fn)
    except (NameError, TypeError, AttributeError):
        hints = {}
    for args, kwargs in [*fixture_calls(fn), *samples]:
        try:
            bound = sig.bind(*args, **kwargs)
            for name, value in bound.arguments.items():
                if isinstance(value, Record):
                    cls = hints.get(name)
                    if not dataclasses.is_dataclass(cls) or cls.__name__ != value.name:
                        raise ValueError
                    bound.arguments[name] = cls(*value.args, **value.kwargs)
        except (TypeError, ValueError):
            continue
        bound.apply_defaults()
        yield "tests", bound
    bound = sig.bind_partial()
    bound.apply_defaults()
    try:
        for name, p in sig.parameters.items():
            if name not in bound.arguments:
                bound.arguments[name] = guess(hints.get(name, p.annotation), name)
        yield "signature", bound
    except (ValueError, KeyError, NameError, TypeError, ArithmeticError):
        return


def leaves(value, path=()):
    """Numeric and verdict leaves. Never copy free text into an artifact."""
    if len(path) > 6:
        return
    if isinstance(value, bool) or type(value).__name__ == "bool_":
        yield path, bool(value)
    elif isinstance(value, Real):
        yield path, int(value) if isinstance(value, Integral) else float(value)
    elif isinstance(value, str):
        if value.lower() in ("pass", "fail"):
            yield path, value.lower()
    elif dataclasses.is_dataclass(value) and not isinstance(value, type):
        for field in dataclasses.fields(value):
            if field.init:
                yield from leaves(getattr(value, field.name), path + (field.name,))
    elif isinstance(value, dict):
        for key, item in value.items():
            if isinstance(key, str) and key.isidentifier():
                yield from leaves(item, path + (key,))
    elif isinstance(value, Record):
        raise ValueError("unresolved constructor")
    elif isinstance(value, (tuple, list)) or type(value).__name__ == "ndarray":
        for i, item in enumerate(value):
            yield from leaves(item, path + (i,))


def label(path):
    return "".join(f"[{k}]" if isinstance(k, int) else "." + k for k in path).lstrip(
        "."
    )


def replace(value, path, bad):
    """Rebuild records through their constructors, preserving validation."""
    if not path:
        return bad
    key, *rest = path
    if dataclasses.is_dataclass(value):
        item = replace(getattr(value, key), rest, bad)
        return dataclasses.replace(value, **{key: item})
    if isinstance(value, tuple):
        return value[:key] + (replace(value[key], rest, bad),) + value[key + 1 :]
    result = value.copy()
    result[key] = replace(value[key], rest, bad)
    return result


def invoke(fn, bound, path=None, bad=None):
    if path:
        bound.arguments = replace(bound.arguments, path, bad)
    result = fn(*bound.args, **bound.kwargs)
    # Diagnostic details can include an infinite Euler stress at zero
    # effective length even when the reported check is finite.
    return {
        p: float(x) if type(x) is int else x
        for p, x in leaves(result)
        if not p or p[0] != "details"
    }


def finite(values):
    return all(not isinstance(v, float) or math.isfinite(v) for v in values)


def verdict(path, value):
    if type(value) is str:
        return value == "pass"
    if type(value) is bool and (
        not path
        or re.search(
            r"(?:^|_)(pass(?:es|ed)?|status|ok|adequate|acceptable|safe|feasible|contained|fits|valid|verdict)(?:$|_)",
            str(path[-1]),
            re.I,
        )
    ):
        return value
    return None


def finding(valid, result):
    """Select one comparable output per mutation, prioritising verdict reversals."""
    choices = []
    complete = finite(result.values())
    for path, before in valid.items():
        after = result.get(path)
        if type(after) is not type(before):
            continue
        key = label(path)
        if isinstance(after, (bool, str)):
            if not verdict(path, after):
                continue
            effect = "unchanged" if verdict(path, before) else "pass from fail"
        elif not math.isfinite(after):
            continue
        elif before == after:
            # A constant field alongside NaN is not evidence of a finite answer.
            if not complete:
                continue
            effect = "unchanged"
        elif after == 0:
            effect = "zero"
        else:
            effect = "changed number"
        choices.append((EFFECTS.index(effect), key, before, after))
    if not choices:
        return None
    rank, key, before, after = min(choices, key=lambda c: c[0])
    prefix = key + "=" if key else ""
    return prefix + str(after), prefix + str(before), EFFECTS[rank]


def probe(fn, samples, seconds, counts):
    baseline = None
    for source, bound in inputs(fn, samples):
        numbers = {p: x for p, x in leaves(bound.arguments) if type(x) in (int, float)}
        if not 1 <= len(numbers) <= 40 or not finite(numbers.values()):
            continue
        valid = isolated(seconds, invoke, fn, bound)
        if isinstance(valid, str):
            counts["baseline " + valid] += 1
            if valid in ("timeout", "crash", "PermissionError"):
                break
            continue
        if not valid or not finite(valid.values()):
            continue
        decisions = {verdict(k, v) for k, v in valid.items()} - {None}
        if baseline is None or False in decisions:
            baseline = source, bound, numbers, valid
        if False in decisions or not decisions:
            break
    if baseline is None:
        return []
    source, bound, numbers, valid = baseline
    counts[source] += 1
    counts[
        "nested baselines" if any(len(p) > 1 for p in numbers) else "flat baselines"
    ] += 1
    rows = []
    for path, x in numbers.items():
        negative = -x if x > 0 else type(x)(-2 if x == -1 else -1)
        for kind, bad in zip(KINDS, (math.nan, negative)):
            result = isolated(seconds, invoke, fn, bound, path, bad)
            counts["mutations"] += 1
            if isinstance(result, str):
                counts["mutation " + result] += 1
            elif match := finding(valid, result):
                rows.append((label(path), kind, *match))
            else:
                counts["no comparable finding"] += 1
    counts[source + " with findings"] += bool(rows)
    return rows


def audit_module(module, cases, seconds):
    # Keep import output and exception messages (potentially private) out of reports.
    with open(os.devnull, "w", encoding="utf-8") as sink:
        os.dup2(sink.fileno(), 1)
        os.dup2(sink.fileno(), 2)
    sys.dont_write_bytecode = True
    sys.addaudithook(guard)
    warnings.simplefilter("ignore")
    mod = importlib.import_module(module)
    rows, counts = [], Counter()
    for name, samples in cases.items():
        fn = vars(mod).get(name)
        if not inspect.isfunction(fn) or fn.__module__ != module:
            continue
        try:
            for row in probe(fn, samples, seconds, counts):
                rows.append((module, name, *row, "open"))
        except Exception as exc:
            counts["unsupported " + type(exc).__name__] += 1
    return rows, counts


def audit(job):
    module, cases, seconds = job
    # A second deadline covers module initialisation and signature inspection.
    outcome = isolated(
        30 + len(cases) * seconds * 2, audit_module, module, cases, seconds
    )
    if isinstance(outcome, str):
        return [], Counter({"module " + outcome: 1})
    return outcome


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output", type=Path, default=CSV)
    parser.add_argument("--timeout", type=float, default=3.0, help="seconds per call")
    parser.add_argument("--workers", type=int, default=4)
    parser.add_argument("--module", default="digitalmodel", help="dotted module prefix")
    args = parser.parse_args()
    if args.module != "digitalmodel" and args.output.resolve() == CSV:
        parser.error("choose --output for a partial run to preserve the full audit")
    if args.timeout <= 0 or not math.isfinite(args.timeout):
        parser.error("timeout must be finite and positive")
    sys.path.insert(0, str(ROOT / "src"))
    modules = {
        m: names
        for m, names in discover(ROOT / "src/digitalmodel")
        if m == args.module or m.startswith(args.module + ".")
    }
    if not modules:
        parser.error("no matching modules")
    print(
        f"Discovered {sum(map(len, modules.values()))} candidates in {len(modules)} modules",
        flush=True,
    )
    cases = examples(ROOT / "tests", modules)
    jobs = [
        (m, {n: cases[m, n] for n in names}, args.timeout)
        for m, names in modules.items()
    ]
    print(
        f"Found {sum(bool(x) for x in cases.values())} functions with test calls",
        flush=True,
    )
    # Share common numerical dependencies across forks, with single-threaded BLAS.
    for key in (
        "OPENBLAS_NUM_THREADS",
        "MKL_NUM_THREADS",
        "OMP_NUM_THREADS",
        "NUMEXPR_NUM_THREADS",
    ):
        os.environ[key] = "1"
    for dependency in (
        "numpy",
        "scipy.optimize",
        "scipy.stats",
        "scipy.signal",
        "pandas",
    ):
        try:
            importlib.import_module(dependency)
        except ImportError:
            pass
    counts, rows, called = Counter(), [], Counter()
    with ProcessPoolExecutor(args.workers, mp_context=mp.get_context("fork")) as pool:
        for i, (found, stats) in enumerate(pool.map(audit, jobs), 1):
            group = jobs[i - 1][0].split(".")[1]
            called[group] += stats["tests"] + stats["signature"]
            counts.update(stats)
            rows.extend(found)
            if i % 100 == 0:
                print(f"{i} modules, {len(rows)} findings", flush=True)
    with args.output.open("w", encoding="utf-8", newline="") as file:
        writer = csv.writer(file, lineterminator="\n")
        writer.writerow(COLUMNS)
        writer.writerows(sorted(rows))
    print(counts)
    print("group,called,flagged,NaN,negative")
    for group in sorted(called):
        matches = [r for r in rows if r[0].split(".")[1] == group]
        per_kind = [len({r[:2] for r in matches if r[3] == kind}) for kind in KINDS]
        print(group, called[group], len({r[:2] for r in matches}), *per_kind, sep=",")
    print(
        "Single-level inputs",
        len({row[:2] for row in rows if not re.search(r"[.\[]", row[2])}),
    )
    for kind in KINDS:
        print(kind, len({row[:2] for row in rows if row[3] == kind}))
    print(
        f"{counts['tests'] + counts['signature']} baselines, "
        f"{len(set(row[:2] for row in rows))} functions with {len(rows)} findings"
    )


if __name__ == "__main__":
    main()
