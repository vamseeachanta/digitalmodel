#!/usr/bin/env python3.12
"""Refresh exact pytest IDs for the nightly run from JUnit XML or --durations=0 logs.

Run from the repository root. A complete run replaces the previous marker, so
tests that get faster return to the pull request gate. Use one input format per
run. JUnit includes setup and teardown by default and records test outcomes.
"""
import argparse
from collections import defaultdict
from decimal import Decimal, InvalidOperation
from fnmatch import fnmatchcase
from functools import lru_cache
from pathlib import Path
import re
import tomllib
import xml.etree.ElementTree as ET


def seconds(value):
    try:
        number = Decimal(str(value))
    except InvalidOperation as exc:
        raise ValueError("invalid time in seconds") from exc
    if not number.is_finite() or number < 0:
        raise ValueError("times must be finite and nonnegative")
    return number


@lru_cache(maxsize=4096)
def junit_prefix(file, classname):
    """Separate the module from nested test classes once per JUnit class."""
    parts = classname.split(".") if classname else []
    if file:
        module = file.removesuffix(".py").replace("/", ".")
        if classname == module:
            parts = []
        elif classname.startswith(module + "."):
            parts = classname[len(module) + 1:].split(".")
    else:
        # xunit2 omits file. The longest existing module handles nested classes.
        for end in range(len(parts), 0, -1):
            candidate = "/".join(parts[:end]) + ".py"
            if Path(candidate).is_file() or parts[end - 1].startswith("test_") or parts[end - 1].endswith("_test"):
                file, parts = candidate, parts[end:]
                break
    return "::".join([file, *parts])


def junit_id(case):
    file = case.get("file", "").replace("\\", "/").removeprefix("./")
    return junit_prefix(file, case.get("classname", "")) + "::" + case.get("name", "")


def junit_cases(path):
    for case in ET.parse(path).iter("testcase"):
        if any(case.find(tag) is not None for tag in ("failure", "error", "skipped")):
            continue
        props = {p.get("name"): p.get("value") for p in case.findall("properties/property")}
        yield junit_id(case), seconds(case.get("time")), props.get("test_budget_kind")


def log_cases(path):
    # Sum phases within a run, keeping parameter spaces, brackets and punctuation.
    totals = defaultdict(Decimal)
    with path.open(encoding="utf-8") as lines:
        for line in lines:
            match = re.match(r"\s*(\d+(?:\.\d+)?)s\s+(?:setup|call|teardown)\s+(.+)", line)
            if match:
                node = match[2].rstrip()
                # A worker diagnostic can interrupt a duration row. Keep spaces
                # inside parameter IDs, but never copy trailing prose to the marker.
                function = node.partition("[")[0].rsplit("::", 1)[-1]
                if not re.search(r"\s", function) and ("[" not in node or node.endswith("]")):
                    totals[node] += seconds(match[1])
    for node, elapsed in totals.items():
        yield node, elapsed, None


def settings(path):
    config = tomllib.loads(path.read_text(encoding="utf-8")) if path else {}
    limits = {kind: seconds(config.pop(kind + "_seconds", default))
              for kind, default in (("unit", 2), ("integration", 20))}
    keep = config.pop("keep", [])
    lists = config.pop("keep_lists", [])
    integration = config.pop("integration", [])
    if config or not all(isinstance(seq, list) and all(isinstance(v, str) for v in seq)
                         for seq in (keep, lists, integration)):
        raise ValueError("expected unit_seconds, integration_seconds and optional integration, keep and keep_lists arrays")
    protected = {line.strip() for name in lists for line in Path(name).read_text(encoding="utf-8").splitlines()
                 if line.strip() and not line.lstrip().startswith("#")}
    return limits, integration, keep, protected


def measure(paths, config):
    limits, patterns, keep, protected = settings(config)
    slow = {}
    count = 0
    for path in paths:
        cases = junit_cases if path.suffix.lower() == ".xml" else log_cases
        for node, elapsed, kind in cases(path):
            file, _, name = node.partition("::")
            if (not name or not file.endswith(".py") or file.startswith("/") or ":" in file
                    or ".." in Path(file).parts or not node.isprintable()):
                raise ValueError("expected a repository-relative pytest node ID")
            count += 1
            if kind == "keep" or node in protected or file in protected or any(fnmatchcase(node, p) for p in keep):
                continue
            if not kind:
                integration = ("integration" in Path(file).parts or Path(file).stem.startswith("test_integration")
                               or file.endswith("_integration.py") or any(fnmatchcase(node, p) for p in patterns))
                kind = "integration" if integration else "unit"
            if kind not in limits:
                raise ValueError("unexpected test_budget_kind in JUnit report")
            limit = limits[kind]
            if elapsed > limit and (node not in slow or elapsed > slow[node][0]):
                slow[node] = elapsed, kind, limit
    if not count:
        raise ValueError("no completed tests found, leaving the marker unchanged")
    return count, slow


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("reports", nargs="+", type=Path, help="JUnit .xml files or pytest duration logs")
    parser.add_argument("--config", type=Path, help="repository budget TOML")
    parser.add_argument("--out", type=Path, default=Path("tests/.slow-tests.txt"))
    args = parser.parse_args(argv)
    try:
        count, slow = measure(args.reports, args.config)
    except (OSError, ValueError, ET.ParseError) as exc:
        parser.error(str(exc))
    lines = []
    print(f"Measured {count} tests. Assigned {len(slow)} to the nightly run.")
    for node, (elapsed, kind, limit) in sorted(slow.items()):
        reason = f"{kind} {elapsed} s > {limit} s"
        lines.extend([f"# {reason}\n", f"{node}\n"])
        print(f"  {node} ({reason})")
    args.out.parent.mkdir(parents=True, exist_ok=True)
    args.out.write_text("".join(lines), encoding="utf-8")


if __name__ == "__main__":
    main()
