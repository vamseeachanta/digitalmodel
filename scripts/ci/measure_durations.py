#!/usr/bin/env python3
"""Write scripts/ci/test_durations.json (seconds per test file) from JUnit XML.

The pull request gate (scripts/ci/fast_gate.py select --pr) leaves unchanged
test files slower than a few seconds to the nightly full run. It reads their
times from this file. Refresh it from a nightly run's JUnit artifact:

    python scripts/ci/measure_durations.py path/to/junit-dir-or-files...
"""

from __future__ import annotations

import argparse
from collections import Counter
import json
from pathlib import Path
import xml.etree.ElementTree as ET

ROOT = Path(__file__).resolve().parents[2]
OUTPUT = ROOT / "scripts/ci/test_durations.json"


def test_file(case: ET.Element, root: Path, cache: dict[str, str | None]) -> str | None:
    """The test file of a JUnit case, from its file attribute or its dotted class name."""
    if case.get("file"):
        return case.get("file")
    name = case.get("classname", "")
    if name not in cache:
        parts = name.split(".")
        cache[name] = next((path for i in range(len(parts), 0, -1)
                            if (root / (path := "/".join(parts[:i]) + ".py")).is_file()), None)
    return cache[name]


def durations(paths: list[Path], root: Path = ROOT) -> dict[str, float]:
    seconds: Counter[str] = Counter()
    cache: dict[str, str | None] = {}
    files = [f for p in paths for f in (sorted(p.rglob("*.xml")) if p.is_dir() else [p])]
    for path in files:
        for case in ET.parse(path).getroot().iter("testcase"):
            name = test_file(case, root, cache)
            if name:
                seconds[name] += float(case.get("time") or 0)
    return {name: round(value, 2) for name, value in sorted(seconds.items())}


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("junit", nargs="+", type=Path)
    parser.add_argument("--out", type=Path, default=OUTPUT)
    args = parser.parse_args()
    result = durations(args.junit)
    args.out.write_text(json.dumps(result, indent=0) + "\n", encoding="utf-8")
    print(f"{len(result)} test files, {round(sum(result.values()))} s in total -> {args.out}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
