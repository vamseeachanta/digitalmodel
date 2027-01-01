"""Count the literature test vectors held in the YAML fixtures, by domain.

The audit reads ``tests/fixtures/test_vectors`` only and prints a JSON summary. It
checks what each record declares. It does not open a source or run a formula, so a
record with complete metadata is not thereby verified.

The literature_targets count includes all enabled literature records for
comparison with earlier audits. Use numerical_targets for #161. It also
requires unique IDs, traceable references, units, numerical answers and
tolerances.

Usage:
    python scripts/validation/audit_test_vector_coverage.py [--root DIR]

Exit code 0: every YAML file was read. Unmet targets are reported, not treated as
errors. Exit code 1: no fixture files, or a file that could not be read.
"""
from __future__ import annotations

import argparse
import json
import math
from collections import Counter, defaultdict
from pathlib import Path
from typing import Any

import yaml

DEFAULT_ROOT = Path(__file__).resolve().parents[2] / "tests/fixtures/test_vectors"
TOTAL_TARGET = 200
DOMAIN_TARGET = 10
PRIORITY_DOMAINS = (
    "cathodic_protection", "hydrodynamics", "mooring_risers", "structural",
    "viv_pipeline_subsea",
)
# Apply the five-case floor to every other study, including the disciplines
# previously grouped under drilling, mooring_risers and viv_pipeline_subsea.
OTHER_DOMAINS = (
    "asset_integrity", "diffraction", "drilling", "drilling_riser", "fatigue",
    "geotechnical", "marine", "metocean_diffraction", "naval_architecture",
    "pipelines", "production", "propeller", "subsea_risers", "thermal",
)
# Inventories of sources and constants, not collections of vectors.
INVENTORIES = {"document_intelligence/high-value-sources.yaml", "shared_parameters.yaml"}
LITERATURE_TYPES = {"standard", "textbook", "paper", "literature", "manual", "guideline"}


def _has(mapping: Any, *names: str) -> bool:
    return isinstance(mapping, dict) and any(mapping.get(name) not in (None, "", {}, [])
                                             for name in names)


def missing_metadata(record: dict, source: dict) -> list[str]:
    """Name the declarations a reader needs to trace and repeat this vector."""
    checks = {
        "inputs": _has(record, "inputs"),
        "outputs": _has(record, "outputs"),
        "units": (_has(record, "input_units") and _has(record, "output_units")),
        "source": (_has(record, "source_url", "source", "source_version")
                   or _has(source, "source_url")),
        "page_or_table": _has(record, "printed_page", "pdf_page", "source_table",
                              "source_section"),
        "tolerance": _has(record, "absolute_tolerance", "tolerance"),
        "tolerance_basis": _has(record, "tolerance_basis"),
    }
    return [name for name, present in checks.items() if not present]


def _finite(value: Any) -> bool:
    return type(value) is int or (isinstance(value, float) and math.isfinite(value))


def _numeric(value: Any) -> bool:
    return _finite(value) or (
        isinstance(value, list) and bool(value) and all(_finite(x) for x in value)
    )


def _numerical_case(record: dict, source: dict) -> bool:
    """Additional checks after the record passes missing_metadata."""
    references = (record.get("source"), record.get("source_url"), source.get("source_url"))
    if not any(isinstance(ref, str) and ref.strip() for ref in references):
        return False
    locators = ("printed_page", "pdf_page", "source_table", "source_section")
    if not any(str(record.get(key) or "").strip() for key in locators):
        return False
    for field in ("input", "output"):
        values, units = record[field + "s"], record[field + "_units"]
        if not isinstance(values, dict) or not isinstance(units, dict):
            return False
        if values.keys() != units.keys() or not all(
            isinstance(unit, str) and unit.strip() for unit in units.values()
        ):
            return False
    # Inputs can also name a curve, material, or another worked example.
    inputs = record["inputs"].values()
    if not any(map(_numeric, inputs)) or not all(
        _numeric(x) or (isinstance(x, str) and x.strip()) for x in inputs
    ):
        return False
    outputs = record["outputs"]
    if not all(_numeric(x) for x in outputs.values()):
        return False
    # Some cases specify absolute limits for zero outputs alongside a
    # relative tolerance for the remaining quantities.
    relative = record.get("tolerance")
    if relative is not None and (
        record.get("tolerance_kind") != "relative" or not _finite(relative) or relative < 0
    ):
        return False
    absolute = record.get("absolute_tolerance")
    if absolute is None:
        return relative is not None
    if not isinstance(absolute, dict):
        return _finite(absolute) and absolute >= 0
    return (absolute.keys() <= outputs.keys()
            and (relative is not None or absolute.keys() == outputs.keys())
            and all(_finite(x) and x >= 0 for x in absolute.values()))


def _records(data: Any) -> tuple[list[Any], str | None]:
    """Return the worked examples, or say why the file does not give any."""
    if not isinstance(data, dict):
        return [], "top level is not a mapping"
    if "worked_examples" not in data:
        return [], "no worked_examples list"
    if not isinstance(data["worked_examples"], list):
        return [], "worked_examples is not a list"
    return data["worked_examples"], None


def audit(root: Path) -> dict[str, Any]:
    """Summarise the fixtures below ``root``; raise if it holds no YAML file."""
    paths = sorted(root.rglob("*.yaml"), key=lambda path: path.relative_to(root).as_posix())
    if not paths:
        raise ValueError("no YAML fixture files found")
    domains: dict[str, Counter] = defaultdict(Counter)
    gaps: Counter = Counter()
    source_types: Counter = Counter()
    seen: dict[str, list[str]] = defaultdict(list)
    candidates: dict[str, str] = {}
    diagnostics: list[dict[str, str]] = []
    unreadable: list[str] = []

    def report(where: str, problem: str) -> None:
        diagnostics.append({"record": where, "problem": problem})

    for path in paths:
        name = path.relative_to(root).as_posix()
        if name in INVENTORIES:
            continue
        try:
            data = yaml.safe_load(path.read_text(encoding="utf-8"))
        except (OSError, UnicodeDecodeError, yaml.YAMLError):
            unreadable.append(name)
            continue
        records, problem = _records(data)
        if problem:
            report(name, problem)
            continue
        domain_name = name.split("/")[0] if "/" in name else "(root)"
        domain = domains[domain_name]
        source_type = str(data.get("source_type", "not declared")).lower()
        for number, record in enumerate(records, start=1):
            where = f"{name}#{number}"
            if not isinstance(record, dict):
                report(where, "record is not a mapping")
                continue
            domain["records"] += 1
            source_types[source_type] += 1
            identifier = record.get("id")
            has_id = isinstance(identifier, str) and bool(identifier.strip())
            if has_id:
                seen[identifier].append(where)
            else:
                domain["without_id"] += 1
            enabled = record.get("use_as_test")
            if not isinstance(enabled, bool):
                report(where, "use_as_test is not true or false")
            elif enabled:
                domain["test_enabled"] += 1
                if source_type in LITERATURE_TYPES:
                    domain["literature_test_enabled"] += 1
            missing = missing_metadata(record, data)
            gaps.update(missing)
            if not missing and has_id:
                domain["complete_metadata"] += 1
                if (enabled is True and source_type in LITERATURE_TYPES
                        and _numerical_case(record, data)):
                    candidates[identifier] = domain_name

    for identifier, places in sorted(seen.items()):
        if len(places) > 1:
            report(", ".join(places), f"duplicate id {identifier}")
            candidates.pop(identifier, None)

    numerical = Counter(candidates.values())
    numerical["total"] = len(candidates)
    targets = {"total": TOTAL_TARGET, **dict.fromkeys(PRIORITY_DOMAINS, DOMAIN_TARGET),
               **dict.fromkeys(OTHER_DOMAINS, 5)}
    fields = ("records", "test_enabled", "literature_test_enabled", "complete_metadata",
              "without_id")
    total = {field: sum(counts[field] for counts in domains.values()) for field in fields}
    return {
        "basis": "Declared metadata only; no source was opened and no formula was run.",
        "total": total,
        "domains": {name: {field: domains[name][field] for field in fields}
                    for name in sorted(set(domains) | set(PRIORITY_DOMAINS))},
        # A vector taken from this repository's own code cannot check that code, so
        # the targets count literature records only.
        "literature_targets": {
            name: {"target": target, "found": found, "met": found >= target}
            for name, target, found in (
                ("total", TOTAL_TARGET, total["literature_test_enabled"]),
                *((name, DOMAIN_TARGET, domains[name]["literature_test_enabled"])
                  for name in PRIORITY_DOMAINS))
        },
        "numerical_targets": {
            name: {"target": target, "found": numerical[name], "met": numerical[name] >= target}
            for name, target in targets.items()
        },
        "records_by_source_type": dict(sorted(source_types.items())),
        "records_missing_metadata": dict(sorted(gaps.items())),
        "diagnostics": diagnostics,
        "unreadable_files": unreadable,
    }


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--root", type=Path, default=DEFAULT_ROOT)
    try:
        summary = audit(parser.parse_args(argv).root)
    except ValueError as exc:
        print(json.dumps({"error": str(exc)}))
        return 1
    print(json.dumps(summary, indent=2))
    return 1 if summary["unreadable_files"] else 0


if __name__ == "__main__":
    raise SystemExit(main())
