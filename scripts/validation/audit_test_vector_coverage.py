#!/usr/bin/env python
"""Audit declared metadata coverage of the YAML test-vector fixtures (issue 161).

Reads YAML files beneath one fixture root and prints a JSON summary on stdout.
It counts records; it does not run formulas, import engineering modules, read
documents outside the root or use the network. "Metadata complete" means the
record declares the fields listed in REQUIRED below. It does not mean the
source, the transcription or the formula has been verified.

Usage: audit_test_vector_coverage.py [FIXTURE_ROOT]. Exit 0 when the audit
completes (gaps are reported, not errors); exit 1 on no YAML or a parse error.
"""

import argparse
import collections
import json
import pathlib
import sys

import yaml

DEFAULT_ROOT = pathlib.Path(__file__).resolve().parents[2] / "tests" / "fixtures" / "test_vectors"
HIGH_PRIORITY = (
    "cathodic_protection", "mooring_risers", "structural", "hydrodynamics", "viv_pipeline_subsea",
)
TARGET_PER_DOMAIN = 10
TARGET_TOTAL = 200
# source_type values that can establish literature origin; all others
# (python, analytical, solver runs, benchmarks, unknown) are counted apart.
LITERATURE = {"textbook", "standard", "paper", "journal", "handbook"}
TOLERANCE_FIELDS = ("tolerance", "absolute_tolerance", "relative_tolerance")
PAGE_FIELDS = ("printed_page", "pdf_page", "source_table", "source_figure")
REQUIRED = "id, inputs, outputs, units for every input and output, source locator and version, page or table, tolerance and tolerance basis"


class AuditError(Exception):
    """The fixture root cannot be audited (no YAML file, or a parse error)."""


def _present(value):
    return value is not None and value != "" and value != {} and value != []


def _units_cover(record, values_key, units_key):
    values, units = record.get(values_key), record.get(units_key)
    if not isinstance(values, dict) or not values or not isinstance(units, dict):
        return False
    return all(_present(units.get(name)) for name in values)


def _complete(record, header):
    def field(name):
        return record.get(name) if _present(record.get(name)) else header.get(name)

    return (
        _present(record.get("id"))
        and _units_cover(record, "inputs", "input_units")
        and _units_cover(record, "outputs", "output_units")
        and _present(field("source_url") or field("source"))
        and _present(field("source_version"))
        and any(_present(record.get(name)) for name in PAGE_FIELDS)
        and any(_present(record.get(name)) for name in TOLERANCE_FIELDS)
        and _present(record.get("tolerance_basis"))
    )


def _load(root):
    files = sorted(
        (path for path in root.rglob("*") if path.suffix in (".yaml", ".yml") and path.is_file()),
        key=lambda path: path.relative_to(root).as_posix(),
    )
    if not files:
        raise AuditError(f"no YAML files beneath {root.name}")
    loaded = []
    for path in files:
        rel = path.relative_to(root).as_posix()
        try:
            data = yaml.safe_load(path.read_text(encoding="utf-8"))
        except (yaml.YAMLError, UnicodeDecodeError) as exc:
            raise AuditError(f"cannot parse {rel}: {type(exc).__name__}") from None
        loaded.append((rel, data))
    return loaded


def _domain(rel):
    parts = rel.split("/")
    return parts[0] if len(parts) > 1 else "(root)"


def audit(root):
    """Return the coverage summary for the fixture tree at ``root``."""
    root = pathlib.Path(root)
    loaded = _load(root)
    diagnostics, records, inventories = [], [], {}
    without_examples = []
    for rel, data in loaded:
        header = data if isinstance(data, dict) else {}
        if rel.endswith("document_intelligence/high-value-sources.yaml"):
            inventories["document_intelligence_domains"] = len(header.get("domains") or {})
        if rel == "shared_parameters.yaml":
            sections = [v.values() if isinstance(v, dict) else v for v in header.values()
                        if isinstance(v, (dict, list))]
            params = [p for section in sections for p in section if isinstance(p, dict)]
            inventories["shared_parameters"] = {"total": len(params), "with_units": sum(
                _present(p.get("unit") or p.get("units")) for p in params)}
        if "worked_examples" not in header:
            without_examples.append(rel)
            continue
        examples = header["worked_examples"]
        if not isinstance(examples, list):
            diagnostics.append({"kind": "malformed_list", "locator": rel})
            continue
        for ordinal, record in enumerate(examples, start=1):
            locator = f"{rel}#{ordinal}"
            if not isinstance(record, dict):
                diagnostics.append({"kind": "malformed_record", "locator": locator})
                continue
            explicit = record.get("id") if _present(record.get("id")) else None
            records.append({
                "id": str(explicit) if explicit is not None else None,
                "locator": str(explicit) if explicit is not None else locator,
                "domain": _domain(rel),
                "source_type": str(header.get("source_type")),
                "use_as_test": record.get("use_as_test"),
                "complete": _complete(record, header),
                "has_tolerance": any(_present(record.get(n)) for n in TOLERANCE_FIELDS),
            })

    id_counts = collections.Counter(r["id"] for r in records if r["id"] is not None)
    duplicates = sorted(i for i, n in id_counts.items() if n > 1)
    diagnostics += [{"kind": "duplicate_id", "locator": i} for i in duplicates]
    for record in records:
        if record["id"] is None:
            diagnostics.append({"kind": "missing_id", "locator": record["locator"]})
        if not isinstance(record["use_as_test"], bool):
            diagnostics.append({"kind": "nonboolean_use_as_test", "locator": record["locator"]})
        if not record["has_tolerance"]:
            diagnostics.append({"kind": "missing_tolerance", "locator": record["locator"]})
        record["complete"] = record["complete"] and record["id"] not in duplicates
        record["literature"] = record["source_type"] in LITERATURE
        record["qualifying"] = (record["literature"] and record["complete"]
                                and record["use_as_test"] is True)

    def counts(sel):
        return {"records": len(sel), "test_enabled": sum(r["use_as_test"] is True for r in sel),
                "metadata_complete": sum(r["complete"] for r in sel),
                "literature_candidates": sum(r["literature"] for r in sel),
                "qualifying": sum(r["qualifying"] for r in sel)}

    high = {}
    for name in HIGH_PRIORITY:
        entry = counts([r for r in records if r["domain"] == name])
        entry["gap_to_target"] = max(0, TARGET_PER_DOMAIN - entry["qualifying"])
        high[name] = entry
    totals = counts(records)
    totals = {
        "files": len(loaded),
        "files_without_worked_examples": len(without_examples),
        "records_encountered": totals["records"],
        "test_enabled": totals["test_enabled"],
        "metadata_complete": totals["metadata_complete"],
        "literature_candidates": totals["literature_candidates"],
        "not_literature_origin": totals["records"] - totals["literature_candidates"],
        "qualifying": totals["qualifying"],
    }
    other = sorted({_domain(rel) for rel, _ in loaded} - set(HIGH_PRIORITY))
    return {
        "metadata_complete_means": REQUIRED,
        "totals": totals,
        "source_types": dict(sorted(collections.Counter(r["source_type"] for r in records).items())),
        "domains": {"high_priority": high, "other": other},
        "targets": {
            "per_high_priority_domain": TARGET_PER_DOMAIN,
            "total": TARGET_TOTAL,
            "total_gap": max(0, TARGET_TOTAL - totals["qualifying"]),
        },
        "inventories": inventories,
        "files_without_worked_examples": without_examples,
        "explicit_ids": sorted(id_counts),
        "metadata_complete_ids": sorted(r["id"] for r in records if r["complete"]),
        "diagnostics": sorted(diagnostics, key=lambda d: (d["kind"], d["locator"])),
    }


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("root", nargs="?", default=str(DEFAULT_ROOT))
    args = parser.parse_args(argv)
    try:
        summary = audit(args.root)
    except AuditError as exc:
        print(f"audit_test_vector_coverage: {exc}", file=sys.stderr)
        return 1
    print(json.dumps(summary, indent=2))
    return 0


if __name__ == "__main__":
    sys.exit(main())
