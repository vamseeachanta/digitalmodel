#!/usr/bin/env python3
"""Build a cited reference catalogue from approved YAML records.

Each field is a required Draft 2020-12 property schema. A field's optional
unit names a key in units. Constraints can be inline or in constraints by
field name. Use definitions for shared schemas and #/$defs/name for local
references. The generator supplies id and citation_id as required strings.

Citations are keyed by citation_id. Supply citation_fields to specify the
required citation properties, otherwise include at least a nonblank title.
Quote dates and numeric identifiers. No records are inferred or converted.
"""

from __future__ import annotations

import argparse
import json
import re
import shutil
import sys
from contextlib import contextmanager, nullcontext
from pathlib import Path
from tempfile import mkdtemp

import yaml
from jsonschema import Draft202012Validator, SchemaError, ValidationError

if __name__ == "__main__":
    sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "src"))

from digitalmodel.data_systems.engineering_databases import (
    _citation_address,
    _finite,
    _UniqueSafeLoader,
)

# Only accept keywords we validate. In particular, no alternate dialects,
# base URIs or dynamic references can change resolution of a local $ref.
LEAF_KEYWORDS = frozenset(
    "type title description enum const minimum maximum exclusiveMinimum "
    "exclusiveMaximum multipleOf pattern minLength maxLength minItems maxItems "
    "uniqueItems minProperties maxProperties required dependentRequired "
    "minContains maxContains".split()
)
CITATION_SCHEMA = "schema.json#/$defs/citation"
EXAMPLE = "python scripts/reusable/build_reference_catalogue_files.py examples/reusable/reference_catalogue/catalogue.yml --output-dir build/reference_catalogue"


class CatalogueLoader(_UniqueSafeLoader):
    """Keep YAML input a tree of JSON values, with no implicit key coercion."""

    def compose_node(self, parent, index):
        if self.check_event(yaml.AliasEvent):
            raise ValueError("YAML aliases are unsupported")
        if self.peek_event().tag is not None:
            raise ValueError("explicit YAML tags are unsupported")
        node = super().compose_node(parent, index)
        # YAML 1.1 reads 010 as octal and 1:20 as a number of seconds.
        if node.tag in {"tag:yaml.org,2002:int", "tag:yaml.org,2002:float"}:
            if ":" in node.value or re.match(r"[-+]?0[0-9_]", node.value):
                raise ValueError(f"ambiguous numeric value at {node.start_mark}")
        if isinstance(node, yaml.MappingNode):
            for key, _ in node.value:
                if key.tag != "tag:yaml.org,2002:str" or not key.value.strip():
                    raise ValueError(
                        f"expected a nonblank string key at {key.start_mark}"
                    )
        return node


def mapping(value, name):
    if not isinstance(value, dict) or not value:
        raise ValueError(f"{name} must be a nonempty mapping")
    return value


def text(value, name):
    if not isinstance(value, str) or not value.strip() or value != value.strip():
        raise ValueError(f"{name} must be a nonblank string without surrounding spaces")
    return value


def closed_object(properties):
    return {
        "type": "object",
        "required": list(properties),
        "additionalProperties": False,
        "properties": properties,
    }


def check_rules(rule, definitions, units):
    """Reject ignored constraints and remote lookups, even in unused branches."""
    if isinstance(rule, bool):
        return
    for key, value in rule.items():
        if key == "$ref":
            if (
                not re.fullmatch(r"#/\$defs/[\w.-]+", value)
                or value.removeprefix("#/$defs/") not in definitions
            ):
                raise ValueError(f"expected a local definition, got {value!r}")
        elif key == "x-unit":
            if value not in units.values():
                raise ValueError(f"unknown unit {value!r}")
        elif key in {"properties", "patternProperties", "dependentSchemas"}:
            for child in value.values():
                check_rules(child, definitions, units)
        elif key in {"allOf", "anyOf", "oneOf", "prefixItems"}:
            for child in value:
                check_rules(child, definitions, units)
        elif key in {
            "additionalProperties",
            "items",
            "contains",
            "propertyNames",
            "not",
            "if",
            "then",
            "else",
            "unevaluatedItems",
            "unevaluatedProperties",
        }:
            check_rules(value, definitions, units)
        elif key not in LEAF_KEYWORDS:
            raise ValueError(f"unsupported schema keyword {key!r}")


def record_schema(spec, units, citations):
    fields = mapping(spec["fields"], "fields")
    constraints = spec.get("constraints", {})
    if not isinstance(constraints, dict) or constraints.keys() - fields.keys():
        raise ValueError("constraints must be keyed by declared fields")
    properties = {}
    for name, field in fields.items():
        rule = mapping(field, f"fields.{name}").copy()
        if name in constraints:
            extra = mapping(constraints[name], f"constraints.{name}")
            if rule.keys() & extra.keys():
                raise ValueError(f"duplicate constraint for {name}")
            rule.update(extra)
        if "unit" in rule:
            unit = text(rule.pop("unit"), f"{name}.unit")
            if unit not in units:
                raise ValueError(f"unknown unit {unit!r} for {name}")
            if "x-unit" in rule:
                raise ValueError(f"duplicate unit for {name}")
            rule["x-unit"] = units[unit]
        if not rule.keys() & {
            "type",
            "enum",
            "const",
            "$ref",
            "oneOf",
            "anyOf",
            "allOf",
        }:
            raise ValueError(f"missing type or schema for {name}")
        properties[name] = rule
    for name in ("id", "citation_id"):
        rule = {"type": "string", "pattern": r"^\S(?:.*\S)?$"}
        if name == "citation_id":
            rule["enum"] = sorted(citations)
        if name in properties:
            rule["allOf"] = [properties[name]]
        properties[name] = rule
    return closed_object(properties)


def check_records(records, citations):
    if not isinstance(records, list) or not records:
        raise ValueError("records must be a nonempty list")
    seen, used = set(), set()
    for index, row in enumerate(records):
        mapping(row, f"records[{index}]")
        identifier = text(row.get("id"), f"records[{index}].id")
        if identifier in seen:
            raise ValueError(f"duplicate record id {identifier!r}")
        seen.add(identifier)
        ref = text(row.get("citation_id"), f"records[{index}].citation_id")
        if ref not in citations:
            raise ValueError(f"unresolved citation {ref!r} in {identifier}")
        used.add(ref)
    if unused := citations.keys() - used:
        raise ValueError(f"unreferenced citations: {sorted(unused)}")
    for key, entry in citations.items():
        url = mapping(entry, f"citations.{key}").get("url")
        if url is not None:
            _citation_address(text(url, f"citations.{key}.url"))


def build(spec):
    """Check the complete contract before returning any file contents."""
    required = {"database", "units", "fields", "records", "citations"}
    optional = {"constraints", "definitions", "citation_fields"}
    mapping(spec, "catalogue")
    if missing := required - spec.keys():
        raise ValueError(f"missing keys: {sorted(missing)}")
    if unknown := spec.keys() - required - optional:
        raise ValueError(f"unknown keys: {sorted(unknown)}")
    _finite(spec)
    json.dumps(spec, allow_nan=False)  # Reject non-JSON YAML values, including dates.
    units = mapping(spec["units"], "units")
    for key, unit in units.items():
        text(unit, f"units.{key}")
    citations = mapping(spec["citations"], "citations")
    records = spec["records"]
    check_records(records, citations)

    data = {
        "schema_version": 1,
        "database": text(spec["database"], "database"),
        "units": units,
        "records": records,
    }
    sources = {
        "schema_version": 1,
        "citation_schema": CITATION_SCHEMA,
        "citations": citations,
    }
    definitions = spec.get("definitions", {})
    if not isinstance(definitions, dict) or definitions.keys() & {
        "record",
        "citation",
        "sources",
    }:
        raise ValueError(
            "definitions must be a mapping without record, citation or sources"
        )
    definitions = definitions.copy()
    definitions["record"] = record_schema(spec, units, citations)
    if "citation_fields" in spec:
        definitions["citation"] = closed_object(
            mapping(spec["citation_fields"], "citation_fields")
        )
    else:
        definitions["citation"] = {
            "type": "object",
            "required": ["title"],
            "properties": {"title": {"type": "string", "pattern": r"\S"}},
        }
    definitions["sources"] = closed_object(
        {
            "schema_version": {"const": 1},
            "citation_schema": {"const": CITATION_SCHEMA},
            "citations": closed_object(
                {key: {"$ref": "#/$defs/citation"} for key in citations}
            ),
        }
    )
    schema = {
        "$schema": "https://json-schema.org/draft/2020-12/schema",
        **closed_object(
            {
                "schema_version": {"const": 1},
                "database": {"const": data["database"]},
                "units": {"const": units},
                "records": {
                    "type": "array",
                    "minItems": 1,
                    "items": {"$ref": "#/$defs/record"},
                },
            }
        ),
        "$defs": definitions,
    }
    Draft202012Validator.check_schema(schema)
    for rule in definitions.values():
        check_rules(rule, definitions, units)
    Draft202012Validator(schema).validate(data)
    Draft202012Validator({"$ref": "#/$defs/sources", "$defs": definitions}).validate(
        sources
    )
    return {
        "data.json": json.dumps(data, indent=2, allow_nan=False) + "\n",
        "schema.json": json.dumps(schema, indent=2, allow_nan=False) + "\n",
        "sources.yml": yaml.safe_dump(sources, sort_keys=False, allow_unicode=True),
    }


def replace_together(changes, output):
    """Replace every target or restore the previous file set.

    Each existing target is copied, with its timestamps, before the first
    replacement. If any replacement fails, replaced targets get their copies
    back and newly created targets are removed. If a restore also fails, the
    copies are kept and their folder is named in the error.
    """
    stage = Path(mkdtemp(dir=output, prefix=".catalogue-"))
    keep = False
    try:
        backups = {}
        for target, content in changes.items():
            (stage / target.name).write_bytes(content)
            if target.exists():
                backups[target] = stage / f"{target.name}.previous"
                shutil.copy2(target, backups[target])
        done = []
        try:
            for target in changes:
                (stage / target.name).replace(target)
                done.append(target)
        except OSError as failure:
            problems = []
            for target in reversed(done):
                try:
                    if target in backups:
                        backups[target].replace(target)
                    else:
                        target.unlink()
                except OSError as exc:
                    problems.append(f"{target.name}: {exc}")
            if problems:
                keep = True
                raise OSError(
                    f"replacement failed ({failure}) and restore failed "
                    f"({'; '.join(problems)}); previous files kept in {stage}"
                ) from failure
            raise OSError(
                f"replacement failed, previous files restored: {failure}"
            ) from failure
    finally:
        if not keep:
            shutil.rmtree(stage, ignore_errors=True)


@contextmanager
def _writer_lock(output):
    """Claim the directory before reading targets and until rollback finishes."""
    output.mkdir(parents=True, exist_ok=True)
    lock = output / ".catalogue-writer"
    lock.mkdir()  # Atomic across processes. A competing writer must retry.
    try:
        yield
    finally:
        lock.rmdir()


def generate(source: Path, output: Path, dry: bool):
    if not source.is_file():
        raise ValueError(f"missing catalogue file: {source}")
    files = build(yaml.load(source.read_text(encoding="utf-8"), Loader=CatalogueLoader))
    if any(
        p.is_symlink() or (p.exists() and not p.is_dir())
        for p in (output, *output.parents)
    ):
        raise ValueError(f"unsafe output directory: {output}")
    with nullcontext() if dry else _writer_lock(output):
        changes = {}
        for name, content in files.items():
            target = output / name
            if target.is_symlink() or (
                target.exists() and (not target.is_file() or target.samefile(source))
            ):
                raise ValueError(f"unsafe output file: {target}")
            encoded = content.encode("utf-8")
            if not target.exists() or target.read_bytes() != encoded:
                changes[target] = encoded
        if changes and not dry:
            replace_together(changes, output)
    print("Would update" if dry else "Updated", len(changes), "files in", output)


def main(argv=None):
    parser = argparse.ArgumentParser(
        description=__doc__,
        epilog=f"Example:\n  {EXAMPLE}",
        formatter_class=argparse.RawDescriptionHelpFormatter,
    )
    parser.add_argument("catalogue", type=Path, help="path to catalogue.yml")
    parser.add_argument(
        "--output-dir", required=True, type=Path, help="destination for the three files"
    )
    parser.add_argument(
        "--dry", action="store_true", help="validate and report without writing"
    )
    args = parser.parse_args(argv)
    try:
        generate(args.catalogue, args.output_dir, args.dry)
    except (SchemaError, ValidationError) as exc:
        parser.error(f"{exc.json_path}: {exc.message}")
    except (
        OSError,
        ValueError,
        TypeError,
        yaml.YAMLError,
        RecursionError,
        ArithmeticError,
    ) as exc:
        parser.error(str(exc))


if __name__ == "__main__":
    main()
