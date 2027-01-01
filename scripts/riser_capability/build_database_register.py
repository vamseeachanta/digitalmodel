"""Generate the input register for #3954; --check verifies committed bytes."""
from __future__ import annotations

import ast
import csv
import hashlib
import importlib.util
import inspect
import json
from functools import lru_cache
from pathlib import Path
import re
import sys

from jsonschema import Draft202012Validator, ValidationError
import pyarrow.parquet as parquet
import yaml

ROOT = Path(__file__).resolve().parents[2]
_spec = importlib.util.spec_from_file_location("register_inventory", Path(__file__).with_name("build_riser_inventory.py"))
inventory = importlib.util.module_from_spec(_spec)
_spec.loader.exec_module(inventory)
# Category, repository path, declared selector, count unit. Never store counts.
INPUTS = (
    ("Line pipe and tubulars", "data/line_pipe/data.json", "records", "records"),
    ("Line pipe and tubulars", "data/riser_database/config_catalog.csv", "", "rows"),
    ("Stack-ups and rig interface", "data/riser_database/riser_stackup.csv", "", "rows"),
    ("Stack-ups and rig interface", "data/riser_database/rig_riser_interface.csv", "", "rows"),
    ("Stack-ups and rig interface", "data/drilling_rigs/udw_rig_fleet_external.yml", "rigs", "rigs"),
    ("Stack-ups and rig interface", "data/drilling_rigs/udw_rig_fleet_external.yml", "contracts", "contracts"),
    ("Stack-ups and rig interface", "data/drilling_rigs/udw_rig_riser_systems.yml", "rigs", "rig riser systems"),
    ("Flexible pipe", "data/flexible_pipe/data.json", "records", "records"),
    ("Structural sections", "data/riser_database/structure_properties/data.json", "records", "records"),
    ("Buoyancy modules", "data/riser_buoyancy/data.json", "records", "records"),
    ("Coatings, insulation and vortex-induced vibration suppression", "data/riser_coatings/data.json", "records", "records"),
    ("Flex joints, stress joints and keel joints", "data/riser_joints/data.json", "records", "records"),
    ("Tensioners", "data/riser_tensioners/data.json", "records", "records"),
    ("Steel catenary risers", "data/scr_configurations/data.json", "records", "records"),
    ("Steel catenary risers", "data/scr_design_bases/data.json", "records", "published design bases"),
    ("Steel catenary risers", "data/scr_field_installations/data.json", "records", "named-field installations"),
    ("Steel lazy-wave risers", "data/steel_lazy_wave_risers/data.json", "records", "records"),
    ("Steel lazy-wave risers", "data/slwr_design_bases/data.json", "records", "published design bases"),
    ("Top-tensioned risers", "data/ttr_design_bases/data.json", "records", "published design bases"),
    ("Stack-ups and rig interface", "data/drilling_riser_stackups/data.json", "records", "records"),
    ("Landing strings and completion/workover strings", "data/landing_strings/data.json", "records", "records"),
    ("Landing strings and completion/workover strings", "data/landing_string_joints/data.json", "records",
     "joint records"),
    ("Pipelay installation", "data/pipelay_installation/data.json", "records", "records"),
    ("Pipeline free spans", "data/free_span/data.json", "records", "safety factor records"),
    ("Pipeline lateral buckling", "data/f110_friction_bounds/data.json", "records", "friction bound pairs"),
    ("Pipeline lateral buckling", "data/lateral_buckling/data.json", "records", "mode constant rows"),
    ("Rigid jumpers and spools", "data/rigid_jumpers/data.json", "records", "records"),
    ("Flexible jumpers", "data/flexible_jumpers/data.json", "records", "records"),
    ("Soil", "data/soil_stiffness/data.json", "records", "records"),
    ("Soil", "data/geotechnical/geotech_database.yaml", "parameters", "parameter rows"),
    ("Soil", "data/spudcan_penetration/data.json", "records", "records"),
    ("Soil", "data/scr_touchdown_soil/data.json", "records", "touchdown soil records"),
    ("Soil", "data/lateral_pile/data.json", "methods", "soil-reaction method rows"),
    ("Soil", "data/anchors/data.json", "methods", "anchor method rows"),
    ("Analysis inputs", "data/case_spec_examples/data.json", "examples", "case-spec examples"),
    ("Soil", "data/pipe_soil/data.json", "seabeds", "seabed profiles"),
    ("Soil", "data/regional_soil_profiles/data.json", "profiles", "soil profiles"),
    ("Pipeline on-bottom stability", "data/on_bottom_stability/data.json", "records", "records"),
    ("Pipeline on-bottom stability", "data/seabed_roughness/data.json", "records", "seabed roughness records"),
    ("Pipeline on-bottom stability", "data/f109_peak_load_coefficients/data.json", "records", "peak load coefficient rows"),
    ("Pipeline on-bottom stability", "data/f109_soil_friction/data.json", "records", "soil friction rows"),
    ("Pipeline on-bottom stability", "data/pipeline_weight_coats/data.json", "records", "assumed weight coats"),
    ("Soil", "data/mudmat_soil/data.json", "soils", "soil profiles"),
    ("Flexible riser configurations", "data/flexible_riser_configurations/data.json", "records",
     "configuration records"),
    ("Hybrid riser towers", "data/hybrid_riser_towers/data.json", "records", "riser tower records"),
    ("SLOR and buoyancy-supported risers", "data/slor_bsr_configurations/data.json", "records", "assumed configurations"),
    ("Soil", "data/pipe_soil_dynamic_stiffness/data.json", "records", "soil classes"),
    ("S-N, SCF, DFF", "data/fatigue/sn_curves.yaml", "curves", "curves"),
    ("S-N, SCF, DFF", "data/riser_database/material_sn_scf_dff.csv", "", "rows"),
    ("Vessel RAOs", "data/rao_database.parquet", "", "rows"),
    ("Metocean", "data/vessels/processed/metocean_criteria.csv", "", "rows"),
    ("Metocean", "data/environmental_load_cases/data.json", "rules", "load-case rule rows"),
    ("Metocean", "data/regional_metocean/data.json", "regions", "regions"),
    ("Metocean", "data/wave_scatter/data.json", "records", "buoy scatter diagrams"),
    ("Metocean", "data/seawater_properties/data.json", "records", "seawater property rows"),
    ("Metocean", "data/marine_growth/data.json", "records", "marine growth zones"),
    ("Standards crosswalk", "data/riser_database/standards_crosswalk.csv", "", "rows"),
    ("Vessels (drillship basis)", "data/vessels/processed/drillship_basis.json", "dimensions_m", "drillship dimension rows"),
    ("Vessels", "data/vessels/processed/crane_summary.csv", "", "rows"),
    ("Vessels", "data/vessels/processed/particulars.csv", "", "rows"),
    ("Vessels", "data/vessels/processed/rao_datasets.csv", "", "rows"),
    ("Vessels", "data/floating_hosts/data.json", "records", "floating host records"),
    ("Floating wind platforms", "data/floating_wind_platforms/data.json", "records", "records"),
    ("Subsea structures for lifting and installation", "data/subsea_lift_structures/data.json", "records",
     "structure records"),
    ("Umbilicals and dynamic power cables", "data/umbilicals/data.json", "line_types", "umbilical line types"),
    ("Umbilicals and dynamic power cables", "data/umbilicals/data.json", "configurations", "umbilical configurations"),
    ("Umbilicals and dynamic power cables", "data/dynamic_cables/data.json", "records", "dynamic array cables"),
    ("Metocean", "data/vessels/raw/support__metocean.json", "records", "metocean records"),
    *(("Vessels", f"data/vessels/raw/{name}.json", "records", "vessel records") for name in (
        "floating__particulars", "floating__rao", "install__crane_deck", "install__particulars",
        "install__rao", "support__particulars", "tanker__particulars", "tanker__rao")),
    *(("Vessels", f"data/vessels/sources/{name}.json", "sources", "source entries")
      for name in ("floating", "install", "support", "tanker")),
    ("Line pipe and tubulars", "src/digitalmodel/materials/line_pipe.py", "NPS_OD_IN", "NPS outside-diameter entries"),
    ("Line pipe and tubulars", "src/digitalmodel/materials/line_pipe.py", "SCHEDULE_WT_IN",
     "NPS-schedule wall-thickness entries"),
    ("Line pipe and tubulars", "src/digitalmodel/materials/line_pipe.py", "UNSCHEDULED_WT_IN",
     "NPS and wall pairs without a schedule"),
    ("S-N, SCF, DFF", "src/digitalmodel/fatigue/c203_sn_tables.py", "BILINEAR", "S-N classes (air, seawater with CP)"),
    ("S-N, SCF, DFF", "src/digitalmodel/fatigue/c203_sn_tables.py", "FREE_CORROSION", "S-N classes (free corrosion)"),
    ("S-N, SCF, DFF", "src/digitalmodel/fatigue/fatg.py", "FATG_SN_CURVES", "S-N curves"),
)
# Rule lists counted by the "rules" selector of data/environmental_load_cases (#7288).
LOAD_CASE_RULES = ("return_period_rules", "combination_rules", "direction_count_rules",
                   "associated_return_period_rules", "alignment_rules", "dominant_effect_candidate_rules")
GEOTECH_DATABASE = "data/geotechnical/geotech_database.yaml"
# Category, directory, count unit, member suffixes excluded by name. One direct member is one file.
LIBRARIES = (
    ("Line pipe and tubulars", "config/pipe/", "pipe configuration files", (".bat",)),
    ("OrcaFlex line types", "docs/domains/orcaflex/library/line_types/", "type-definition files", ()),
    ("OrcaFlex buoy types", "docs/domains/orcaflex/library/buoy_types/", "type-definition files", ()),
)
# Every file under data/vessels/ is a counted input or one of these documentation files.
VESSEL_ROOT = "data/vessels/"
VESSEL_METADATA = ("data/vessels/COVERAGE.md", "data/vessels/README.md", "data/vessels/SCHEMA.yaml",
                   "data/vessels/SOURCES_INVENTORY.md", "data/vessels/processed/PROVENANCE_REPORT.md")
# Every public module-level literal table in these sources is counted in INPUTS or listed here.
CODE_ROOTS = ("src/digitalmodel/fatigue/", "src/digitalmodel/materials/line_pipe.py")
NON_CATALOGUE = {
    "src/digitalmodel/fatigue/c203_editions.py": ("DNV_RP_C203_SN_TABLES",),
    "src/digitalmodel/fatigue/c203_sn_tables.py": ("LATER_EDITION_REPORTED",),
    "src/digitalmodel/fatigue/counting_contract.py": (
        "CONTRACT_EXACT", "CONTRACT_SIGNALS", "COUNTING_SCAN_PACKAGES", "CROSS_CHECK_PATHS"),
    "src/digitalmodel/fatigue/crack_growth.py": ("BS7910_LAWS",),
    "src/digitalmodel/fatigue/fatlas_benchmark.py": (
        "DATASET_CITATIONS", "EXCLUDED_DATASETS", "GUSSET_CHECK_LENGTH_MM", "WELD_GROUPS"),
    "src/digitalmodel/fatigue/fatlas_growth_multiaxial.py": ("DATASETS", "GROWTH_CASES", "STEEL_FAMILIES"),
    "src/digitalmodel/fatigue/fatg.py": ("FATG_BLOCK_FACTORS", "FATG_DIRECTION_FACTOR_PRESETS", "FATG_SPREADING_MATRIX"),
    "src/digitalmodel/fatigue/fatigue_margin.py": ("METHOD_REFERENCES_MARGIN", "METHOD_REFERENCES_RAINFLOW"),
}
FATIGUE_ROOT = "src/digitalmodel/fatigue"
# Only the checkout's trusted implementations may be executed, even for a copied input tree.
FATIGUE_SOURCES = (
    "sn_library", "sn_curves", "c203_sn_tables", "c203_editions", "weld_classification",
    "scf_library", "_scf_details", "design_fatigue_factor",
)
OUTPUT = "docs/domains/risers/riser-input-database-register"
STANDARD = re.compile(r"\b(?:API|ASME|DNV|ISO|BS|ABS)[- ](?:(?:RP|Spec|TR|STD) +)?[A-Z0-9][\w.-]*\w")


def input_file(root: Path, relative: str) -> Path:
    path = root / relative
    if not path.resolve().is_relative_to(root.resolve()):
        raise ValueError(f"{relative}: path resolves outside the repository")
    if not path.is_file():
        raise ValueError(f"{relative}: required input is missing")
    return path


@lru_cache(maxsize=32)
def _parse_yaml(text: str) -> dict:
    """Read-only documents. Key by contents so edits and copied inputs work."""
    return yaml.safe_load(text)


SOURCE_DEFINITION_FIELDS = ("publisher", "title", "locator")


def _source_definition(value) -> bool:
    """True only for a mapping whose publisher, title and locator are non-blank text.

    Refuses None, NaN, numbers, dates, lists, bare strings and blank fields: none of
    them says where a method comes from.
    """
    return isinstance(value, dict) and all(
        isinstance(value.get(field), str) and value[field].strip() for field in SOURCE_DEFINITION_FIELDS
    )


def read_json(root: Path, relative: str) -> dict:
    return json.loads(input_file(root, relative).read_text(encoding="utf-8"))


def array(value, name: str) -> list:
    if not isinstance(value, list):
        raise ValueError(f"{name} must be an array")
    return value


def _local_item(schema: dict, item: dict) -> dict:
    """Follow one local ``#/$defs/<name>`` reference; refuse any other."""
    reference = item.get("$ref")
    if reference is None:
        return item
    prefix = "#/$defs/"
    if not (isinstance(reference, str) and reference.startswith(prefix)):
        raise ValueError(f"records items $ref {reference!r} is not a local #/$defs reference")
    return schema["$defs"][reference[len(prefix):]]


def record_fields(schema: dict) -> dict:
    """Record properties, inline or behind one local ``#/$defs/<name>`` reference.

    A ``oneOf`` over row kinds (#7289) gives the union of every kind's
    properties, each kind inline or behind a local reference.
    """
    item = _local_item(schema, schema["properties"]["records"]["items"])
    if "oneOf" in item:
        fields = {}
        for kind in array(item["oneOf"], "records items oneOf"):
            fields.update(_local_item(schema, kind)["properties"])
        return fields
    return item["properties"]


def _citation_ids(node) -> set:
    """Every citation_id in a nested catalogue entry."""
    if isinstance(node, dict):
        found = {node["citation_id"]} if "citation_id" in node else set()
        return found.union(*map(_citation_ids, node.values()))
    if isinstance(node, list):
        return set().union(*map(_citation_ids, node))
    return set()


def count_input(root: Path, relative: str, selector: str) -> tuple[int, str, str]:
    """Return computed count, detected provenance mechanism and population."""
    path = input_file(root, relative)
    provenance, records = "none", None
    if path.suffix == ".csv":
        count = inventory.record_count(path)
        with path.open(encoding="utf-8", newline="") as stream:
            fields = next(csv.reader(stream))
        provenance = ", ".join(k for k in ("source_path", "wiki_path", "code_id", "n_citations", "registry_revision",
                                           "primary_url") if k in fields) or "none"
    elif path.suffix == ".py":
        count, provenance = literal_table(root, relative, selector)
    elif selector in ("records", "sources") and path.name != "data.json":
        entries = array(read_json(root, relative)[selector], selector)
        for entry in entries:
            if not isinstance(entry, dict):
                raise ValueError(f"{selector} entry must be a mapping")
            if selector == "records":
                for citation in array(entry.get("citations", []), "citations"):
                    if not ((isinstance(citation, dict) and citation)
                            or (isinstance(citation, str) and citation.strip())):
                        raise ValueError("citation must be a non-empty mapping or string")
        records = entries if selector == "records" else None
        count = len(entries)
        key = "citations" if selector == "records" else "url"
        cited = sum(1 for entry in entries if entry.get(key))
        if cited:
            provenance = f"{key} on {cited} of {count} entries"
    elif selector == "records":
        data = read_json(root, relative)
        if not isinstance(data, dict) or "records" not in data:
            raise ValueError(f"{relative}: has no records array")
        records = array(data["records"], selector)
        schema = read_json(root, str(Path(relative).with_name("schema.json")))
        sources = _parse_yaml(input_file(root, str(Path(relative).with_name("sources.yml"))).read_text(encoding="utf-8"))
        # An empty file loads as None; a list or scalar root has no citations key.
        if not isinstance(sources, dict):
            raise ValueError(f"{relative}: sources.yml must be a mapping")
        fields = record_fields(schema)
        if "citation_id" in fields and "citations" in sources:
            citations = sources["citations"]
            if not isinstance(citations, (dict, list)):
                raise ValueError(f"{relative}: sources.yml citations must be a mapping or a list")
            keys = set(citations) if isinstance(citations, dict) else {c.get("id") for c in citations if isinstance(c, dict)}
            # Accepted domain: every row is a mapping whose citation_id is a str key of sources.yml (exact match).
            # A null, missing, NaN, boolean, numeric, list or other non-str citation_id, or a non-mapping row, is refused.
            for index, row in enumerate(records):
                name = row.get("id", f"record {index}") if isinstance(row, dict) else f"record {index}"
                if not isinstance(row, dict) or not isinstance(row.get("citation_id"), str):
                    raise ValueError(f"{relative}: {name} has no citation_id")
                if row["citation_id"] not in keys:
                    raise ValueError(f"{relative}: {name} citation_id {row['citation_id']!r} is not in sources.yml")
            provenance = "citation_id per row resolved in sources.yml"
        elif "citation_ids" in fields:
            citations = sources.get("citations")
            if isinstance(citations, dict):
                keys = {key for key, source in citations.items() if isinstance(source, dict)}
            elif isinstance(citations, list):
                keys = {c["id"] for c in citations if isinstance(c, dict) and isinstance(c.get("id"), str)}
            else:
                raise ValueError(f"{relative}: citation_ids need a citations mapping or list in sources.yml")
            # Accepted domain: every row is a mapping whose citation_ids is a non-empty list of unique,
            # non-blank str keys of sources.yml (exact match). A null, missing, NaN, boolean, numeric, str or
            # mapping citation_ids, an entry that is not a str or is blank, or a non-mapping row, is refused.
            for index, row in enumerate(records):
                if not isinstance(row, dict):
                    raise ValueError(f"{relative}: record {index} must be a mapping with citation_ids")
                name = row.get("id", f"record {index}")
                ids = row.get("citation_ids")
                if not ids:
                    raise ValueError(f"{relative}: {name} has no citation_ids")
                if (not isinstance(ids, list) or not all(isinstance(key, str) and key.strip() for key in ids)
                        or len(set(ids)) != len(ids)):
                    raise ValueError(f"{relative}: {name} citation_ids must be a list of unique non-blank strings")
                unresolved = sorted(set(ids) - keys)
                if unresolved:
                    raise ValueError(f"{relative}: {name} citation_ids {unresolved} are not in sources.yml")
            provenance = "citation_ids per row resolved in sources.yml"
        # Preserve the row-specific citation errors before checking catalogue shape.
        count = inventory.record_count(path)
    elif selector == "rules":
        data = read_json(root, relative)
        records = [row for key in LOAD_CASE_RULES for row in array(data[key], key)]
        count = len(records)
        sources = _parse_yaml(input_file(root, str(Path(relative).with_name("sources.yml"))).read_text(encoding="utf-8"))
        if not isinstance(sources, dict) or not isinstance(sources.get("citations"), dict):
            raise ValueError(f"{relative}: sources.yml citations must be a mapping")
        schema = read_json(root, str(Path(relative).with_name("schema.json")))
        citation = Draft202012Validator({"$defs": schema["$defs"], "$ref": "#/$defs/citation"})
        for row in records:
            key = row.get("citation_id")
            if not isinstance(key, str) or not citation.is_valid(sources["citations"].get(key)):
                raise ValueError(f"{relative}: {row['id']} citation_id {key!r} has no valid citation in sources.yml")
        provenance = "citation_id per row resolved in sources.yml"
    elif selector == "regions":
        records = array(read_json(root, relative)[selector], selector)
        count = len(records)
        sources = _parse_yaml(input_file(root, str(Path(relative).with_name("sources.yml"))).read_text(encoding="utf-8"))
        for row in records:
            if "citation_id" not in row:
                raise ValueError(f"{relative}: {row['id']} has no citation_id")
            unresolved = sorted(_citation_ids(row) - set(sources["sources"]))
            if unresolved:
                raise ValueError(f"{relative}: {row['id']} citation ids {unresolved} are not in sources.yml")
        provenance = "citation_id per region and nested entry resolved in sources.yml"
    elif selector in ("line_types", "configurations"):
        records = array(read_json(root, relative)[selector], selector)
        count = len(records)
        sources = _parse_yaml(input_file(root, str(Path(relative).with_name("sources.yml"))).read_text(encoding="utf-8"))
        for row in records:
            if row["citation_id"] not in sources["citations"]:
                raise ValueError(f"{relative}: {row['id']} citation_id {row['citation_id']!r} is not in sources.yml")
        provenance = "citation_id per row resolved in sources.yml"
    elif selector == "methods":
        data = read_json(root, relative)
        schema = read_json(root, str(Path(relative).with_name("schema.json")))
        try:
            Draft202012Validator(schema).validate(data)
        except ValidationError as error:
            raise ValueError(f"{relative}: {error.json_path} failed {error.validator} validation") from error
        records = data["methods"]
        count = len(records)
        sources = _parse_yaml(input_file(root, str(Path(relative).with_name("sources.yml"))).read_text(encoding="utf-8"))
        if not isinstance(sources, dict) or not isinstance(sources.get("sources"), dict):
            raise ValueError(f"{relative}: sources.yml sources must be a mapping")
        known = sources["sources"]
        provenance = "source_ids per row resolved in sources.yml"
        seen = set()
        for row in records:
            mid = row["id"]
            if mid in seen:
                raise ValueError(f"{relative}: duplicate method id {mid}")
            seen.add(mid)
            if "source_ids" in row:
                unresolved = sorted(sid for sid in row["source_ids"] if not _source_definition(known.get(sid)))
                if unresolved:
                    raise ValueError(f"{relative}: {mid} source ids {unresolved} are missing or empty in sources.yml")
                continue
            # Anchors (#7320) have a single source and a locator keyed by method id.
            provenance = "source_id and locator per cited row resolved in sources.yml"
            sid = row["source_id"]
            if sid is None and row["status"] == "not established":
                continue
            if not sid or not sid.strip():
                raise ValueError(f"{relative}: {mid} has no source but is {row['status']!r}")
            source = known.get(sid)
            if not isinstance(source, dict):
                raise ValueError(f"{relative}: {mid} source_id {sid!r} is missing or invalid in sources.yml")
            locators = source.get("locators")
            if not isinstance(locators, dict) or not row["locator"].strip() or locators.get(mid) != row["locator"]:
                raise ValueError(f"{relative}: sources.yml {sid} has no matching locator for {mid}")
    elif selector == "examples":
        records = array(read_json(root, relative)[selector], selector)
        count = len(records)
        sources = _parse_yaml(input_file(root, str(Path(relative).with_name("sources.yml"))).read_text(encoding="utf-8"))
        for row in records:
            cited = row["value_sources"]
            if not cited:
                raise ValueError(f"{relative}: {row['id']} has no cited values")
            unresolved = sorted({ref["source_id"] for ref in cited.values()} - set(sources["sources"]))
            if unresolved:
                raise ValueError(f"{relative}: {row['id']} source ids {unresolved} are not in sources.yml")
        provenance = "source_id per cited value resolved in sources.yml"
    elif selector in ("seabeds", "profiles"):
        records = array(read_json(root, relative)[selector], selector)
        count = len(records)
        sources = _parse_yaml(input_file(root, str(Path(relative).with_name("sources.yml"))).read_text(encoding="utf-8"))
        located = {pid for source in sources["sources"].values() for pid in source["locators"]}
        for row in records:
            unresolved = sorted(set(row["parameters"].values()) - located)
            if unresolved:
                raise ValueError(f"{relative}: {row['id']} parameter ids {unresolved} have no locator in sources.yml")
        provenance = "parameter ids per row resolved to locators in sources.yml"
    elif selector == "soils":
        # Each profile parameter names a row of the geotechnical database, which carries the source.
        soils = array(read_json(root, relative)[selector], selector)
        count = len(soils)
        database = _parse_yaml(input_file(root, GEOTECH_DATABASE).read_text(encoding="utf-8"))
        row_ids = {row["row_id"] for row in array(database["parameters"], "parameters")}
        for soil in soils:
            missing = sorted(set(soil["parameters"].values()) - row_ids)
            if missing:
                raise ValueError(f"{relative}: {soil['id']} names rows absent from {GEOTECH_DATABASE}: {missing}")
        if count and all(soil["parameters"] for soil in soils):
            provenance = f"row_id per parameter resolved in {GEOTECH_DATABASE}"
    elif selector == "dimensions_m":
        data = read_json(root, relative)
        count = len(array(data[selector], selector))
        width = len(array(data["columns"], "columns"))
        for row in data[selector]:
            array(row, "dimension row")
            if len(row) != width:
                raise ValueError(f"{relative}: row width {len(row)} differs from columns width {width}")
        if count != data["row_count"]:
            raise ValueError(f"{relative}: computed count {count} differs from declared row_count {data['row_count']}")
        if all(k in data.get("source", {}) for k in ("repository", "file", "revision", "sha256")):
            provenance = "source block (repository, file, revision, SHA-256)"
    elif path.suffix == ".parquet":
        manifest = read_json(root, "data/rao_database.manifest.json")
        for field, actual in (("database_bytes", path.stat().st_size),
                              ("database_sha256", hashlib.sha256(path.read_bytes()).hexdigest())):
            if manifest[field] != actual:
                raise ValueError(f"{relative}: manifest {field} mismatch")
        count = parquet.read_metadata(path).num_rows
        if any(entry.get("sources") for entry in manifest["entries"]):
            provenance = "sources in rao_database.manifest.json entries"
    else:
        data = _parse_yaml(path.read_text(encoding="utf-8"))
        if selector == "curves":
            count = sum(len(s.get("curves", {})) for s in data["standards"].values())
            count += len(data["standards"]["DNV"]["multislope"])
            if data.get("metadata", {}).get("source"):
                provenance = "file-level metadata.source only"
        else:
            selected = array(data[selector], selector)
            count = len(selected)
            provenance = ", ".join(k for k in ("source_id", "locator", "source_keys") if any(k in r for r in selected)) or "none"
            if selector == "rigs" and data.get("sources"):
                provenance = "file-level sources list"
                if any("source_key" in row for row in selected):
                    # Per-rig keys (#7293): each must name an entry of the file's own sources list.
                    keys = {source.get("key") for source in array(data["sources"], "sources")}
                    for row in selected:
                        if row.get("source_key") not in keys:
                            raise ValueError(f"{relative}: rig {row.get('rig')!r} source_key "
                                             f"{row.get('source_key')!r} is not in the sources list")
                    provenance = "source_key per rig resolved in the file's sources list"
    status = inventory.population(count).split(" ", 1)[0]
    if records and all(row.get("status") == "synthetic" for row in records):
        status = "seeded"
    return count, provenance, status


@lru_cache(maxsize=64)
def _parse_source(text: str) -> tuple[dict[str, ast.expr], str]:
    """Public module-level dict, list, tuple and set literals; the code is never imported."""
    tables = {}
    tree = ast.parse(text)
    for node in tree.body:
        targets = node.targets if isinstance(node, ast.Assign) else [node.target] if isinstance(node, ast.AnnAssign) else []
        for target in targets:
            if (isinstance(target, ast.Name) and not target.id.startswith("_")
                    and isinstance(node.value, (ast.Dict, ast.List, ast.Tuple, ast.Set))):
                tables[target.id] = node.value
    return tables, ast.get_docstring(tree) or ""


def _source(root: Path, relative: str) -> tuple[dict[str, ast.expr], str]:
    # Resolve the path on every call, even on a cache hit.
    return _parse_source(input_file(root, relative).read_text(encoding="utf-8"))


def literal_table(root: Path, relative: str, name: str) -> tuple[int, str]:
    """Count one literal table; a mapping of mappings counts its inner entries."""
    tables, docstring = _source(root, relative)
    table = tables.get(name)
    if table is None:
        raise ValueError(f"{relative}: {name} is not a module-level literal table")
    for node in ast.walk(table):
        if isinstance(node, ast.Dict):
            keys = set()
            for key in node.keys:
                if not isinstance(key, ast.Constant):
                    raise ValueError(f"{relative}: {name} dictionary key must be constant")
                if key.value in keys:
                    raise ValueError(f"{relative}: {name} duplicate dictionary key")
                keys.add(key.value)
    items = table.values if isinstance(table, ast.Dict) else table.elts
    if name == "UNSCHEDULED_WT_IN":
        if not isinstance(table, ast.Dict) or not all(isinstance(item, ast.Tuple) for item in items):
            raise ValueError(f"{relative}: {name} requires a tuple of walls per NPS")
        return sum(len(item.elts) for item in items), "ENIPROM and Southwest Pipe Services (line-pipe-walls.md)"
    if isinstance(table, ast.Dict) and items and all(isinstance(item, ast.Dict) for item in items):
        count = sum(len(item.keys) for item in items)
    else:
        count = len(items)
    cited = sorted(set(STANDARD.findall(docstring)))
    return count, "module docstring cites " + ", ".join(cited) if cited else "none"


def check_roots(root: Path) -> None:
    """Stop when a file or code table under a covered root has no counting rule."""
    counted = {relative for _, relative, _, _ in INPUTS}
    folder = root / VESSEL_ROOT
    for path in sorted(p for p in folder.rglob("*") if p.is_file()) if folder.is_dir() else ():
        name = path.relative_to(root).as_posix()
        if name not in counted and name not in VESSEL_METADATA:
            raise ValueError(f"{name}: unclassified file under {VESSEL_ROOT}")
    declared = {(relative, selector) for _, relative, selector, _ in INPUTS if relative.endswith(".py")}
    for code_root in CODE_ROOTS:
        base = root / code_root
        if not base.resolve().is_relative_to(root.resolve()):
            raise ValueError(f"{code_root}: path resolves outside the repository")
        if not code_root.endswith("/"):
            members = [input_file(root, code_root)]
        elif base.is_dir():
            members = sorted(base.iterdir(), key=lambda p: p.name)
        else:
            raise ValueError(f"{code_root}: required source directory is missing")
        for member in members:
            name = member.relative_to(root).as_posix()
            if member.is_dir() and member.name in ("docs", "basis", "__pycache__"):
                continue
            if member.suffix != ".py" or not member.is_file():
                raise ValueError(f"{name}: unclassified member of {code_root}")
            tables, _ = _source(root, name)
            for table in tables:
                if (name, table) not in declared and table not in NON_CATALOGUE.get(name, ()):
                    raise ValueError(f"{name}: unclassified literal table {table}")


def library_rows(root: Path) -> list[dict]:
    """Count direct type-definition files; detect labels without evaluating YAML."""
    label = re.compile(
        r"^\s*(?:#\s*)?[\"']?((?:sources?|citations?|provenance)"
        r"(?:[_ -](?:ids?|keys?|references?))?)[\"']?\s*:\s*\S", re.I | re.M)
    rows = []
    for category, relative, unit, excluded in LIBRARIES:
        folder = root / relative
        if not folder.resolve().is_relative_to(root.resolve()):
            raise ValueError(f"{relative}: path resolves outside the repository")
        if not folder.is_dir():
            raise ValueError(f"{relative}: required library directory is missing")
        members = sorted(folder.iterdir(), key=lambda p: p.name)  # Ordinal order on every platform.
        if not members:
            raise ValueError(f"{relative}: library directory is empty")
        library = []
        for member in members:
            name = member.relative_to(root).as_posix()
            path = input_file(root, name)
            if path.suffix in excluded:
                continue
            if path.suffix != ".yml":
                raise ValueError(f"{name}: unexpected library member; expected direct .yml file")
            mechanisms = sorted({m.group(1).lower() for m in label.finditer(path.read_text(encoding="utf-8"))})
            library.append(dict(category=category, path=name, format="yml", selector="",
                                count=1, unit=unit, provenance=", ".join(mechanisms) or "none",
                                status="populated", issue=None))
        if relative == "config/pipe/":
            mechanisms = sorted({row["provenance"] for row in library if row["provenance"] != "none"})
            rows.append(dict(category=category, path=relative, format="yml", selector="",
                             count=len(library), unit=unit, provenance=", ".join(mechanisms) or "none",
                             status="populated" if library else "empty", issue=None))
        else:
            rows.extend(library)
    return rows


def fatigue_rows(root: Path) -> list[dict]:
    """Count runtime catalogues separately from their underlying literal tables."""
    fatigue = importlib.import_module("digitalmodel.fatigue")

    for name in FATIGUE_SOURCES:
        relative = f"{FATIGUE_ROOT}/{name}.py"
        source = input_file(root, relative)
        loaded = Path(getattr(fatigue, name).__file__).resolve()
        if loaded != ROOT / relative or source.read_bytes() != loaded.read_bytes():
            raise ValueError(f"{relative}: runtime source differs from register input")

    def row(module, selector, count, unit, provenance):
        return dict(category="S-N, SCF, DFF", path=f"{FATIGUE_ROOT}/{module}.py", format="py",
                    selector=selector, count=count, unit=unit, provenance=provenance,
                    status=inventory.population(count).split(" ", 1)[0], issue=None)

    curves = fatigue.sn_library.get_catalog().curves
    if len({curve.curve_id for curve in curves}) != len(curves):
        raise ValueError("sn_library.py: duplicate curve_id")
    cited = sum(bool((curve.source or "").strip()) for curve in curves)
    rows = [
        row("sn_library", "get_catalog", len(curves), "S-N curve records",
            f"source on {cited} of {len(curves)} records" if cited else "none"),
        row("sn_curves", "DNV_CURVES", len(fatigue.sn_curves.DNV_CURVES),
            "air curve keys", "derived from c203_sn_tables.BILINEAR"),
        row("weld_classification", "list_dnv_detail_categories",
            len(fatigue.weld_classification.list_dnv_detail_categories()),
            "weld detail labels", "function docstring cites DNV-RP-C203"),
        row("design_fatigue_factor", "DFFCategory", len(fatigue.design_fatigue_factor.DFFCategory),
            "DFF categories (no default factors)", "caller supplies a Citation for each selected factor"),
    ]
    # Split by defining module so re-exported plate functions are counted once.
    for module, prefix, provenance in (
        ("scf_library", "efthymiou_", "module references and equation docstrings"),
        ("_scf_details", "scf_", "function docstrings and AssumedSCF assumptions"),
    ):
        functions = inspect.getmembers(getattr(fatigue, module), inspect.isfunction)
        count = sum(name.startswith(prefix) and fn.__module__ == f"digitalmodel.fatigue.{module}"
                    for name, fn in functions)
        rows.append(row(module, prefix + "*", count, "SCF equations", provenance))
    return rows


def build_register(root: Path = ROOT) -> dict:
    check_roots(root)
    rows = []
    for category, relative, selector, unit in INPUTS:
        try:
            count, provenance, status = count_input(root, relative, selector)
        except (KeyError, TypeError, ValueError) as error:
            raise ValueError(f"{relative}: {error}") from error
        rows.append(dict(category=category, path=relative, format=Path(relative).suffix[1:],
                         selector=selector, count=count, unit=unit, provenance=provenance, status=status, issue=None))
    rows.extend(fatigue_rows(root))
    rows.extend(library_rows(root))
    source = input_file(root, "data/riser_capability/riser_types.yml")
    for absent in _parse_yaml(source.read_text(encoding="utf-8"))["absent_database_categories"]:
        rows.append(dict(category=absent["category"], path=None, format=None, selector=None,
                         count=None, unit=None, provenance="none", status="absent", issue=absent["issue"]))
    return {"not_yet_counted": [], "rows": rows}


def render(register: dict) -> dict[str, bytes]:
    lines = ["# Riser input-database register", "",
             "#3954: single-file inputs, `config/pipe/`, `data/vessels/`, the line-type and buoy-type libraries",
             "and the code catalogues in `src/digitalmodel/fatigue/` and `src/digitalmodel/materials/line_pipe.py`.", "",
             "Generated by `scripts/riser_capability/build_database_register.py`; counts are recomputed.",
             "Population only: engineering qualification, standards verification and source redistribution rights",
             "are not established. Empty means zero records; seeded means all catalogue rows are synthetic;",
             "populated means nonzero records otherwise. Absent categories come from the capability inventory.", "",
             "Library rows count one direct `.yml` member as one type-definition file; YAML models and includes",
             "are not evaluated. Library population states file presence only; model validity and engineering",
             "suitability are not established. Provenance labels are detected without copying source values.", "",
             "Literal rows count the entries of a public module-level literal table, read with `ast` without",
             "importing the module; a mapping of mappings counts its inner entries. Schedule counts include",
             "designation keys, including STD/XS/XXS designation keys; these can alias numbered schedules.",
             "The pipe configuration directory has one aggregate row; member filenames are omitted.",
             "Walls without a schedule count once per NPS and thickness in the [supplier comparison](../materials/line-pipe-walls.md).",
             "The fatigue package builds its S-N catalogue at runtime. Counts include unconfirmed curves.",
             "The air keys and weld labels overlap the source tables. Do not sum these rows.",
             "SCF counts cover Efthymiou and detail equations, excluding short-chord correction helpers.",
             "DFF categories require caller-supplied values and citations. No default factors are implied.", "",
             "## Revision history", "",
             "| Revision | Date | What changed and why |", "| --- | --- | --- |",
             "| 1 | 2026-11-16 | Count the line-type and buoy-type library members to expose remaining input coverage. |",
             "| 2 | 2026-12-05 | Count `config/pipe/`, `data/vessels/` and the fatigue and line-pipe code tables to close the remaining scope. |",
             "| 3 | 2026-12-12 | Aggregate pipe filenames, validate records and literal keys, correct metocean units and retain deferred catalogues. |",
             "| 4 | 2026-12-14 | Count the new coatings and joints catalogues to distinguish empty records from missing catalogues. |",
             "| 5 | 2026-12-20 | Count line-pipe walls without a schedule separately from named schedules. |",
             "| 6 | 2026-12-22 | Distinguish runtime curves, weld labels, SCF equations and DFF categories. |",
             "| 7 | 2026-12-25 | Count the SCR and drilling-riser stack-up catalogues (#7289, #7293); read record fields behind a local schema reference. |",
             "| 8 | 2026-12-25 | Count the floating wind platform catalogue (#7307). |",
             "| 9 | 2026-12-25 | Count the spudcan penetration catalogue (#7321) under Soil. |",
             "| 10 | 2026-12-25 | Count the landing-string catalogue (#7294). |",
             "| 11 | 2026-12-25 | Count the pipelay installation catalogue (#7300). |",
             "| 12 | 2026-12-25 | Count the DNV-RP-F105 (2006) free-span safety factors (#7298). |",
             "| 13 | 2026-12-25 | Count the environmental load-case rules (#7288) under Metocean; resolve each citation_id in sources.yml. |",
             "| 14 | 2026-12-25 | Count the lateral pile p-y method catalogue (#7317) under Soil; resolve each source id in sources.yml. |",
             "| 15 | 2026-12-25 | Count the solver-neutral case-spec examples (#7287) under Analysis inputs; resolve the source id of each cited value in sources.yml. |",
             "| 16 | 2026-12-25 | Count the regional metocean catalogue (#7309) under Metocean; resolve every region and nested citation_id in sources.yml. |",
             "| 17 | 2026-12-25 | Count the umbilical line types and configurations (#7296); resolve each citation_id in sources.yml. |",
             "| 18 | 2026-12-25 | Count the subsea lift-structure catalogue (#7305); resolve each citation_id of a records row in sources.yml. Recount the regional metocean regions (8 after #7617). |",
             "| 19 | 2026-12-25 | Count the buoy-record wave scatter catalogue (#7313) under Metocean; resolve each citation_id of a records row in sources.yml. |",
             "| 20 | 2026-12-25 | Count the DNV-OS-E301 (2010) associated return-period and alignment rules (#7288) in the load-case row (12 rule rows); resolve each citation_id in sources.yml. |",
             "| 21 | 2026-12-25 | Count the SCR touchdown soil catalogue (#7289) under Soil; read record fields of a schema that holds one of several row kinds (oneOf). |",
             "| 22 | 2026-12-25 | Recount the published SCR design bases (#7289): 4 after the SI paper row (Ogbeifun et al. 2021, Table 2). |",
             "| 23 | 2026-12-25 | Count the DNV-OS-E301 (2010) A206 dominant-effect candidates (#7288) in the load-case row (16 rule rows). |",
             "| 24 | 2026-12-26 | Count the floating host catalogue (#7304) under Vessels; resolve each citation_ids entry in sources.yml. |",
             "| 25 | 2026-12-26 | Count the pipe-soil seabed profiles (#7322) under Soil; resolve each parameter id to a source locator. |",
             "| 26 | 2026-12-26 | Count the regional soil profiles (#7315) under Soil. |",
             "| 27 | 2026-12-26 | Count the on-bottom stability safety-factor catalogue (#7297). |",
             "| 28 | 2026-12-26 | Count the steel lazy-wave riser catalogue (#7290). |",
             "| 29 | 2026-12-26 | Count the mudmat soil profiles (#7319) under Soil; resolve each parameter row in the geotechnical database. |",
             "| 30 | 2026-12-26 | Recount the regional metocean regions (9 after the Campos Basin platform wind, #7310). |",
             "| 31 | 2026-12-26 | Recount the regional metocean regions (10 after the PIL100 current profile, #7311). |",
             "| 32 | 2026-12-26 | Count the rigid jumper and spool family templates (#7301). |",
             "| 33 | 2026-12-26 | Count the ITTC 7.5-02-01-03 (2011) Table 3 standard seawater rows (#7314) under Metocean. |",
             "| 34 | 2026-12-26 | Count the DNV-RP-C205 (2010) Sec. 6.7.4.2 marine growth zones (#7314) under Metocean. |",
             "| 35 | 2026-12-26 | Count the flexible riser configuration catalogue (#7291); resolve each record citation_id in sources.yml. |",
             "| 36 | 2026-12-26 | Recount the spudcan penetration catalogue (5 after Hossain et al. 2019 Sites 4 and 5, #7321). |",
             "| 37 | 2026-12-26 | Count the flexible jumper catalogue (#7302): three selected jumper records from OrcaFlex A03. |",
             "| 38 | 2026-12-26 | Count the anchor holding-capacity method rows (#7320) under Soil; resolve each established source_id. |",
             "| 39 | 2026-12-26 | Recount the SLWR design bases (6 after the Ogbeifun et al. 2021 FPSO rows at 1500 m, #7290). |",
             "| 40 | 2026-12-26 | Count the marine riser and tensioner rows of the nine cited drillships (#7293); resolve each source_key in the file's sources list. |",
             "| 41 | 2026-12-26 | Count the Hobbs (1984) Table 1 lateral buckling mode constants (#7299); resolve each citation_id in sources.yml. |",
             "| 42 | 2026-12-26 | Count the published top-tensioned riser design bases (#7292); resolve each record citation_id in sources.yml. |",
             "| 43 | 2026-12-26 | Count the DNV-RP-F105 (2006) Sec. 7 pipe-soil stiffness classes (#7315) under Soil. |",
             "| 44 | 2026-12-26 | Check each cited anchor method locator against sources.yml (#7320). |",
             "| 45 | 2026-12-26 | Include the assumed SLOR and buoyancy-supported riser examples (#7295). |",
             "| 46 | 2026-12-26 | Count the three Task 49 dynamic array cable designs (#7296). |",
             "| 47 | 2026-12-26 | Recount the five flexible jumpers after adding A03 Product N In and Product S In (#7302). |", "",
             "Table 1. Register revision history.", "",
             "| Category | Path | Format | Count | Unit | Status | Provenance mechanism | Open issue |",
             "| --- | --- | --- | --- | --- | --- | --- | --- |"]
    for row in register["rows"]:
        issue = f"[#{row['issue']}](https://github.com/vamseeachanta/digitalmodel/issues/{row['issue']})" if row["issue"] else "none"
        cells = [row["category"], f"`{row['path']}`" if row["path"] else "none", row["format"] or "-",
                 str(row["count"]) if row["count"] is not None else "-", row["unit"] or "-",
                 row["status"], row["provenance"], issue]
        lines.append("| " + " | ".join(cells) + " |")
    lines += ["", "Table 2. Computed counts and detected provenance mechanisms for the covered inputs.", "",
              "`data/drilling_rigs/README.md` is excluded as metadata.",
              "Documentation under `data/vessels/` is excluded: " + ", ".join(f"`{p}`" for p in VESSEL_METADATA) + ".",
              "Launch scripts in `config/pipe/` (`.bat`) and the `docs/` and `basis/` folders of `src/digitalmodel/fatigue/` (documentation pages) are excluded.",
              "Code tables that are not S-N, SCF or DFF records are excluded: "
              + "; ".join(f"`{p}` " + ", ".join(f"`{n}`" for n in names) for p, names in NON_CATALOGUE.items()) + ".",
              "Any other file or literal table under a covered root stops generation.", "",
              "## Uncounted catalogues", ""]
    lines += [f"- `{path}`" for path in register["not_yet_counted"]] or ["None."]
    lines += ["", "## Reproduce", "", "```bash", "export MPLCONFIGDIR=$(mktemp -d)",
              "PYTHONPATH=src uv run python scripts/riser_capability/build_database_register.py",
              "PYTHONPATH=src uv run python scripts/riser_capability/build_database_register.py --check",
              'PYTHONPATH=src uv run python -m pytest tests/riser_capability/test_database_register.py -q -m "not solver"',
              "```", "", "## Run-it-yourself prompt", "",
              "Regenerate the register, independently recount its covered inputs, and run the commands above.",
              "Report population without an engineering qualification claim.", ""]
    encoded = ['{', '"not_yet_counted": ' + json.dumps(register["not_yet_counted"]) + ',', '"rows": [']
    encoded += [json.dumps(row, sort_keys=True, separators=(",", ":")) + ("," if i < len(register["rows"])-1 else "")
                for i, row in enumerate(register["rows"])]
    encoded += ["]", "}", ""]
    return {OUTPUT + ".md": "\n".join(lines).encode(), OUTPUT + ".json": "\n".join(encoded).encode()}


def main(argv: list[str], root: Path = ROOT) -> int:
    outputs = render(build_register(root))  # Validate every input before replacing outputs.
    for name in outputs:
        path = root / name
        if not path.resolve().is_relative_to(root.resolve()):
            raise ValueError(f"{name}: path resolves outside the repository")
        if path.is_symlink() or (path.exists() and path.stat().st_nlink > 1):
            raise ValueError(f"{name}: refusing linked register output")
    if "--check" in argv:
        stale = [name for name, content in outputs.items() if not (root / name).is_file() or (root / name).read_bytes() != content]
        for name in stale:
            sys.stderr.write(f"{name}: out of date\n")
        return int(bool(stale))
    for name, content in outputs.items():
        path = root / name
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_bytes(content)
    return 0


if __name__ == "__main__":
    raise SystemExit(main(sys.argv[1:]))
