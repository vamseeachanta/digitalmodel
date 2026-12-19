#!/usr/bin/env python
"""Deterministic generator for data/riser_database/ (#1245).

Reads the externalized seed spec (sources.yml: file lists, filename rules,
unit conversions, reference-table rows) and writes the five public CSVs plus
a provenance manifest. Regeneration is deterministic — stable sort, %g float
formatting, no timestamps — so ``git diff --exit-code data/riser_database``
after a rebuild verifies the committed tables match the seeds.

Run as a file (the workspace deny-list blocks ``python3 -c``):

    .venv/bin/python scripts/riser_database/build_tables.py
"""
from __future__ import annotations

import argparse
import csv
import hashlib
import io
import math
import re
import sys
from pathlib import Path

import yaml

REPO_ROOT = Path(__file__).resolve().parents[2]
SPEC_PATH = Path(__file__).with_name("sources.yml")
OUT_DIR = REPO_ROOT / "data" / "riser_database"
EXAMPLE_ROOT = Path("docs/domains/orcaflex/examples/modular")

CONFIG_COLUMNS = [
    "config_id",
    "riser_type",
    "source_path",
    "water_depth_m",
    "od_mm",
    "wt_mm",
    "material_grade",
    "analysis_kind",
    "notes",
]
CROSSWALK_COLUMNS = [
    "code_id",
    "family_key",
    "publisher",
    "section",
    "topic",
    "wiki_path",
    "registry_revision",
    "note",
]
STACKUP_COLUMNS = [
    "rsu_id",
    "topology_class",
    "stackup_type",
    "operation",
    "riser_od_in",
    "water_depth_band",
    "rig_ref",
    "wiki_path",
    "note",
]
RIG_COLUMNS = [
    "rig_ref",
    "rig_type",
    "n_tensioners",
    "tensioner_type",
    "tensioner_capacity_kips",
    "tensioner_capacity_basis",
    "tensioner_stroke_ft",
    "tj_stroke_ft",
    "n_tension_wires",
    "moonpool_length_ft",
    "moonpool_width_ft",
    "drill_floor_elev_ft",
    "conductor_moment_capacity_kn_m",
    "flexjoint_angle_rating_deg",
    "wed_rig_name",
    "wiki_path",
    "note",
]
#: The ONLY wiki_path the public stack-up/rig tables may carry (#1259 review:
#: per-source page slugs leak provenance; the registry page is the resolver).
REGISTRY_WIKI_PATH = "wikis/riser-projects/wiki/datasets/stackup-registry.md"
MATERIAL_COLUMNS = [
    "ref_id",
    "sn_curve_name",
    "environment",
    "scf_ref",
    "dff_ref",
    "code_id",
    "wiki_path",
    "note",
]


def _num(value) -> str:
    """Deterministic numeric cell: %g, empty when unknown (never guessed)."""
    return "" if value is None else f"{float(value):g}"


def _riser_input_row(rel: str, conv: dict) -> dict:
    doc = yaml.safe_load((REPO_ROOT / rel).read_text())
    geometry = doc.get("geometry") or {}
    material = doc.get("material") or {}
    analysis = doc.get("analysis") or {}
    kind = "statics" if analysis.get("run_statics") else ""
    if analysis.get("run_dynamics"):
        kind = (kind + "+dynamics").lstrip("+")
    od = material.get("outer_diameter")
    wt = material.get("wall_thickness")
    return {
        "config_id": Path(rel).stem,
        "riser_type": str(doc.get("riser_type", "")),
        "source_path": rel,
        "water_depth_m": _num(geometry.get("water_depth")),
        "od_mm": _num(None if od is None else od * conv["m_to_mm"]),
        "wt_mm": _num(None if wt is None else wt * conv["m_to_mm"]),
        "material_grade": str(material.get("grade", "")),
        "analysis_kind": kind,
        "notes": "seeded from the unified riser input schema examples",
    }


def _pipe_row(rel: str, rules: dict, conv: dict) -> dict:
    doc = yaml.safe_load((REPO_ROOT / rel).read_text())
    outer = doc.get("Outer_Pipe") or {}
    geometry = outer.get("Geometry") or {}
    material = outer.get("Material") or {}
    name = Path(rel).stem
    depth_match = re.search(rules["depth_token"], name)
    depth_m = (
        float(depth_match.group(1)) * conv["ft_to_m"] if depth_match else None
    )
    position = next(
        (t for t in rules["position_tokens"] if t.lower() in name.lower()), ""
    )
    od = geometry.get("Nominal_OD")
    wt = geometry.get("Design_WT")
    return {
        "config_id": name,
        "riser_type": "drilling" if position.lower() == "drilling" else "pipe_section",
        "source_path": rel,
        "water_depth_m": _num(depth_m),
        "od_mm": _num(None if od is None else od * conv["in_to_mm"]),
        "wt_mm": _num(None if wt is None else wt * conv["in_to_mm"]),
        "material_grade": str(material.get("Material_Grade", "")),
        "analysis_kind": f"pipe_design:{position.lower()}" if position else "pipe_design",
        "notes": "seeded from the pipe capacity configs",
    }


def _write_csv(path: Path, columns: list[str], rows: list[dict], outputs: dict) -> dict:
    with io.StringIO(newline="") as fh:
        writer = csv.DictWriter(fh, fieldnames=columns, lineterminator="\n")
        writer.writeheader()
        for row in rows:
            writer.writerow({col: str(row.get(col, "")) for col in columns})
        raw = fh.getvalue().encode("utf-8")
    outputs[path] = raw
    return {
        "file": path.name,
        "sha256": hashlib.sha256(raw).hexdigest(),
        "rows": len(rows),
    }


def _example_document(example: str) -> dict:
    root = (REPO_ROOT / EXAMPLE_ROOT).resolve()
    relative = Path(example)
    base = (root / relative).resolve()
    master = base / "master.yml"
    if (
        relative.is_absolute()
        or ".." in relative.parts
        or not root.is_relative_to(REPO_ROOT.resolve())
        or not base.is_relative_to(root)
        or not master.resolve().is_relative_to(base)
    ):
        raise ValueError("example escapes public modular examples")
    required = {f"includes/{name}.yml" for name in (
        "01_general", "03_environment", "05_line_types", "07_lines")}
    doc, seen = {}, set()
    for entry in yaml.safe_load(master.read_text()):
        rel = entry["includefile"]
        path = base / rel
        if Path(rel).is_absolute() or not path.resolve().is_relative_to(base):
            raise ValueError("include escapes selected example")
        if rel in seen:
            raise ValueError("duplicate include")
        seen.add(rel)
        if rel in required:
            part = yaml.safe_load(path.read_text())
            if doc.keys() & part.keys():
                raise ValueError("duplicate example section")
            doc.update(part)
    if not required <= seen:
        raise ValueError("missing example includes")
    return doc


def _named(values: list[dict], name: str) -> dict:
    matches = [value for value in values if value["Name"] == name]
    if len(matches) != 1:
        raise ValueError("selected name must occur exactly once")
    return matches[0]


def _positive(value) -> float:
    if (isinstance(value, bool) or not isinstance(value, (int, float))
            or not math.isfinite(value) or value <= 0):
        raise ValueError("dimension must be finite and positive")
    return value


def _public_example_row(selection: dict, conv: dict) -> dict:
    doc = _example_document(selection["example"])
    general, env = doc["General"], doc["Environment"]
    units = general["UnitsSystem"]
    if units == "SI" and general.get("LengthUnits", "m") == "m":
        scale = 1
    elif units == "User" and general.get("LengthUnits") == "ft":
        scale = conv["ft_to_m"]
    else:
        raise ValueError("unsupported example units")
    depth_field = selection.get("depth_field", "WaterDepth")
    if depth_field == "SeabedOriginDepth":
        if env.get("SeabedType") != "Flat" or env.get("SeabedSlope") != 0:
            raise ValueError("seabed origin depth requires a flat zero-slope seabed")
    elif depth_field != "WaterDepth":
        raise ValueError("unsupported depth field")
    depth = _positive(env.get(depth_field))
    line = _named(doc["Lines"], selection["line"])
    lt = _named(doc["LineTypes"], selection["bare_type"])
    if lt["Name"] not in {section[0] for section in line["LineType, Length, TargetSegmentLength"]}:
        raise ValueError("bare type absent from selected line")
    od, wall = _positive(lt["OD"]), None
    if lt["Category"] == "Homogeneous pipe":
        wall = _positive(od - _positive(lt["ID"])) * scale * conv["m_to_mm"] / 2
        dimensions = "cited OD and ID. Wall from (OD-ID)/2."
    elif lt["Category"] == "General":
        dimensions = "cited OD. General type wall not established."
    else:
        raise ValueError("unsupported line type category")
    return {
        "config_id": selection["config_id"], "riser_type": selection["riser_type"],
        "source_path": (EXAMPLE_ROOT / selection["example"] / "master.yml").as_posix(),
        "water_depth_m": _num(_positive(depth * scale)),
        "od_mm": _num(_positive(od * scale * conv["m_to_mm"])),
        "wt_mm": _num(wall),
        "material_grade": "", "analysis_kind": "orcaflex_public_example",
        "notes": f"Environment.{depth_field} (cited). Bare {lt['Name']} on {line['Name']}, {dimensions}",
    }


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--check", action="store_true", help="compare outputs without writing")
    args = parser.parse_args(argv)
    spec = yaml.safe_load(SPEC_PATH.read_text())
    conv = spec["unit_conversions"]
    rules = spec["filename_rules"]

    config_rows = [_riser_input_row(rel, conv) for rel in spec["riser_input_files"]]
    config_rows += [_pipe_row(rel, rules, conv) for rel in spec["config_pipe_files"]]
    # References to screening methods carry no inferred physical dimensions.
    config_rows += spec.get("reference_config_rows", [])
    config_rows += [_public_example_row(row, conv) for row in spec["public_example_configs"]]
    config_rows.sort(key=lambda r: r["config_id"])

    crosswalk_rows = sorted(spec["crosswalk_rows"], key=lambda r: r["code_id"])
    material_rows = sorted(spec["material_rows"], key=lambda r: r["ref_id"])
    stackup_rows = sorted(spec["stackup_rows"], key=lambda r: r["rsu_id"])
    rig_rows = sorted(spec["rig_rows"], key=lambda r: r["rig_ref"])
    for row in stackup_rows + rig_rows:
        row["wiki_path"] = REGISTRY_WIKI_PATH

    outputs = {}
    tables = {
        "config_catalog": _write_csv(
            OUT_DIR / "config_catalog.csv", CONFIG_COLUMNS, config_rows, outputs
        ),
        "standards_crosswalk": _write_csv(
            OUT_DIR / "standards_crosswalk.csv", CROSSWALK_COLUMNS, crosswalk_rows, outputs
        ),
        "material_sn_scf_dff": _write_csv(
            OUT_DIR / "material_sn_scf_dff.csv", MATERIAL_COLUMNS, material_rows, outputs
        ),
        "riser_stackup": _write_csv(
            OUT_DIR / "riser_stackup.csv", STACKUP_COLUMNS, stackup_rows, outputs
        ),
        "rig_riser_interface": _write_csv(
            OUT_DIR / "rig_riser_interface.csv", RIG_COLUMNS, rig_rows, outputs
        ),
    }
    manifest = {
        "generated_by": "scripts/riser_database/build_tables.py",
        "sources_spec": "scripts/riser_database/sources.yml",
        "route": "public",
        "issue": 1245,
        "tables": tables,
    }
    outputs[OUT_DIR / "manifest.yaml"] = yaml.safe_dump(
        manifest, sort_keys=True, default_flow_style=False).encode("utf-8")
    if args.check:
        stale = [path.name for path, raw in outputs.items() if not path.is_file() or path.read_bytes() != raw]
        if stale:
            print("stale outputs: " + ", ".join(stale), file=sys.stderr)
        return int(bool(stale))
    OUT_DIR.mkdir(parents=True, exist_ok=True)
    for path, raw in outputs.items():
        path.write_bytes(raw)
    for name, meta in tables.items():
        print(f"{name}: {meta['rows']} rows sha256={meta['sha256'][:12]}…")
    return 0


if __name__ == "__main__":
    sys.exit(main())
