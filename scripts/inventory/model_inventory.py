#!/usr/bin/env python
"""Catalog OrcaFlex/OrcaWave YAML models and Excel workbooks (issue #1757).

Outputs one JSON document with:
  * ``models``     - every YAML model under the model root: relative path,
                     category, size, SHA-256, header comments, top-level keys
  * ``workbooks``  - every Excel workbook under the given roots: relative path,
                     sheet names (read from the xlsx package, no openpyxl needed)
  * ``jumper_xref``- jumper models cross-referenced to jumper workbooks by
                     shared name tokens
  * ``summary``    - counts per category / workbook kind

Only paths relative to each given root are recorded, so the output holds no
machine-specific locations. Review before publishing inventories of private
trees.

Usage:
    python scripts/inventory/model_inventory.py \
        --models docs/domains/orcaflex --workbooks /path/to/mount -o inventory.json
"""
from __future__ import annotations

import argparse
import hashlib
import json
import re
import sys
import zipfile
from pathlib import Path
from xml.etree import ElementTree as ET

YML_SUFFIXES = {".yml", ".yaml"}
XLS_SUFFIXES = {".xlsx", ".xlsm"}
LEGACY_XLS_SUFFIXES = {".xls"}
SIM_SUFFIXES = {".sim"}
HEADER_LINES = 12
_KEY_RE = re.compile(r"^([A-Za-z_][\w ]*):(?:\s|$)")
_TOKEN_RE = re.compile(r"[a-z0-9]+")
_GENERIC_TOKENS = {
    "jumper", "model", "models", "xlsx", "xlsm", "yml", "yaml", "the", "and",
    "data", "input", "inputs", "rev", "copy", "final", "new", "old", "monolithic",
}
_NS = "{http://schemas.openxmlformats.org/spreadsheetml/2006/main}"


def _walk(root: Path, suffixes: set[str]):
    for p in sorted(root.rglob("*")):
        if p.is_file() and p.suffix.lower() in suffixes:
            yield p


def _rel(p: Path, root: Path) -> str:
    return p.relative_to(root).as_posix()


def _tokens(rel_path: str) -> set[str]:
    stem = rel_path.rsplit(".", 1)[0].lower()
    return {t for t in _TOKEN_RE.findall(stem)
            if len(t) > 2 and t not in _GENERIC_TOKENS and not t.isdigit()}


def parse_yml_header(text: str) -> dict:
    """Return header comments and top-level keys from YAML text (no parsing)."""
    comments: list[str] = []
    for line in text.splitlines()[:HEADER_LINES]:
        if line.startswith("#"):
            comments.append(line.lstrip("#").strip())
        elif line.strip() and line.strip() != "---":
            break
    keys: list[str] = []
    for line in text.splitlines():
        m = _KEY_RE.match(line)
        if m and m.group(1) not in keys:
            keys.append(m.group(1))
    return {"header": [c for c in comments if c], "top_level_keys": keys}


def catalog_models(root: Path) -> list[dict]:
    rows = []
    for p in _walk(root, YML_SUFFIXES):
        data = p.read_bytes()
        rel = _rel(p, root)
        parts = rel.split("/")
        row = {
            "path": rel,
            "category": parts[0] if len(parts) > 1 else "other",
            "bytes": len(data),
            "sha256": hashlib.sha256(data).hexdigest(),
        }
        row.update(parse_yml_header(data.decode("utf-8", errors="replace")))
        rows.append(row)
    return rows


def sheet_names(path: Path) -> list[str]:
    """Sheet names of an xlsx/xlsm via workbook.xml; raises on bad packages."""
    with zipfile.ZipFile(path) as z:
        tree = ET.fromstring(z.read("xl/workbook.xml"))
    return [s.get("name", "") for s in tree.iter(f"{_NS}sheet")]


def index_workbooks(root: Path) -> list[dict]:
    rows = []
    for p in _walk(root, XLS_SUFFIXES | LEGACY_XLS_SUFFIXES | SIM_SUFFIXES):
        rel = _rel(p, root)
        suffix = p.suffix.lower()
        row: dict = {"path": rel, "kind": suffix.lstrip("."), "bytes": p.stat().st_size}
        if suffix in XLS_SUFFIXES:
            try:
                row["sheets"] = sheet_names(p)
            except (zipfile.BadZipFile, KeyError, ET.ParseError, OSError) as exc:
                row["sheets"] = []
                row["error"] = type(exc).__name__
        rows.append(row)
    return rows


def jumper_xref(models: list[dict], workbooks: list[dict]) -> list[dict]:
    """Link jumper models to jumper workbooks sharing at least one name token."""
    jm = [m for m in models if "jumper" in m["path"].lower()]
    jw = [w for w in workbooks if "jumper" in w["path"].lower() and w["kind"].startswith("xls")]
    wtokens = [(w["path"], _tokens(w["path"])) for w in jw]
    out = []
    for m in jm:
        mt = _tokens(m["path"])
        matches = sorted(p for p, t in wtokens if mt & t)
        out.append({"model": m["path"], "workbooks": matches})
    return out


def build_inventory(model_root: Path | None, workbook_roots: list[Path]) -> dict:
    models = catalog_models(model_root) if model_root else []
    workbooks = []
    for r in workbook_roots:
        for w in index_workbooks(r):
            w["root"] = r.name
            workbooks.append(w)
    cats: dict[str, int] = {}
    for m in models:
        cats[m["category"]] = cats.get(m["category"], 0) + 1
    kinds: dict[str, int] = {}
    for w in workbooks:
        kinds[w["kind"]] = kinds.get(w["kind"], 0) + 1
    return {
        "summary": {
            "model_count": len(models),
            "models_by_category": dict(sorted(cats.items())),
            "workbook_files_by_kind": dict(sorted(kinds.items())),
        },
        "models": models,
        "workbooks": workbooks,
        "jumper_xref": jumper_xref(models, workbooks),
    }


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description=__doc__.split("\n")[0])
    ap.add_argument("--models", type=Path, help="root directory of YAML models")
    ap.add_argument("--workbooks", type=Path, action="append", default=[],
                    help="root to scan for Excel/.sim files (repeatable)")
    ap.add_argument("-o", "--output", type=Path, help="output JSON (default stdout)")
    args = ap.parse_args(argv)
    for r in ([args.models] if args.models else []) + args.workbooks:
        if not r.is_dir():
            print(f"error: not a directory: {r}", file=sys.stderr)
            return 2
    inv = build_inventory(args.models, args.workbooks)
    text = json.dumps(inv, indent=2, sort_keys=True) + "\n"
    if args.output:
        args.output.write_bytes(text.encode("utf-8"))
    else:
        sys.stdout.write(text)
    return 0


if __name__ == "__main__":
    sys.exit(main())
