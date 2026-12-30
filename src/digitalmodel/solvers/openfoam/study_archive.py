# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Archive record, retention rule and restore comparison for finished CFD studies (#4837).

``scripts/cfd/rerun_case.sh`` leaves one results folder per run (manifest,
summary, force history, ``results.tar.zst`` and, with ``--keep-final``,
``final.tar.zst``). This module adds what the life cycle lacked
(``docs/domains/cfd/cfd-programme-2026-12.md``, Table 9, step 9):

* :func:`index_row` builds one index row per finished run: case YAML, template
  hash, OpenFOAM build, machine class, partition hash, result summary, archive
  path and per-file checksums. :func:`append_row` appends it to a JSON Lines
  index and refuses a second row for the same study and run.
* :func:`retention_plan` applies the retention rule: inputs, logs and reduced
  data are kept; ``final.tar.zst`` (mesh and final fields) is kept only for a
  run marked as quoted; meshes are rebuilt from the inputs. A file the rule
  does not name is kept and reported, never deleted.
* :func:`verify_archive` recomputes every archived file's SHA-256 against the
  index row.
* :func:`compare_restore` compares a run rebuilt from its archive with the
  index row: mesh cell count by equality, the named main result within a run-
  to-run spread that the caller states with its source. No spread is assumed:
  the spread per case class has not been measured (issue #4832, item 3).

Hash definitions. File checksums are SHA-256 of the file bytes. The template
hash is SHA-256 of the ``template-md5.txt`` lines, each reduced to
``<md5>  <path>``, sorted by path and joined by newlines, so the order in which
``md5sum`` listed them does not change it. The archive checksum is SHA-256 of
the canonical JSON (sorted keys, no spaces) of the ``files`` mapping
``{name: {"bytes": n, "sha256": h}}``.

Standard library only, so it runs on any host that runs OpenFOAM; run it by
path (``python3 -I .../study_archive.py``) where digitalmodel is not installed.
"""

from __future__ import annotations

import argparse
from dataclasses import dataclass, field
from decimal import Decimal
from fractions import Fraction
from datetime import datetime, timezone
import hashlib
import json
import math
import os
from pathlib import Path
import re
import sys
from typing import Any, Iterable

try:
    from digitalmodel.infrastructure.analysis_criteria import Criterion, Quantity
except ImportError:  # run as a file from an uninstalled checkout (scripts/cfd/restore_case.sh)
    import importlib.util

    _CRITERIA = Path(__file__).resolve().parents[2] / "infrastructure" / "analysis_criteria.py"
    _SPEC = importlib.util.spec_from_file_location("_analysis_criteria", _CRITERIA)
    _MODULE = importlib.util.module_from_spec(_SPEC)
    sys.modules[_SPEC.name] = _MODULE
    _SPEC.loader.exec_module(_MODULE)
    Criterion, Quantity = _MODULE.Criterion, _MODULE.Quantity

__all__ = [
    "ARCHIVE_FILES",
    "INDEX_SCHEMA",
    "MACHINE_CLASSES",
    "RETENTION",
    "ArchiveError",
    "RestoreComparison",
    "RetentionAction",
    "append_row",
    "archive_checksum",
    "compare_restore",
    "find_row",
    "index_row",
    "read_index",
    "resolve_quantity",
    "retention_plan",
    "sha256_file",
    "template_sha256",
    "verify_archive",
]

INDEX_SCHEMA = "dm-cfd-study-index/1"
MANIFEST_SCHEMA = "dm-cfd-rerun-manifest/1"
#: Host classes of ``docs/domains/cfd/rerun-rules.md`` Table 2.
MACHINE_CLASSES = ("A", "B", "C", "D")
REQUIRED_FILES = ("manifest.json", "summary.json", "template-md5.txt", "results.tar.zst")
OPTIONAL_FILES = ("forces.csv.gz", "final.tar.zst", "decomposition-record.json")
ARCHIVE_FILES = REQUIRED_FILES + OPTIONAL_FILES

#: Retention rule: file name -> (class, kept). ``final.tar.zst`` is kept only
#: for a quoted run; every other named file is kept for every run.
RETENTION: dict[str, tuple[str, str]] = {
    "manifest.json": ("reduced data", "always"),
    "summary.json": ("reduced data", "always"),
    "forces.csv.gz": ("reduced data", "always"),
    "results.tar.zst": ("inputs and logs: system/, physical properties, log.*, postProcessing/", "always"),
    "template-md5.txt": ("inputs: template identity", "always"),
    "decomposition-record.json": ("inputs: partition record", "always"),
    "case.yaml": ("inputs: case definition", "always"),
    "final.tar.zst": ("mesh and final fields", "quoted runs only"),
}

_MD5_LINE = re.compile(r"^([0-9a-f]{32})\s+\*?(.+)$")
_RUN_NAME = re.compile(r"^[A-Za-z0-9][A-Za-z0-9._-]*$")


class ArchiveError(ValueError):
    """A run folder, index row or restore input is missing, malformed or inconsistent."""


# ---------------------------------------------------------------- hashes


def sha256_file(path: Path) -> str:
    h = hashlib.sha256()
    with Path(path).open("rb") as fh:
        for block in iter(lambda: fh.read(1 << 20), b""):
            h.update(block)
    return h.hexdigest()


def template_sha256(md5_text: str) -> tuple[str, int]:
    """Return the order-independent template hash and the number of listed files."""
    entries: dict[str, str] = {}
    for n, line in enumerate(md5_text.splitlines(), start=1):
        if not line.strip():
            continue
        m = _MD5_LINE.match(line.strip())
        if m is None:
            raise ArchiveError(f"template-md5.txt line {n} is not '<md5>  <path>': {line!r}")
        digest, path = m.group(1), m.group(2).strip()
        if path in entries and entries[path] != digest:
            raise ArchiveError(f"template-md5.txt lists {path} twice with different MD5")
        entries[path] = digest
    if not entries:
        raise ArchiveError("template-md5.txt lists no file")
    canon = "\n".join(f"{entries[p]}  {p}" for p in sorted(entries))
    return hashlib.sha256(canon.encode("utf-8")).hexdigest(), len(entries)


def archive_checksum(files: dict[str, dict[str, Any]]) -> str:
    canon = json.dumps(files, sort_keys=True, separators=(",", ":"))
    return hashlib.sha256(canon.encode("utf-8")).hexdigest()


# ---------------------------------------------------------------- index


def _load_json(path: Path) -> dict:
    try:
        data = json.loads(path.read_text(encoding="utf-8"))
    except (OSError, json.JSONDecodeError) as exc:
        raise ArchiveError(f"cannot read {path.name}: {exc}") from exc
    if not isinstance(data, dict):
        raise ArchiveError(f"{path.name} is not a JSON object")
    return data


def _result_summary(summary: dict) -> dict:
    """Keep the quotable numbers of summary.json: force window statistics, y+, final residuals."""
    forces = summary.get("forces", {})
    out: dict[str, Any] = {}
    if isinstance(forces, dict) and "components" in forces:
        out["forces"] = {
            "window": [forces.get("window_start"), forces.get("window_end")],
            "components": {
                name: {k: comp.get(k) for k in ("mean", "half_range_pct", "drift_pct")}
                for name, comp in forces["components"].items()
            },
        }
    else:
        out["forces"] = {"status": forces.get("status", "missing") if isinstance(forces, dict) else "missing"}
    out["yPlus"] = summary.get("yPlus", {"status": "missing"})
    res = summary.get("residuals", {})
    out["residuals_final"] = res.get("final") if isinstance(res, dict) and "final" in res else {
        "status": res.get("status", "missing") if isinstance(res, dict) else "missing"}
    return out


def index_row(
    run_dir: Path,
    *,
    study: str,
    machine_class: str,
    archive_root: Path,
    case_yaml: Path | None = None,
    quoted: bool = False,
    indexed_utc: str | None = None,
) -> dict:
    """Build the index row of one finished run folder written by ``rerun_case.sh``.

    ``archive_root`` is the store directory that archive paths are relative to;
    the run folder must lie under it. The host name in the manifest is not
    copied: the row names the machine class only.
    """
    run_dir = Path(run_dir).resolve()
    archive_root = Path(archive_root).resolve()
    try:
        rel = run_dir.relative_to(archive_root)
    except ValueError as exc:
        raise ArchiveError(f"run folder {run_dir} is not under the archive root {archive_root}") from exc
    if not _RUN_NAME.match(study):
        raise ArchiveError(f"study name {study!r} must be letters, digits, '.', '_' or '-'")
    if machine_class not in MACHINE_CLASSES:
        raise ArchiveError(f"machine class {machine_class!r} is not one of {', '.join(MACHINE_CLASSES)}")
    missing = [f for f in REQUIRED_FILES if not (run_dir / f).is_file()]
    if missing:
        raise ArchiveError(f"run folder lacks {', '.join(missing)}")
    manifest = _load_json(run_dir / "manifest.json")
    if manifest.get("schema") != MANIFEST_SCHEMA:
        raise ArchiveError(f"manifest schema {manifest.get('schema')!r}, expected {MANIFEST_SCHEMA}")
    if manifest.get("allrun_rc") != 0:
        raise ArchiveError(f"Allrun returned {manifest.get('allrun_rc')!r}; only finished runs are indexed")
    summary = _load_json(run_dir / "summary.json")
    tmpl_hash, tmpl_count = template_sha256((run_dir / "template-md5.txt").read_text(encoding="utf-8"))

    partition = {"status": "not recorded", "partition_sha256": None, "mesh_sha256": None}
    rec_path = run_dir / "decomposition-record.json"
    if rec_path.is_file():
        rec = _load_json(rec_path)
        partition = {"status": "recorded", "partition_sha256": rec.get("partition_sha256"),
                     "mesh_sha256": rec.get("mesh_sha256"), "method": rec.get("method")}

    case_entry: dict[str, Any] | None = None
    if case_yaml is not None:
        case_yaml = Path(case_yaml)
        if not case_yaml.is_file():
            raise ArchiveError(f"no case YAML {case_yaml}")
        case_entry = {"name": case_yaml.name, "sha256": sha256_file(case_yaml)}

    files = {
        name: {"bytes": (run_dir / name).stat().st_size, "sha256": sha256_file(run_dir / name)}
        for name in ARCHIVE_FILES if (run_dir / name).is_file()
    }
    if quoted and "final.tar.zst" not in files:
        raise ArchiveError("a quoted run must keep final.tar.zst; it is missing")
    of = manifest.get("openfoam", {}) or {}
    dec = manifest.get("decomposition", {}) or {}
    return {
        "schema": INDEX_SCHEMA,
        "indexed_utc": indexed_utc or datetime.now(timezone.utc).isoformat(timespec="seconds"),
        "study": study,
        "run": run_dir.name,
        "case_yaml": case_entry or {"status": "none: run from a case template"},
        "template": {"source": manifest.get("template"), "sha256": tmpl_hash, "files": tmpl_count},
        "openfoam": {"version": of.get("version"), "build": of.get("build"), "arch": of.get("arch")},
        "machine_class": machine_class,
        "decomposition": {"method": dec.get("method"), "ranks": dec.get("ranks"), **partition},
        "mesh_cells": manifest.get("mesh_cells"),
        "wall_s": (manifest.get("wall_s") or {}).get("allrun"),
        "result_summary": _result_summary(summary),
        "quoted": bool(quoted),
        "archive": {"path": rel.as_posix(), "files": files, "checksum": archive_checksum(files)},
    }


def read_index(index_path: Path) -> list[dict]:
    path = Path(index_path)
    if not path.exists():
        return []
    rows = []
    for n, line in enumerate(path.read_text(encoding="utf-8").splitlines(), start=1):
        if not line.strip():
            continue
        try:
            row = json.loads(line)
        except json.JSONDecodeError as exc:
            raise ArchiveError(f"{path.name} line {n} is not JSON: {exc}") from exc
        if row.get("schema") != INDEX_SCHEMA:
            raise ArchiveError(f"{path.name} line {n} has schema {row.get('schema')!r}")
        rows.append(row)
    return rows


def append_row(index_path: Path, row: dict) -> None:
    """Append one row; a second row for the same study and run is refused."""
    for old in read_index(index_path):
        if (old["study"], old["run"]) == (row["study"], row["run"]):
            raise ArchiveError(f"index already holds {row['study']}/{row['run']}; rows are never replaced")
    with Path(index_path).open("a", encoding="utf-8") as fh:
        fh.write(json.dumps(row, sort_keys=True, separators=(",", ":")) + "\n")


def find_row(rows: Iterable[dict], study: str, run: str) -> dict:
    for row in rows:
        if row["study"] == study and row["run"] == run:
            return row
    raise ArchiveError(f"index has no row {study}/{run}")


# ---------------------------------------------------------------- verification and retention


def verify_archive(row: dict, archive_root: Path) -> list[str]:
    """Return the problems found; an empty list means the archive matches its row.

    ``final.tar.zst`` absent from an unquoted run is the retention rule at work,
    not a problem.
    """
    run_dir = Path(archive_root) / row["archive"]["path"]
    files = row["archive"]["files"]
    problems = []
    if archive_checksum(files) != row["archive"]["checksum"]:
        problems.append("archive checksum does not match the row's file list")
    for name, meta in sorted(files.items()):
        path = run_dir / name
        if not path.is_file():
            if name == "final.tar.zst" and not row["quoted"]:
                continue
            problems.append(f"{name}: missing")
        elif sha256_file(path) != meta["sha256"]:
            problems.append(f"{name}: SHA-256 differs from the index")
    return problems


@dataclass(frozen=True)
class RetentionAction:
    path: str
    action: str  # "keep", "delete" or "keep: unclassified"
    reason: str


def retention_plan(rows: Iterable[dict], archive_root: Path) -> list[RetentionAction]:
    """Apply the retention rule to every indexed run folder; nothing is deleted here."""
    actions: list[RetentionAction] = []
    root = Path(archive_root)
    for row in rows:
        run_dir = root / row["archive"]["path"]
        if not run_dir.is_dir():
            actions.append(RetentionAction(row["archive"]["path"], "keep", "run folder missing"))
            continue
        for path in sorted(p for p in run_dir.iterdir()):
            rel = f"{row['archive']['path']}/{path.name}"
            rule = RETENTION.get(path.name)
            if rule is None or path.is_dir():
                actions.append(RetentionAction(rel, "keep: unclassified", "not named by the retention rule"))
            elif path.name == "final.tar.zst" and not row["quoted"]:
                indexed = row["archive"]["files"].get("final.tar.zst")
                if indexed is None or sha256_file(path) != indexed["sha256"]:
                    actions.append(RetentionAction(rel, "keep: unclassified",
                                                   "final fields differ from the indexed copy"))
                else:
                    actions.append(RetentionAction(rel, "delete", "final fields of a run that is not quoted"))
            else:
                actions.append(RetentionAction(rel, "keep", rule[0]))
    return actions


# ---------------------------------------------------------------- restore comparison


def resolve_quantity(result_summary: dict, quantity: str) -> float:
    """Read a dotted path such as ``forces.components.total_x.mean`` from a result summary."""
    node: Any = result_summary
    for part in quantity.split("."):
        if not isinstance(node, dict) or part not in node:
            raise ArchiveError(f"quantity {quantity!r} not found (stopped at {part!r})")
        node = node[part]
    if isinstance(node, bool) or not isinstance(node, (int, float)) or not math.isfinite(node):
        raise ArchiveError(f"quantity {quantity!r} is not a finite number: {node!r}")
    return float(node)


@dataclass
class RestoreComparison:
    agrees: bool
    checks: dict[str, Any] = field(default_factory=dict)
    reasons: list[str] = field(default_factory=list)

    def message(self) -> str:
        head = "restore agrees" if self.agrees else "restore does not agree"
        return head + "".join(f"\n  - {r}" for r in self.reasons)


def _exact(value: float) -> Decimal:
    """The shortest decimal text of a float, as the caller wrote it (10.3, not 10.30000000000000071...)."""
    return Decimal(repr(float(value)))


def compare_restore(
    row: dict,
    restored_run: Path,
    *,
    quantity: str,
    spread_pct: float,
    spread_source: str,
    machine_class: str,
    require_other_class: bool = True,
) -> RestoreComparison:
    """Compare a run rebuilt from the archive with its index row.

    Agreement needs: Allrun returned 0; the same OpenFOAM version and build
    string (rerun rule 2); the same mesh cell count (the mesh is rebuilt from
    the inputs, so the count is compared by equality); the main result within
    ``spread_pct`` of the archived value; and, unless ``require_other_class`` is
    false, a machine class other than the archived one (the issue's done-
    condition). Rank count and partition are reported, not required: a
    different machine class may need another rank count, which is one source
    of the run-to-run spread.
    """
    if not (isinstance(spread_pct, (int, float)) and math.isfinite(spread_pct) and spread_pct > 0):
        raise ArchiveError("the run-to-run spread must be a positive percentage")
    if not spread_source.strip():
        raise ArchiveError("state where the run-to-run spread comes from (--spread-source)")
    if machine_class not in MACHINE_CLASSES:
        raise ArchiveError(f"machine class {machine_class!r} is not one of {', '.join(MACHINE_CLASSES)}")
    restored_run = Path(restored_run)
    manifest = _load_json(restored_run / "manifest.json")
    summary = _result_summary(_load_json(restored_run / "summary.json"))
    archived_value = resolve_quantity(row["result_summary"], quantity)
    restored_value = resolve_quantity(summary, quantity)
    if archived_value == 0:
        raise ArchiveError(f"archived {quantity} is zero; a relative difference is undefined")
    # Shared relative_error on the written decimals: |restored - archived| / |archived|,
    # inclusive against the caller's spread as a fraction (spread_pct / 100).
    unit = f"unit of {quantity} in the result summary"
    criterion = Criterion(
        "relative_error",
        "<=",
        unit,
        Quantity(Fraction(_exact(spread_pct)) / 100, "1"),
        spread_source.strip(),
    )
    result = criterion.evaluate(
        Quantity(_exact(restored_value), unit), Quantity(_exact(archived_value), unit)
    )
    rel_pct = float(result.metric * 100)
    of = manifest.get("openfoam", {}) or {}
    dec = manifest.get("decomposition", {}) or {}
    checks = {
        "allrun_rc": manifest.get("allrun_rc"),
        "openfoam_version": [row["openfoam"]["version"], of.get("version")],
        "openfoam_build": [row["openfoam"]["build"], of.get("build")],
        "mesh_cells": [row["mesh_cells"], manifest.get("mesh_cells")],
        "machine_class": [row["machine_class"], machine_class],
        "ranks": [row["decomposition"]["ranks"], dec.get("ranks")],
        "partition_sha256": [row["decomposition"].get("partition_sha256"), None],
        "quantity": quantity,
        "archived": archived_value,
        "restored": restored_value,
        "difference_pct": rel_pct,
        "spread_pct": float(spread_pct),
        "spread_source": spread_source,
        "criterion": result.to_record(),
    }
    rec = restored_run / "decomposition-record.json"
    if rec.is_file():
        checks["partition_sha256"][1] = _load_json(rec).get("partition_sha256")
    reasons = []
    if manifest.get("allrun_rc") != 0:
        reasons.append(f"restored Allrun returned {manifest.get('allrun_rc')!r}")
    for key in ("openfoam_version", "openfoam_build", "mesh_cells"):
        a, b = checks[key]
        if a is None or a != b:
            reasons.append(f"{key}: archived {a!r}, restored {b!r}")
    if require_other_class and machine_class == row["machine_class"]:
        reasons.append(f"restored on the archived machine class {machine_class}; another class is required")
    if result.status != "PASS":
        reasons.append(f"{quantity}: {restored_value:.6g} against {archived_value:.6g}, "
                       f"{rel_pct:.3f} % > spread {spread_pct:g} % ({spread_source})")
    agrees = not reasons
    if agrees:
        reasons.append(f"{quantity}: {restored_value:.6g} against {archived_value:.6g}, "
                       f"{rel_pct:.3f} % <= spread {spread_pct:g} % ({spread_source}); "
                       f"mesh cells {manifest.get('mesh_cells')} equal")
    return RestoreComparison(agrees, checks, reasons)


# ---------------------------------------------------------------- CLI


def _cli(a: argparse.Namespace) -> int:
    if a.cmd == "index":
        row = index_row(a.run, study=a.study, machine_class=a.machine_class, archive_root=a.archive_root,
                        case_yaml=a.case_yaml, quoted=a.quoted)
        append_row(a.index, row)
        print(json.dumps(row, indent=1))
        return 0
    if a.cmd == "verify":
        rows = read_index(a.index)
        if a.study or a.run:
            if not (a.study and a.run):
                raise ArchiveError("give both --study and --run, or neither")
            rows = [find_row(rows, a.study, a.run)]
        bad = 0
        for row in rows:
            problems = verify_archive(row, a.archive_root)
            print(f"{row['study']}/{row['run']}: " + ("ok" if not problems else "; ".join(problems)))
            bad += bool(problems)
        return 1 if bad else 0
    if a.cmd == "retention":
        actions = retention_plan(read_index(a.index), a.archive_root)
        for act in actions:
            print(f"{act.action:20s} {act.path}  ({act.reason})")
        if a.apply:
            for act in actions:
                if act.action == "delete":
                    os.remove(Path(a.archive_root) / act.path)
            print(f"deleted {sum(x.action == 'delete' for x in actions)} file(s)")
        return 0
    row = find_row(read_index(a.index), a.study, a.run)
    result = compare_restore(row, a.restored, quantity=a.quantity, spread_pct=a.spread_pct,
                             spread_source=a.spread_source, machine_class=a.machine_class,
                             require_other_class=not a.same_class_ok)
    (Path(a.restored) / "restore-comparison.json").write_text(
        json.dumps({"agrees": result.agrees, "study": a.study, "run": a.run, **result.checks,
                    "reasons": result.reasons}, indent=1) + "\n", encoding="utf-8")
    print(result.message())
    return 0 if result.agrees else 1


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description="Archive index, retention and restore check for CFD studies (#4837).")
    sub = ap.add_subparsers(dest="cmd", required=True)
    ix = sub.add_parser("index", help="append the row of one finished run folder to the index")
    ix.add_argument("run", type=Path)
    ix.add_argument("--index", type=Path, required=True)
    ix.add_argument("--archive-root", type=Path, required=True)
    ix.add_argument("--study", required=True)
    ix.add_argument("--machine-class", required=True, choices=MACHINE_CLASSES)
    ix.add_argument("--case-yaml", type=Path)
    ix.add_argument("--quoted", action="store_true", help="the run's numbers are quoted: keep its final fields")
    for name, helptext in (("verify", "recompute every archived checksum (exit 1 on a mismatch)"),
                           ("retention", "list what the retention rule keeps and deletes")):
        p = sub.add_parser(name, help=helptext)
        p.add_argument("--index", type=Path, required=True)
        p.add_argument("--archive-root", type=Path, required=True)
        if name == "verify":
            p.add_argument("--study", help="verify one run only (with --run)")
            p.add_argument("--run")
        if name == "retention":
            p.add_argument("--apply", action="store_true", help="delete the files marked 'delete'")
    cmp_ = sub.add_parser("compare", help="compare a restored run with its index row (exit 0 when it agrees)")
    cmp_.add_argument("restored", type=Path)
    cmp_.add_argument("--index", type=Path, required=True)
    cmp_.add_argument("--study", required=True)
    cmp_.add_argument("--run", required=True)
    cmp_.add_argument("--machine-class", required=True, choices=MACHINE_CLASSES)
    cmp_.add_argument("--quantity", required=True, help="e.g. forces.components.total_x.mean")
    cmp_.add_argument("--spread-pct", type=float, required=True)
    cmp_.add_argument("--spread-source", required=True)
    cmp_.add_argument("--same-class-ok", action="store_true", help="do not require another machine class")
    a = ap.parse_args(argv)
    try:
        return _cli(a)
    except ArchiveError as exc:
        print(f"refused: {exc}", file=sys.stderr)
        return 2


if __name__ == "__main__":
    sys.exit(main())
