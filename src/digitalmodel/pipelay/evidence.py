# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Byte-level evidence for issued screening, without physical qualification.

A test-only hash in a test file is not an issued manifest. This module persists
the received config and hashes both artefacts by reading the written files.
"""

import hashlib
import json
import re
import shutil
from importlib import metadata
from pathlib import Path
from tempfile import mkdtemp

from digitalmodel._output_paths import validate_output_paths

# Version of this local evidence contract, not an engineering criterion.
SCHEMA_VERSION = 1


def evidence_paths(summary_path: Path) -> tuple[Path, Path, Path]:
    """Return the summary, input-copy and manifest paths, refusing aliases.

    Distinct names are not distinct files: a hard link would let one write
    replace another file of the bundle. Callers that write the summary must
    call this before that write, not only through ``write_evidence_manifest``.
    """
    summary_path = Path(summary_path)
    input_path = summary_path.with_name(summary_path.name + ".input.json")
    manifest_path = summary_path.with_name(summary_path.name + ".manifest.json")
    validate_output_paths(summary_path, input_path, manifest_path)
    return summary_path, input_path, manifest_path


def write_evidence_manifest(summary_path: Path, input_bytes: bytes) -> Path:
    """Save received JSON bytes and bind their readback to the written summary.

    ``input_bytes`` is UTF-8 JSON with sorted keys and ``allow_nan=False``,
    captured before router mutates its argument. Package metadata supplies the
    tool revision (distribution version); no source revision is inferred.

    Accepted inputs: ``summary_path`` names an existing readable file;
    ``input_bytes`` is a bytes-like object (text, ``None`` and numbers raise
    ``TypeError`` from the write). Neither input is numeric, so no
    ``digitalmodel.common.validate`` check applies.

    Publication replaces the manifest, then the input, each by one atomic
    rename from a staging folder beside the summary. Nothing is rolled back
    and no writer deletes or restores a published file, so a failing writer
    cannot remove another writer's input (#8944 review round 4, point 1).
    The input is replaced last: if publication fails or is interrupted, the
    previous input stays at its own path and verification reports the
    mismatch (fails closed). Concurrent writers are not serialized; the last
    rename of each file wins and verification reports any mismatched pair.
    """
    # Rechecked here for direct callers that wrote the summary themselves.
    summary_path, input_path, manifest_path = evidence_paths(summary_path)
    # Only regular files (or absent paths) may be replaced. A directory at a
    # destination is refused before anything is moved, so its contents never
    # enter the temporary workspace that cleanup deletes.
    for destination in (input_path, manifest_path):
        if destination.exists() and not destination.is_file():
            raise IsADirectoryError(f"{destination.name} exists and is not a regular file")
    summary_digest = hashlib.sha256(summary_path.read_bytes()).hexdigest()
    try:
        tool_revision = metadata.version("digitalmodel")
    except metadata.PackageNotFoundError:
        tool_revision = "NOT_EVALUATED"
    directory = Path(mkdtemp(prefix=summary_path.name + ".staging-", dir=summary_path.parent))
    try:
        staged_input = directory / input_path.name
        staged_manifest = directory / manifest_path.name
        staged_input.write_bytes(input_bytes)
        manifest = {
            "schema_version": SCHEMA_VERSION,
            "hash_algorithm": "sha256",
            "tool_revision": tool_revision,
            "input": {
                "file": input_path.name,
                "sha256": hashlib.sha256(staged_input.read_bytes()).hexdigest(),
            },
            "output": {
                "file": summary_path.name,
                "sha256": summary_digest,
            },
        }
        staged_manifest.write_text(
            json.dumps(manifest, indent=2, sort_keys=True, allow_nan=False) + "\n",
            encoding="utf-8",
        )
        staged_manifest.replace(manifest_path)
        staged_input.replace(input_path)
    finally:
        shutil.rmtree(directory, ignore_errors=True)
    return manifest_path


def _failure(artefact: str, reason: str) -> dict:
    return {"artefact": artefact, "reason": reason}


def _unique_object(pairs: list) -> dict:
    result = {}
    for key, value in pairs:
        if key in result:
            raise ValueError("Duplicate manifest key")
        result[key] = value
    return result


def _validate_manifest(manifest: object, manifest_path: Path) -> str | None:
    if not isinstance(manifest, dict):
        return "invalid_schema"
    keys = {"schema_version", "hash_algorithm", "tool_revision", "input", "output"}
    if manifest.keys() - keys:
        return "unknown_keys"
    if manifest.keys() != keys:
        return "invalid_schema"
    if type(manifest["schema_version"]) is not int or manifest["schema_version"] != SCHEMA_VERSION:
        return "unsupported_schema_version"
    if manifest["hash_algorithm"] != "sha256":
        return "unsupported_hash_algorithm"
    if not isinstance(manifest["tool_revision"], str) or not manifest["tool_revision"]:
        return "invalid_schema"
    suffix = ".manifest.json"
    if not manifest_path.name.endswith(suffix):
        return "invalid_schema"
    output_name = manifest_path.name[:-len(suffix)]
    for name, filename in (("input", output_name + ".input.json"), ("output", output_name)):
        record = manifest[name]
        if not isinstance(record, dict):
            return "invalid_schema"
        if record.keys() - {"file", "sha256"}:
            return "unknown_keys"
        if record.keys() != {"file", "sha256"}:
            return "invalid_schema"
        # Only the expected siblings can be read; no manifest-directed traversal.
        if record["file"] != filename or not filename:
            return "invalid_schema"
        digest = record["sha256"]
        # SHA-256 encodes a 256-bit digest as 64 hexadecimal digits.
        if not isinstance(digest, str) or not re.fullmatch(r"[0-9a-f]{64}", digest):
            return "invalid_schema"
    return None


def verify_evidence_manifest(manifest_path: Path) -> dict:
    """Re-read issued artefacts, returning ``ok`` and structured failure reasons.

    Unknown fields, duplicate keys, unsupported contracts and malformed data
    fail closed. Missing/unreadable files and changed bytes identify the
    affected artefact. A test-only hash is not an issued manifest. This checks
    consistency against an unsigned manifest, not authenticity or physics.
    """
    manifest_path = Path(manifest_path)
    try:
        raw = manifest_path.read_bytes()
    except FileNotFoundError:
        return {"ok": False, "failures": [_failure("manifest", "missing_file")]}
    except OSError:
        return {"ok": False, "failures": [_failure("manifest", "unreadable_file")]}
    try:
        manifest = json.loads(raw, object_pairs_hook=_unique_object)
    except (ValueError, UnicodeError):
        return {"ok": False, "failures": [_failure("manifest", "invalid_json")]}
    reason = _validate_manifest(manifest, manifest_path)
    if reason:
        return {"ok": False, "failures": [_failure("manifest", reason)]}
    failures = []
    for name in ("input", "output"):
        record = manifest[name]
        try:
            data = (manifest_path.parent / record["file"]).read_bytes()
        except FileNotFoundError:
            failures.append(_failure(name, "missing_file"))
        except OSError:
            failures.append(_failure(name, "unreadable_file"))
        else:
            if hashlib.sha256(data).hexdigest() != record["sha256"]:
                failures.append(_failure(name, "digest_mismatch"))
    return {"ok": not failures, "failures": failures}
