# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Pre-run riser visual manifest contract (#1605, first slice).

Validates an allowlisted candidate manifest for a canonical stack-up view and
serializes it to canonical bytes with an external SHA-256 (no self-digest).
The candidate is always ``unreleased`` and ``publication_eligible: false``;
it names an eligibility-evidence digest but does not verify it. Post-run and
released manifests, rendering and producer authentication are later slices.
Errors name the field, never the offending value.
"""

from __future__ import annotations

import hashlib
import json
import re
from collections.abc import Mapping
from typing import Any

from .errors import ContractValidationError

MANIFEST_VERSION = "riser-visual-manifest/1"
CHECKPOINT = "pre_run"
VIEW_KIND = "canonical_stackup"
RELEASE_STATUS = "unreleased"
NOTICE = "not an HF release artifact"
MEDIA_TYPES = frozenset({"application/json", "text/csv"})
# Transport bounds for this first manifest, not engineering tolerances.
MAX_ARTIFACTS = 64
MAX_ARTIFACT_BYTES = 1024 * 1024

_DIGEST_FIELDS = (
    "case_sha256",
    "normalized_configuration_sha256",
    "generic_parameter_contract_sha256",
    "eligibility_evidence_sha256",
)
_FIXED_FIELDS = {
    "version": MANIFEST_VERSION,
    "checkpoint": CHECKPOINT,
    "view_kind": VIEW_KIND,
    "release_status": RELEASE_STATUS,
}
_TOP_FIELDS = frozenset(_FIXED_FIELDS) | frozenset(_DIGEST_FIELDS) | {"artifacts"}
_ARTIFACT_FIELDS = frozenset(
    {"artifact_id", "sha256", "media_type", "bytes", "source_envelope_sha256"}
)
_SHA256 = re.compile(r"[0-9a-f]{64}")
_ARTIFACT_ID = re.compile(r"[a-z0-9][a-z0-9_-]{0,63}")
_NAME = re.compile(r"[A-Za-z0-9_.-]{1,64}")


def _fail(message: str) -> None:
    raise ContractValidationError(message)


def _names(keys: Any) -> str:
    """Field names for diagnostics; anything not a short identifier is masked."""
    return ", ".join(sorted(
        k if isinstance(k, str) and _NAME.fullmatch(k) else "<non-identifier>"
        for k in keys))


def _check_fields(record: Mapping, allowed: frozenset, label: str) -> None:
    missing = allowed - set(record)
    if missing:
        _fail(f"{label} missing fields: {_names(missing)}")
    unknown = set(record) - allowed
    if unknown:
        _fail(f"{label} unknown fields: {_names(unknown)}")


def _digest(value: Any, field: str) -> str:
    if not isinstance(value, str) or not _SHA256.fullmatch(value):
        _fail(f"invalid {field}: expected 64 lowercase hex characters")
    return value


def _artifact(record: Any, index: int) -> dict[str, Any]:
    label = f"artifact[{index}]"
    if not isinstance(record, Mapping):
        _fail(f"{label} must be a mapping")
    _check_fields(record, _ARTIFACT_FIELDS, label)
    artifact_id = record["artifact_id"]
    if not isinstance(artifact_id, str) or not _ARTIFACT_ID.fullmatch(artifact_id):
        _fail(f"invalid {label} artifact_id: expected an opaque lowercase identifier")
    if record["media_type"] not in MEDIA_TYPES:
        _fail(f"invalid {label} media_type: expected one of {sorted(MEDIA_TYPES)}")
    size = record["bytes"]
    if (isinstance(size, bool) or not isinstance(size, int)
            or not 0 < size <= MAX_ARTIFACT_BYTES):
        _fail(f"invalid {label} bytes: expected an integer in 1..{MAX_ARTIFACT_BYTES}")
    return {
        "artifact_id": artifact_id,
        "sha256": _digest(record["sha256"], "sha256"),
        "media_type": record["media_type"],
        "bytes": size,
        "source_envelope_sha256": _digest(
            record["source_envelope_sha256"], "source_envelope_sha256"),
    }


def build_candidate_manifest(manifest: Mapping[str, Any]) -> tuple[bytes, str]:
    """Validate a pre-run candidate manifest; return (canonical bytes, SHA-256).

    Raises ContractValidationError, producing nothing, on any deviation.
    """
    if not isinstance(manifest, Mapping):
        _fail("manifest must be a mapping")
    _check_fields(manifest, _TOP_FIELDS, "manifest")
    for field, expected in _FIXED_FIELDS.items():
        if manifest[field] != expected:
            _fail(f"invalid {field}: only {expected!r} is supported in this slice")
    record: dict[str, Any] = dict(_FIXED_FIELDS)
    for field in _DIGEST_FIELDS:
        record[field] = _digest(manifest[field], field)

    artifacts = manifest["artifacts"]
    if not isinstance(artifacts, list):
        _fail("artifacts must be a list of artifact mappings")
    if not 1 <= len(artifacts) <= MAX_ARTIFACTS:
        _fail(f"artifacts must hold 1..{MAX_ARTIFACTS} records")
    entries = [_artifact(item, i) for i, item in enumerate(artifacts)]
    ids = [entry["artifact_id"] for entry in entries]
    if len(set(ids)) != len(ids):
        _fail("duplicate artifact_id in artifacts")
    record["artifacts"] = sorted(entries, key=lambda entry: entry["artifact_id"])
    record["publication_eligible"] = False
    record["notice"] = NOTICE

    text = json.dumps(record, sort_keys=True, separators=(",", ":"),
                      ensure_ascii=False, allow_nan=False)
    data = (text + "\n").encode("utf-8")
    return data, hashlib.sha256(data).hexdigest()
