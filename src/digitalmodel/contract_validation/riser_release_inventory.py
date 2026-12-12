# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Candidate byte inventory for the riser public release (#1614, first slice).

The inventory binds the 17 configs of the v3 parent contract to the SHA-256
of the validated composed parent contract. The file layout is a decision of
this slice: one ``<config>/train.parquet`` per config plus ``README.md``.
It is a pure, in-memory function of caller-supplied ``(key, bytes)`` pairs: no path is opened and nothing is
published.

A matching inventory proves only that the supplied bytes match. It is not a
release, a Parquet schema check, an authenticated result join, a source-rights
or leak clearance, or a public eligibility verdict; those are later slices.
"""

from __future__ import annotations

import hashlib
import json
import re
from collections.abc import Mapping, Sequence
from typing import Any

from .errors import ContractValidationError
from .riser_contract_rules import EXPECTED_CONFIGS

INVENTORY_SCHEMA = "riser-release-inventory/1"
INVENTORY_STATUS = "candidate_only"
CARD_KEY = "README.md"
SPLIT = "train"
EXPECTED_KEYS = frozenset(
    [f"{config}/{SPLIT}.parquet" for config in EXPECTED_CONFIGS] + [CARD_KEY]
)
_SHA256 = re.compile(r"[0-9a-f]{64}")
_TOP_FIELDS = {"files", "parent_contract_sha256", "schema", "status"}
_ENTRY_FIELDS = {"bytes", "key", "sha256"}


def _digest(value: Any, label: str) -> str:
    if not isinstance(value, str) or not _SHA256.fullmatch(value):
        raise ContractValidationError(f"{label} must be 64 lowercase hex characters")
    return value


def _artifact_map(artifacts: Sequence[tuple[str, bytes]]) -> dict[str, bytes]:
    """Check the supplied pairs against the fixed layout, duplicates first."""
    if isinstance(artifacts, (Mapping, str, bytes)) or not isinstance(artifacts, Sequence):
        raise ContractValidationError("artifacts must be a sequence of (key, bytes) pairs")
    seen: dict[str, bytes] = {}
    for pair in artifacts:
        if not isinstance(pair, tuple) or len(pair) != 2:
            raise ContractValidationError("each artifact must be a (key, bytes) pair")
        key, data = pair
        if not isinstance(key, str):
            raise ContractValidationError("artifact key must be a string")
        if key in seen:
            raise ContractValidationError(f"duplicate artifact key: {key!r}")
        if type(data) is not bytes:
            raise ContractValidationError(f"artifact content must be bytes: {key!r}")
        seen[key] = data
    _check_key_set(set(seen), "artifact")
    return seen


def _check_key_set(keys: set[str], label: str) -> None:
    unexpected = sorted(keys - EXPECTED_KEYS)
    if unexpected:
        raise ContractValidationError(f"unexpected {label} keys: {unexpected!r}")
    missing = sorted(EXPECTED_KEYS - keys)
    if missing:
        raise ContractValidationError(f"missing {label} keys: {missing!r}")


def _canonical(record: dict[str, Any]) -> bytes:
    text = json.dumps(record, sort_keys=True, separators=(",", ":"),
                      ensure_ascii=False, allow_nan=False)
    return (text + "\n").encode("utf-8")


def build_inventory(artifacts: Sequence[tuple[str, bytes]],
                    parent_contract_sha256: str) -> bytes:
    """Return the canonical candidate inventory bytes for the exact file set."""
    parent = _digest(parent_contract_sha256, "parent_contract_sha256")
    files = _artifact_map(artifacts)
    entries = [
        {"bytes": len(data), "key": key, "sha256": hashlib.sha256(data).hexdigest()}
        for key, data in sorted(files.items())
    ]
    return _canonical({
        "files": entries,
        "parent_contract_sha256": parent,
        "schema": INVENTORY_SCHEMA,
        "status": INVENTORY_STATUS,
    })


def inventory_sha256(inventory: bytes) -> str:
    """SHA-256 of the exact inventory bytes (kept outside the inventory)."""
    if type(inventory) is not bytes:
        raise ContractValidationError("inventory must be bytes")
    return hashlib.sha256(inventory).hexdigest()


def _unique_object(pairs: list[tuple[str, Any]]) -> dict[str, Any]:
    record: dict[str, Any] = {}
    for key, value in pairs:
        if key in record:
            raise ContractValidationError(f"duplicate inventory field: {key!r}")
        record[key] = value
    return record


def _reject_constant(token: str) -> Any:
    raise ContractValidationError(f"non-finite number in inventory: {token}")


def _parse_inventory(inventory: bytes) -> dict[str, Any]:
    if type(inventory) is not bytes:
        raise ContractValidationError("inventory must be bytes")
    try:
        record = json.loads(inventory.decode("utf-8"), object_pairs_hook=_unique_object,
                            parse_constant=_reject_constant)
        canonical = _canonical(record)
    except (UnicodeDecodeError, ValueError, RecursionError) as exc:
        if isinstance(exc, ContractValidationError):
            raise
        raise ContractValidationError(f"unreadable inventory: {exc}") from exc
    if not isinstance(record, dict):
        raise ContractValidationError("inventory root must be an object")
    if canonical != inventory:
        raise ContractValidationError("inventory bytes are not canonical")
    return record


def verify_inventory(inventory: bytes, artifacts: Sequence[tuple[str, bytes]],
                     parent_contract_sha256: str) -> str:
    """Check supplied bytes against an inventory; return ``"bytes_match"``.

    Every structural field, key, byte length and SHA-256 is checked
    independently of the builder. The result never means release-ready.
    """
    parent = _digest(parent_contract_sha256, "parent_contract_sha256")
    record = _parse_inventory(inventory)
    if set(record) != _TOP_FIELDS:
        raise ContractValidationError(f"inventory fields must be {sorted(_TOP_FIELDS)}")
    if record["schema"] != INVENTORY_SCHEMA:
        raise ContractValidationError(f"unknown inventory schema: {record['schema']!r}")
    if record["status"] != INVENTORY_STATUS:
        raise ContractValidationError(f"inventory status must be {INVENTORY_STATUS!r}")
    if _digest(record["parent_contract_sha256"], "inventory parent_contract_sha256") != parent:
        raise ContractValidationError("inventory parent contract digest does not match")

    entries = record["files"]
    if not isinstance(entries, list):
        raise ContractValidationError("inventory files must be a list")
    keys: list[str] = []
    for entry in entries:
        if not isinstance(entry, dict) or set(entry) != _ENTRY_FIELDS:
            raise ContractValidationError(f"inventory entry fields must be {sorted(_ENTRY_FIELDS)}")
        if not isinstance(entry["key"], str):
            raise ContractValidationError("inventory entry key must be a string")
        keys.append(entry["key"])
    if len(set(keys)) != len(keys):
        raise ContractValidationError("duplicate inventory entry key")
    _check_key_set(set(keys), "inventory")
    if keys != sorted(keys):
        raise ContractValidationError("inventory entries are not sorted by key")

    supplied = _artifact_map(artifacts)
    for entry in entries:
        key, size = entry["key"], entry["bytes"]
        if isinstance(size, bool) or not isinstance(size, int) or size < 0:
            raise ContractValidationError(f"inventory size is not a byte count: {key!r}")
        expected = _digest(entry["sha256"], f"inventory sha256 for {key!r}")
        data = supplied[key]
        if len(data) != size:
            raise ContractValidationError(f"size mismatch for {key!r}")
        if hashlib.sha256(data).hexdigest() != expected:
            raise ContractValidationError(f"sha256 mismatch for {key!r}")
    return "bytes_match"
