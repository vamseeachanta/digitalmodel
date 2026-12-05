"""Normalized host/response references for a riser case (#1603, first slice).

Implements the five-field ``normalized_host_response_union`` of the #1602 v3
host-motion contract (docs/plans/issue-1602-riser-host-motion-contract-v3.yaml):

* ``host_motion_applicability: required`` carries the floating host, loading
  condition and hydrodynamic response IDs plus their envelope SHA-256 digests;
* ``not_applicable`` carries only ``reviewed_disposition_sha256``;
* drilling always requires host motion; completion and workover allow either.

The record holds immutable IDs and digests only. It does not resolve or
authenticate producer evidence, prove that a review happened, or form a complete
normalized case (which also carries ``wave_case_sha256`` and its physical
payload). No value is defaulted or coerced; IDs are opaque and kept verbatim.
"""

from __future__ import annotations

import re
from collections.abc import Mapping
from dataclasses import dataclass
from typing import Any

from digitalmodel.contract_validation.errors import ContractValidationError

SCHEMA_VERSION = "normalized-host-references/1"
REQUIRED_FIELDS = (
    "floating_host_id",
    "loading_condition_id",
    "floating_host_identity_envelope_sha256",
    "hydrodynamic_response_id",
    "hydrodynamic_response_envelope_sha256",
)
NOT_APPLICABLE_FIELDS = ("reviewed_disposition_sha256",)
FAMILY_CONSTRAINTS = {
    "drilling": ("required",),
    "completion": ("required", "not_applicable"),
    "workover": ("required", "not_applicable"),
}
_HEADER_FIELDS = ("schema_version", "riser_family", "host_motion_applicability")
_BRANCH_FIELDS = {"required": REQUIRED_FIELDS, "not_applicable": NOT_APPLICABLE_FIELDS}
_ALL_FIELDS = _HEADER_FIELDS + REQUIRED_FIELDS + NOT_APPLICABLE_FIELDS
_SHA256 = re.compile(r"[0-9a-f]{64}")


def _fail(message: str) -> None:
    raise ContractValidationError(message)


@dataclass(frozen=True)
class HostReferences:
    """One validated host/response reference subrecord of a normalized case."""

    schema_version: str
    riser_family: str
    host_motion_applicability: str
    floating_host_id: str | None = None
    loading_condition_id: str | None = None
    floating_host_identity_envelope_sha256: str | None = None
    hydrodynamic_response_id: str | None = None
    hydrodynamic_response_envelope_sha256: str | None = None
    reviewed_disposition_sha256: str | None = None

    def __post_init__(self) -> None:
        if self.schema_version != SCHEMA_VERSION:
            _fail(f"unsupported schema_version; expected {SCHEMA_VERSION!r}")
        allowed = FAMILY_CONSTRAINTS.get(self.riser_family) if isinstance(
            self.riser_family, str) else None
        if allowed is None:
            _fail(f"unknown riser_family; expected one of {sorted(FAMILY_CONSTRAINTS)}")
        branch = self.host_motion_applicability
        if branch not in _BRANCH_FIELDS:
            _fail("host_motion_applicability must be 'required' or 'not_applicable'")
        if branch not in allowed:
            _fail(f"{self.riser_family} riser_family requires host_motion_applicability "
                  f"{' or '.join(repr(a) for a in allowed)}")
        for other, fields in _BRANCH_FIELDS.items():
            for field in fields:
                value = getattr(self, field)
                if other != branch:
                    if value is not None:
                        _fail(f"{field} is forbidden when host_motion_applicability "
                              f"is {branch!r}")
                elif field.endswith("_sha256"):
                    if not isinstance(value, str) or not _SHA256.fullmatch(value):
                        _fail(f"{field} must be 64 lowercase hex characters")
                elif not isinstance(value, str) or not value.strip():
                    _fail(f"{field} must be a non-blank string")

    @classmethod
    def from_mapping(cls, mapping: Mapping[str, Any]) -> HostReferences:
        """Parse an explicitly supplied mapping; nothing is defaulted."""
        if not isinstance(mapping, Mapping):
            _fail("host references must be a mapping")
        unknown = [k for k in mapping if k not in _ALL_FIELDS]
        if unknown:
            _fail(f"unknown host reference fields: {len(unknown)}")
        for field in _HEADER_FIELDS:
            if field not in mapping:
                _fail(f"missing {field}")
        branch = mapping["host_motion_applicability"]
        for field in _BRANCH_FIELDS.get(branch, ()):
            if field not in mapping:
                _fail(f"missing {field} for host_motion_applicability {branch!r}")
        return cls(**{field: mapping[field] for field in _ALL_FIELDS if field in mapping})

    def to_mapping(self) -> dict[str, str]:
        """Header plus the active branch only; no null branch fields."""
        fields = _HEADER_FIELDS + _BRANCH_FIELDS[self.host_motion_applicability]
        return {field: getattr(self, field) for field in fields}
