"""Normalized host/response references for a riser case (#1603, first slice).

Every ID and digest below is a synthetic structural example, not approved source
evidence. A valid record only has the right shape: it does not authenticate a
host, a response or a review, and it is not a complete normalized case.
"""

from __future__ import annotations

import copy
import dataclasses
import hashlib
from pathlib import Path

import pytest

from digitalmodel.contract_validation.errors import ContractValidationError
from digitalmodel.riser_database.host_references import (
    FAMILY_CONSTRAINTS,
    NOT_APPLICABLE_FIELDS,
    REQUIRED_FIELDS,
    SCHEMA_VERSION,
    HostReferences,
)


def _hex(seed: str) -> str:
    return hashlib.sha256(seed.encode()).hexdigest()


def _required(family: str = "drilling") -> dict:
    return {
        "schema_version": "normalized-host-references/1",
        "riser_family": family,
        "host_motion_applicability": "required",
        "floating_host_id": "host-synthetic-01",
        "loading_condition_id": "LC-ballast-A",
        "floating_host_identity_envelope_sha256": _hex("host-identity"),
        "hydrodynamic_response_id": "hydro/resp:0007",
        "hydrodynamic_response_envelope_sha256": _hex("hydro-response"),
    }


def _not_applicable(family: str = "completion") -> dict:
    return {
        "schema_version": "normalized-host-references/1",
        "riser_family": family,
        "host_motion_applicability": "not_applicable",
        "reviewed_disposition_sha256": _hex("disposition"),
    }


def _reject(mapping, match):
    with pytest.raises(ContractValidationError, match=match):
        HostReferences.from_mapping(mapping)


# --- legal branches -----------------------------------------------------------

@pytest.mark.parametrize("family", ["drilling", "completion", "workover"])
def test_required_branch_round_trips_exactly(family):
    mapping = _required(family)
    record = HostReferences.from_mapping(mapping)
    assert record.to_mapping() == mapping
    assert record.riser_family == family


@pytest.mark.parametrize("family", ["completion", "workover"])
def test_not_applicable_branch_round_trips_without_null_fields(family):
    mapping = _not_applicable(family)
    out = HostReferences.from_mapping(mapping).to_mapping()
    assert out == mapping
    assert not set(REQUIRED_FIELDS) & set(out)


def test_ids_are_opaque_and_not_reformatted():
    mapping = _required()
    mapping["floating_host_id"] = "  Host 01 / Ä  "
    assert HostReferences.from_mapping(mapping).floating_host_id == "  Host 01 / Ä  "


def test_record_is_immutable_and_caller_mapping_is_unchanged():
    mapping = _required()
    original = copy.deepcopy(mapping)
    record = HostReferences.from_mapping(mapping)
    with pytest.raises(dataclasses.FrozenInstanceError):
        record.floating_host_id = "other"
    assert mapping == original
    out = record.to_mapping()
    out["floating_host_id"] = "changed"
    assert record.floating_host_id == "host-synthetic-01"


def test_record_exposes_no_readiness_or_eligibility_claim():
    names = {f.name for f in dataclasses.fields(HostReferences)}
    names |= {n for n in dir(HostReferences) if not n.startswith("_")}
    for word in ("eligib", "ready", "release", "public", "execut", "verified"):
        assert not any(word in n for n in names)


# --- forbidden combinations -------------------------------------------------------

def test_drilling_not_applicable_is_rejected():
    _reject(_not_applicable("drilling"), "drilling")


@pytest.mark.parametrize("field", REQUIRED_FIELDS)
def test_mixed_branch_not_applicable_plus_required_field_is_rejected(field):
    mapping = _not_applicable()
    mapping[field] = _required()[field]
    _reject(mapping, "not_applicable")


def test_mixed_branch_required_plus_disposition_is_rejected():
    mapping = _required()
    mapping["reviewed_disposition_sha256"] = _hex("disposition")
    _reject(mapping, "required")


@pytest.mark.parametrize("field", REQUIRED_FIELDS)
def test_missing_required_branch_field_is_rejected(field):
    mapping = _required()
    del mapping[field]
    _reject(mapping, field)


def test_missing_disposition_is_rejected():
    mapping = _not_applicable()
    del mapping["reviewed_disposition_sha256"]
    _reject(mapping, "reviewed_disposition_sha256")


@pytest.mark.parametrize("field", ["schema_version", "riser_family",
                                   "host_motion_applicability"])
def test_missing_header_field_is_rejected_not_defaulted(field):
    mapping = _required()
    del mapping[field]
    _reject(mapping, field)


@pytest.mark.parametrize("field,value", [
    ("schema_version", "normalized-host-references/2"),
    ("riser_family", "production"),
    ("riser_family", "Drilling"),
    ("host_motion_applicability", "optional"),
    ("host_motion_applicability", None),
])
def test_unknown_enumerated_values_are_rejected(field, value):
    mapping = _required()
    mapping[field] = value
    _reject(mapping, field)


@pytest.mark.parametrize("key", ["wave_case_sha256", "vessel_name", "orcaflex_object",
                                 "motion_boundary_id", "eligible"])
def test_unknown_keys_are_rejected(key):
    mapping = _required()
    mapping[key] = "x"
    _reject(mapping, "unknown")


@pytest.mark.parametrize("value", ["", "   ", None, 7, b"host", ["host"]])
@pytest.mark.parametrize("field", ["floating_host_id", "loading_condition_id",
                                   "hydrodynamic_response_id"])
def test_blank_or_non_string_ids_are_rejected(field, value):
    mapping = _required()
    mapping[field] = value
    _reject(mapping, field)


@pytest.mark.parametrize("value", ["A" * 64, "a" * 63, "a" * 65, "g" * 64, "", None,
                                   b"a" * 64, " " + "a" * 63])
@pytest.mark.parametrize("field", ["floating_host_identity_envelope_sha256",
                                   "hydrodynamic_response_envelope_sha256"])
def test_malformed_digests_are_rejected(field, value):
    mapping = _required()
    mapping[field] = value
    _reject(mapping, field)


def test_malformed_disposition_digest_is_rejected():
    mapping = _not_applicable()
    mapping["reviewed_disposition_sha256"] = "A" * 64
    _reject(mapping, "reviewed_disposition_sha256")


@pytest.mark.parametrize("bad", [None, "x", [("riser_family", "drilling")]])
def test_non_mapping_input_is_rejected(bad):
    _reject(bad, "mapping")


def test_direct_construction_is_validated_too():
    with pytest.raises(ContractValidationError, match="drilling"):
        HostReferences(schema_version=SCHEMA_VERSION, riser_family="drilling",
                       host_motion_applicability="not_applicable",
                       reviewed_disposition_sha256=_hex("disposition"))


# --- conformance with the composed parent contract ----------------------------------

def test_union_matches_the_composed_parent_contract(tmp_path: Path):
    from tests.validation.test_riser_parent_contract import FILES, PLAN_DIR, _bundle

    from digitalmodel.contract_validation.riser_parent_contract import (
        validate_parent_contract,
    )

    before = {name: (PLAN_DIR / name).read_bytes() for name in FILES}
    manifest, output = _bundle(tmp_path)
    union = validate_parent_contract(manifest, output)["normalized_host_response_union"]

    assert union["discriminator"] == "host_motion_applicability"
    assert union["allowed_values"] == ["required", "not_applicable"]
    assert union["exactly_one_branch"] is True
    assert tuple(union["required_branch"]["required_fields"]) == REQUIRED_FIELDS
    assert set(union["required_branch"]["forbidden_fields"]) == set(NOT_APPLICABLE_FIELDS)
    assert tuple(union["not_applicable_branch"]["required_fields"]) == NOT_APPLICABLE_FIELDS
    assert set(union["not_applicable_branch"]["forbidden_fields"]) == set(REQUIRED_FIELDS)
    expected = {"required": ("required",),
                "required_or_not_applicable": ("required", "not_applicable")}
    assert {family: expected[rule] for family, rule in union["family_constraints"].items()
            } == FAMILY_CONSTRAINTS
    # parent files are read, never changed
    assert {name: (PLAN_DIR / name).read_bytes() for name in FILES} == before
