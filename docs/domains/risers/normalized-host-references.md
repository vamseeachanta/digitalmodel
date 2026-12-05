# Normalized host references

`digitalmodel.riser_database.host_references.HostReferences` is the validated
host/response reference subrecord of a normalized riser analysis case. It
implements the five-field `normalized_host_response_union` of the #1602 v3
host-motion contract (`docs/plans/issue-1602-riser-host-motion-contract-v3.yaml`).
This is the first slice of #1603.

## Revision history

| Revision | Date | What changed and why |
| --- | --- | --- |
| 1 | 2026-12-05 | Add the immutable host-reference value object so normalized cases refer to producer-owned host and response records by ID and digest only. |

## Record

| Field | Branch | Rule |
| --- | --- | --- |
| `schema_version` | both | exactly `normalized-host-references/1` |
| `riser_family` | both | `drilling`, `completion` or `workover` |
| `host_motion_applicability` | both | `required` or `not_applicable`; drilling allows only `required` |
| `floating_host_id`, `loading_condition_id`, `hydrodynamic_response_id` | required | opaque non-blank strings, kept verbatim |
| `floating_host_identity_envelope_sha256`, `hydrodynamic_response_envelope_sha256` | required | 64 lowercase hex characters |
| `reviewed_disposition_sha256` | not_applicable | 64 lowercase hex characters |

Exactly one branch is present. Fields of the other branch, unknown keys,
missing values, other types and malformed digests are rejected; nothing is
defaulted or coerced. `to_mapping()` returns the header and the active branch
only. A test composes the parent contract and fails if the union's field sets
or family constraints drift from this module.

## What the record does not establish

- A valid record has the right shape only. It does not resolve or authenticate
  the referenced host, loading condition or hydrodynamic response envelopes.
- A `reviewed_disposition_sha256` is a syntactically valid reference, not proof
  that a review took place.
- It is not a complete normalized case. The case also carries
  `wave_case_sha256`, its identity commitment and its physical payload.
- It carries no solver object names, solver layouts, host settings or
  engineering defaults, and no eligibility, release or execution status.

Still required before promotion: producer evidence resolution, authenticated
review, the complete case identity and physical schemas with hash preimages,
field lineage, unit and coordinate conformance, synthetic tracer qualification
and deterministic target adapters. These remain open under #1603.
