# Calculation output citations

Version 2 is an opt-in contract for the `citation` object in a calculation
output. The [JSON Schema](../../config/schemas/calc-citation-v2.schema.json)
checks its structure. A calculation also needs independent evidence to
qualify the cited basis. The [current Python API](../../src/digitalmodel/citations/schema.py)
continues to emit and resolve v1.

## Version 1 and migration

Unversioned citations and v1 payloads stay on the v1 path. `Citation` requires
`code_id`, `publisher`, `revision`, `section` and `wiki_path`. Its defaults are
an empty `note`, `source_sibling="generic"` and `source_project=None`.
The v1 validator compares the code, publisher and revision with wiki
frontmatter. A v1 match establishes no v2 qualification.

Keep `CitedValue.value` numeric and preserve its value and `units` unchanged.
Only the nested citation carries the version. To migrate, establish the
edition and amendment independently from provenance. Never split a legacy
revision string or infer an unamended edition from a missing field.
Reject unsupported versions and malformed v2 payloads without retrying as v1.

## Version 2 identity

This synthetic citation uses an explicit edition and amendment.

```json
{
  "schema_version": 2,
  "code_id": "EXAMPLE-1",
  "publisher": "Example",
  "revision": "Edition 2",
  "amendment": {"state": "known", "label": "A1"},
  "section": "Example locator",
  "wiki_path": "wikis/example/standard.md",
  "source_sibling": "generic"
}
```

All fields shown are required. `source_sibling` selects the wiki repository
explicitly. An optional `source_project` is either a nonblank project identifier
or null. `wiki_path` starts with `wikis/` and uses forward slashes with no
blank, `.` or `..` segments. The optional `note` may be empty. `section` remains
a human-readable locator. Neither field provides evidence of applicability.

`revision` identifies the edition alone. Comparing `amendment` separately
detects changes within the same edition. Exactly three forms are available.

| Amendment | Meaning |
| --- | --- |
| `{"state":"known","label":"A1"}` | The nonblank label identifies the applicable amendment set. Compare the entire label exactly. |
| `{"state":"none"}` | Evidence establishes that the edition has no applicable amendment. |
| `{"state":"unknown"}` | The amendment is unresolved. The record can be stored but cannot qualify a calculation. |

### Optional exact source

`doc_key` binds the citation to one lawfully held document. A writer may
copy the key from verified provenance for the original source bytes. The
canonical form is `sha256:` followed by 64 lowercase hexadecimal digits.
Hashing a catalogue entry, wiki page, summary or logical edition identifier
cannot establish this identity. Legacy MD5 keys remain read-only provenance
references. Never convert them into v2 keys.

Omit `doc_key` when no exact source is bound. Omission conveys no claim
about document bytes. A digest alone grants neither access nor approval.

## Calculation-time qualification

A v2 resolver must independently obtain the routed target's activation
state, code, publisher, edition and amendment. It must also resolve a
`qualified_basis_ref` to an approved decision covering that identity and
the calculation's intended use, pinned to the governing criteria and their
version. The resolver obtains the source digest through provenance when
the citation binds a document. These are external checks. The schema
rejects caller-supplied activation and decision fields.

Apply every rejection below before returning a result. Missing, ambiguous
or unverifiable required evidence fails closed. Report the code, wiki path
and reason for failure.

| Condition | Outcome |
| --- | --- |
| Target missing, routing unresolved, or code or publisher differs | Reject. |
| Target contains only publisher metadata, even if indexed or processed | Reject. Processing does not activate a source. |
| Activation is inactive, missing or unknown | Reject. Only an explicitly active target qualifies. |
| Edition missing or different | Reject even if amendments match. |
| Amendment missing or unknown on either side | Reject even if both are unknown. |
| Amendment states or known labels differ | Reject even if editions match. |
| Basis reference missing or unresolvable, decision unapproved, or identity, use or criteria differ | Reject even if source bytes match. |
| Bound source lacks verified lawful provenance or its byte digest differs from `doc_key` | Reject without dropping the binding. |
| The decision requires exact bytes and `doc_key` is absent | Reject. |
| All checks pass and a bound digest matches | Qualify with exact-source verification. |
| All other checks pass, `doc_key` is absent and the decision permits edition-level use | Qualify for the established edition and amendment only. |

## Adoption

The [synthetic tests](../../tests/citations/test_calc_citation_v2.py) check
schema conformance and v1 serialization. Downstream emission remains opt-in
pending independent review and constructor, resolver and sidecar compatibility
tests in each adopting repository. The shared v1 agent rule
(`.claude/rules/calc-citation-contract.md`) gains a v2 pointer only through
a later owner change. This contract selects no engineering basis.
