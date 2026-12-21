# Offshore pipeline authority traces

These drafts identify provisions to check for an offshore pipeline segment. All project decisions remain unresolved because the route and assessment date are not established.

- [Canada](canada.json) separates federal authorization and subsea production equipment from the Newfoundland and Labrador and Nova Scotia Accord areas. Check jurisdiction for each segment, particularly at boundaries.
- [UK](uk.json) separates pipeline design and isolation duties from the production installation safety case and HSE guidance.
- [Norway](norway.json) distinguishes the Facilities Regulations from the standards Havtil recommends. Check the Norwegian text and the transitional rules for existing facilities.
- [Brazil](brazil.json) separates the ANP subsea regulation from the proposed change for exploration and production contracts.

## Check a trace

Run from the repository root with Python 3.12. The checker uses the standard library and works offline.

```sh
python3.12 docs/domains/regulatory/check_trace.py
python3.12 docs/domains/regulatory/check_trace.py docs/domains/regulatory/canada.json
```

The [schema](schema.json) describes one jurisdiction per file. Each record links to a public provision. Supporting addresses provide context such as commencement, authority names and reference lists. Retrieval times use UTC. An effective date belongs to the cited rule or amendment. A reference list alone does not establish when an edition began to apply.

Use `not established` for unknown values. Preserve identifiers and editions as cited, including older ones. Where incorporation changes over time, verify the amendment history for the assessment date. Review the source before changing the citation table in the checker.

`source_status` describes the source at retrieval. A proposal cannot supply an effective date. `status` describes project applicability. A reviewer may mark a record `candidate` for further review only with a location and an assessment date between commencement and retrieval, inclusive. A numerical result never changes this status.

A zero exit code means the records passed the consistency checks. The checker cannot verify the route, legal currency, project compliance or regulatory approval. Consult the original instruments, applicable amendments and project authorizations before relying on a record.
