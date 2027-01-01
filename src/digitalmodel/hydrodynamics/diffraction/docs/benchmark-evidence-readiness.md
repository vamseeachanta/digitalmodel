# Diffraction benchmark evidence readiness

Dataset `diffraction-matched-benchmark`, revision `r2`, remains **UNVERIFIED**.
The source, manifest and revision identities are confirmed. The SHA-256
digests do not all match the manifest. Independent review remains open
and intended-use eligibility has not been evaluated. The
[public disposition record](benchmark-evidence-readiness.json) lists each check.

## Revision history

| Revision | Date | What changed and why |
| --- | --- | --- |
| Initial | 2026-10-19 | Open an acceptance record because the historical issue closure does not establish evidence readiness. |
| 2 | 2026-12-31 | Update the check dispositions and keep the inspection findings private. Readiness remains UNVERIFIED. |

## Basis and evidence responsibility

The requirements below come from digitalmodel issue #2539, Scope and Acceptance,
and the [diffraction knowledge pack](agent-pack.md), sections 3, 8 and 10, U5.
Issue #2140 is the historical reference; its closure is not an acceptance record
for the evidence requirements of #2539. No equations, numerical coefficients or
engineering acceptance limits are introduced by this record.

Evidence is held in the private data repository, as referenced in
issue #2140. Its maintainers are the evidence custodians at repository level;
assignment of a responsible verifier remains to be confirmed privately. The pack
requires a diffraction quality manager on a different provider from the producer.

## Acceptance record

| Check key | Disposition |
| --- | --- |
| `source_identity` | CONFIRMED |
| `manifest_identity` | CONFIRMED |
| `revision_identity` | CONFIRMED |
| `sha256_digest_agreement` | MISMATCH |
| `independent_review` | OPEN |
| `intended_use_eligibility` | NOT_EVALUATED |

## Evidence required in the owning repository

`CONFIRMED` indicates agreement and `MISMATCH` indicates disagreement.
`OPEN` means the check awaits a final decision. `NOT_EVALUATED` means
the check has no assessment.

- `source_identity` Resolve the authoritative source identity and existing dataset identifier without substituting a local copy or inventing an identity.
- `manifest_identity` Resolve the authoritative manifest and its pinned repository revision, with its relationship to the source recorded.
- `revision_identity` Confirm that the source, manifest and review all refer to dataset revision r2. A schema revision or earlier dataset revision is insufficient.
- `sha256_digest_agreement` Compare the actual evidence bytes with the SHA-256 digests in that pinned manifest. Record scope, agreement or mismatch privately. A digest string or file presence alone is insufficient.
- `independent_review` Retain a reviewer disposition independent of the producer, bound to the same revision and evidence, including outstanding findings and their dispositions.
- `intended_use_eligibility` Record the proposed use, governing criteria, units and conventions, applicability, convergence limitations and the evidence custodian's eligibility disposition. Program agreement alone is insufficient.

## Readiness and publication boundary

Keep U5 and the public disposition **UNVERIFIED** while any required evidence is
missing, inaccessible, inconsistent or not evaluated. A source or digest mismatch
must be resolved in the owning repository before readiness can be established.
No benchmark reuse is authorized by this record or by a passing documentation
test. There is no automatic promotion from check statuses to readiness.

Retain the manifest locator, pinned private commit, actual digests, review evidence
and detailed intended-use limitations privately. Public updates identify only the
dataset, revision and readiness/check dispositions. Do not copy private geometry,
coefficient or response values, acceptance counts or raw result files into the
pack or this record. Any eventual readiness disposition remains bounded to the
reviewed intended use; it does not qualify other uses or later revisions.

## Documentation checks

`tests/docs/test_diffraction_benchmark_readiness.py` checks the JSON fields,
dataset identity, revision, dispositions and U5 link. The acceptance table
must contain only the check keys and dispositions from the JSON record.
The tests check that readiness stays UNVERIFIED while any check remains
unconfirmed. They do not read private evidence or validate benchmark results.

## Continual improvement

Keep the public record and U5 in sync when dispositions change. Reconcile
digest mismatches, complete independent review and record the custodian's
intended-use decision in the owning repository before reconsidering readiness.
