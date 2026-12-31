# Diffraction benchmark evidence readiness

Dataset `diffraction-matched-benchmark`, revision `r2`, remains **UNVERIFIED**.
The private evidence was inspected on 2026-12-31. Its identities agree, but the
SHA-256 digests do not all agree with the manifest, the independent review is
not closed and no intended-use eligibility is recorded. The
[public disposition record](benchmark-evidence-readiness.json) records the
identity and check dispositions without private evidence values.

## Revision history

| Revision | Date | What changed and why |
| --- | --- | --- |
| Initial | 2026-10-19 | Open an acceptance record because the historical issue closure does not establish evidence readiness. |
| 2 | 2026-12-31 | Record the outcome of a read-only inspection of the private evidence; readiness stays UNVERIFIED. |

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
A second-provider review of r2 exists; its closure is still open (see below).

## Acceptance record

Dispositions: `CONFIRMED` means the private evidence was inspected and agrees.
`MISMATCH` means it was inspected and does not agree. `OPEN` means the evidence
exists but its disposition is incomplete. `NOT_EVALUATED` means the required
evidence was not found, so nothing could be inspected; it is neither a pass nor
an observed mismatch.

| Check key | Disposition | Evidence required in the owning repository |
| --- | --- | --- |
| `source_identity` | CONFIRMED | Resolve the authoritative source identity and existing dataset identifier without substituting a local copy or inventing an identity. Found: the manifest names the dataset and pins a clean producing commit of this repository, which resolves on GitHub. |
| `manifest_identity` | CONFIRMED | Resolve the authoritative manifest and its pinned repository revision, with its relationship to the source recorded. Found: one manifest in the dataset folder, recording the source repository, commit and branch. |
| `revision_identity` | CONFIRMED | Confirm that the source, manifest and review all refer to dataset revision r2; a schema revision or earlier dataset revision is insufficient. Found: the manifest result version, the dataset README and the second review all name r2. |
| `sha256_digest_agreement` | MISMATCH | Compare the actual evidence bytes with the SHA-256 digests in that pinned manifest; record scope, agreement or mismatch privately. A digest string or file presence alone is insufficient. Found: every listed file is present, but some files no longer match their digests, including the r2 report; the manifest must be reconciled privately. |
| `independent_review` | OPEN | Retain a reviewer disposition independent of the producer, bound to the same revision and evidence, including outstanding findings and their dispositions. Found: a second-provider review of r2 returned MAJOR; the producer dispositioned every finding, but no reviewer acceptance of those dispositions is recorded. |
| `intended_use_eligibility` | NOT_EVALUATED | Record the proposed use, governing criteria, units and conventions, applicability, convergence limitations and the evidence custodian's eligibility disposition. Program agreement alone is insufficient. Found: no proposed use or custodian eligibility disposition is recorded. |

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

## Checks and later slices

`tests/docs/test_diffraction_benchmark_readiness.py` checks the public field
allowlist, dataset/revision identity, the recorded check dispositions, that
readiness stays UNVERIFIED while any check is not CONFIRMED, acceptance table
consistency and the link from U5. These tests do not read the private evidence,
execute a solver or validate the private results.

What remains, all in the owning repository: reconcile the manifest digests with
the evidence bytes; obtain the reviewer's acceptance of the r2 finding
dispositions; record the proposed use and the evidence custodian's eligibility
disposition, and assign the custodian by name. Only then can a bounded public
readiness disposition be considered, with these tests updated in the same
change. No private evidence was imported.
