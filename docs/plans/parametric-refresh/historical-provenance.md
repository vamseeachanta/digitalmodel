# Historical atlas source evidence

The historical evidence index inventories every committed computed atlas with a
recorded code revision and content fingerprint. It preserves the existing
manifests, grids, surrogate specifications, validation evidence and default
pointers. Of the 49 inventoried bases, 45 reconstruct from retained history;
four remain `NOT_EVALUATED`. These are fingerprint reconstruction results, not
qualification of the engineering methods or proof of a historical execution.

## Revision history

| Revision | Date | Change and reason |
| --- | --- | --- |
| Initial | 2026-10-21 | Record historical source evidence and expose reconstruction gaps without changing numerical artifacts. |
| 1 | 2026-10-21 | Check committed artifact bytes, report checkout drift, allow symlinked archive parents, and read indexes as UTF-8 for portable verification. |
| 2 | 2026-10-21 | Distinguish configured checkout conversion from content edits, fail the audit on content drift, and reject archive directory junctions. |
| 3 | 2026-10-24 | Permit changed pull-request entries to retain their own source snapshots and require merge commits to preserve that ancestry after merging. |
| 4 | 2026-10-25 | Resolve CI heads from event evidence or validated local merges, isolate Git object reads, and describe merge-only integration and recovery. |
| 5 | 2026-10-25 | Reject branch-only source retention unless live destination settings establish merge-only integration, preventing acceptance before a squash or rebase can orphan the source. |
| 6 | 2026-10-25 | Bind CI ancestry and inventory comparisons to destination base evidence so a contributor fork's default ref cannot bypass integration policy. |
| 3 | 2026-10-25 | Bind regenerated source and artifact bytes before publication, resolving the first matching committed publication without replacing historical entries. |
| 7 | 2026-11-12 | Add retained publication evidence for nine omitted computed atlases and reconcile the inventory totals. |
| 8 | 2026-12-05 | Clarify retained publication resolution, the frozen legacy exception, pre-merge test failures and the updated default-branch checkout required after squash integration. |
| 9 | 2026-12-04 | Verify regeneration publications against authenticated pull-request head ancestry before squash or rebase integration, and report publication retention. |
| 10 | 2026-12-05 | Require the committed PR inventory for a PR-only match, limit implicit heads to local feature branches, and include artifact-only changes in the retained search. |

## Inventory and interpretation

Each atlas keeps its own inventory entry beside its manifest, in
`atlases/<family>/<hash>/provenance.json`; `refresh --apply` writes only that
file, so two atlas pull requests never edit the same file. The machine-readable
inventory `atlases/historical-provenance.json` is built from those records and is
not committed: the drift check (`python -m digitalmodel.parametric.refresh`) and
`python -m digitalmodel.parametric.historical_provenance --publish` write it, and
`historical_provenance.load_index` returns it. Each record holds its position in
the index it was split from, so the built file is byte-identical to the last
committed one; a commit from before the split is read from its index file.
A record write or removal rebuilds the file from the records alone, so removing
the last record leaves `"atlases": []`; only an index file that Git tracks (one
from before the split) is ever split into records, never the ignored built copy.
Each entry records:

- The manifest path, workflow identifier, original recorded code revision and
  stored content fingerprint.
- A full retained source revision and raw SHA-256 digests for the input template,
  registry, historical refresh module, complete response wrapper module and the
  response source files declared by that historical refresh module.
- The historical registry specification, response arguments, ordered response
  source paths and standards editions extracted from that snapshot.
- Raw digests of the unchanged manifest, grid, surrogate and validation files.
- Either `VERIFIED` for a matching historical fingerprint or `NOT_EVALUATED`
  with the reconstruction gap stated explicitly.

The preferred source snapshot is the earliest retained publication of the
fingerprint that reconstructs it. A matching original recorded revision is a
fallback only when it is also retained in the default branch ancestry. These
snapshots describe publication evidence. They do not retroactively assert that
the recorded computation ran from a clean checkout at that revision.

The issue described seventeen manifests carrying a revision from a temporary
branch. That state is absent from the current default branch. The index covers
the actual current historical manifests, including later versions, instead of
applying a blanket revision substitution. Existing `code_version` values remain
unchanged even where they are unavailable or do not reconstruct the fingerprint.

## Method and source contract

The implemented `legacy-raw-v1` contract is the algorithm in
`src/digitalmodel/parametric/refresh.py::content_fingerprint` and `_sha_files`
at each indexed source revision (from 22 Dec 2026 it lives in
`src/digitalmodel/parametric/fingerprint.py::legacy_fingerprint`). It uses the historical registry and literal
`SOURCE_FILES` and `STANDARDS` tables, not the current module's defaults.
The response sources are read as bytes; historical Python is parsed with AST
literal extraction and is never executed or imported.

With `H` denoting SHA-256, the legacy source digest is
`H(path_1 || bytes_1 || path_2 || bytes_2 || ...)`, in the historical list order.
The input digest is `H(raw input bytes)`. The final fingerprint is `H(JSON(basis))`,
where JSON uses the historical Python `json.dumps(..., sort_keys=True)` defaults.
The basis fields are `spec`, `response_kwargs`, `standards`, `input_sha256` and
`source_sha256`. These are software identity operations; no engineering
coefficient, acceptance limit or standard value is introduced.

Legacy fingerprints excluded the response wrapper. The additional per-file map
now binds the entire historical `generate.py`, including wrapper helpers and
module constants. This preserves the spectral and mudmat wrapper snapshots
without claiming that the older hash originally authenticated them. The older
VIV basis retains its single recorded standards edition rather than acquiring
the newer VIV standards list. Downstream dependency coverage is the historical
declared source list, not a claim of transitive runtime dependency closure.


### Code-only fingerprints (`ast-v2`)

Atlases built from 22 Dec 2026 record `content_fingerprint_scheme: ast-v2` in
their manifest provenance, and their index entries record `algorithm: ast-v2`.
The basis is the legacy basis with one change: each Python response source is
hashed as its syntax tree with module, class and function docstrings removed
(`fingerprint.py::code_text`). Comments and layout are not in a syntax tree, so
a docstring, comment or formatting edit no longer marks an atlas stale. A code
edit, including a changed constant, still does. The input template is still
hashed as raw bytes. Index entries keep raw `sources` digests, because the
publication commit is found by those bytes.

The 144 existing entries and their manifests are unchanged and keep
`legacy-raw-v1`; `verify_sources` reconstructs them exactly as before.
`atlases/fingerprint-equivalence.json` pairs each live legacy fingerprint with
the `ast-v2` fingerprint of the same source bytes, recorded while the raw basis
was unchanged (`python -m digitalmodel.parametric.refresh
--record-legacy-equivalence`). The drift check reads a legacy record as current
while that pair matches, so the first docstring edit after this change does not
force a rebuild either. A legacy record that is not in the table reads stale.

### Branch builds

`refresh --apply` keeps only the final build of a branch. When it rebuilds an
atlas whose previous default folder is absent from the base commit (the first
parent of a pull-request merge, else the merge base with `origin/main`), it
removes that folder and its index entry. A folder on the base is never removed,
and nothing is removed when the base is unknown. After a docstring or comment
edit it rewrites this branch's index entry for a current atlas, so
`test_new_entries_match_the_merge_result` matches the merge result again.

## Worked example: reconstruct a retained basis

Input: the `rao_tabulation/6b27320669f6` manifest and its inventory entry. Its
expected answer comes directly from that unchanged manifest:
`6b27320669f6c8ed6652bf3d28dc2c705ee9744a3a25bc71cf0704caadfc1110`.
Run the following from the repository root in an environment with the package
dependencies installed:

```python
from pathlib import Path
from digitalmodel.parametric.historical_provenance import load_index, verify_git

index = load_index(Path.cwd())
record = next(row for row in index["atlases"]
              if row["manifest"] == "atlases/rao_tabulation/6b27320669f6/manifest.yaml")
answer = verify_git(record, Path.cwd(), retained_ref="origin/main")
assert answer["status"] == "VERIFIED"
assert answer["fingerprint"] == record["content_fingerprint"]
```

Method: require the full source revision to be an ancestor of the retained ref;
check every source and artifact digest; extract the historical basis; reconstruct
the legacy fingerprint. The answer is an exact identity comparison with the
stored fingerprint. It does not recalculate RAOs or test interpolation accuracy.
The independent toy hash calculation in
`tests/parametric/test_historical_provenance.py` spells out the source byte stream
separately from the implementation.

To audit all entries:

```console
python -m digitalmodel.parametric.historical_provenance
```

Each output line gives the manifest and status. The command returns nonzero if
any entry is rejected, remains `NOT_EVALUATED`, or has checkout content drift;
the known gaps are not silently counted as successful reconstruction. Git results also include
`working_tree_drift`, a list of artifact paths whose checkout content differs
from the authenticated committed blob after Git's configured conversion, or
which are missing, redirected or unreadable. The comparison uses read-only
`git hash-object --path` on checked bytes; configured LF-to-CRLF conversion alone
does not produce drift. `VERIFIED` describes committed evidence; checkout drift
does not change that status, but it makes the command return nonzero. Check the
drift list before using checkout artifacts as engineering inputs.

## Source archives and Git history requirements

### Pull-request retention and merge method

An open pull request may retain a source revision through its own head only for
inventory entries that it introduces or changes. The verifier compares committed
entries by manifest path against the inventory at the merge base with
`--retained-ref` (default `origin/main`). A qualifying entry shall exactly match
the committed entry at the pull-request head, and its source revision shall be
an ancestor of that head. Unchanged entries still require default-branch
ancestry. A branch-only source also requires live destination policy evidence:
merge commits enabled, squash merging disabled and rebase merging disabled.
Missing, invalid, unavailable or unsafe policy evidence rejects that exception.
Sources already retained on the default branch require no policy request.
All existing source, basis, fingerprint and artifact checks remain.

For a local feature checkout, the head defaults to `HEAD`; `--pr-head` may name
an explicit head contained in the checkout ancestry. In CI, `GITHUB_REF` of
`refs/pull/<number>/head` or `refs/pull/<number>/merge` selects the full
`pull_request.head.sha` from the UTF-8 event file at `GITHUB_EVENT_PATH`.
That commit shall be available and contained in the checked revision's ancestry.
An unreadable or malformed event fails closed. Without an event file setting,
the verifier uses a locally available `refs/pull/<number>/head`. If that ref is
absent under a CI merge ref, a two-parent local merge is accepted only when its
first parent equals the resolved retained tip; its second parent supplies the
pull-request head.
This matches the detached local merge built by the domain quality workflow,
which does not fetch a pull ref. The synthetic merge commit itself never
substitutes for the head, and an explicit override shall resolve to the same
authenticated head. Missing evidence fails closed; the verifier never fetches.
Inherited object-directory overrides and Git replacement objects are ignored.

CI retention decisions use the destination base before checking default-branch
ancestry or comparing inventory entries. With an event file supplied,
`pull_request.base.sha` shall be a full available commit contained in the checked
revision; `base.ref` shall match the retained branch, and `base.repo.full_name`
shall match `GITHUB_REPOSITORY`. That event base supplies both retention ancestry
and the merge base used for inventory comparison. A fork's `origin/main` cannot
substitute for it. A stale event base can reject newly retained evidence; it
cannot silently qualify a fork-only source. Missing or invalid event base
evidence rejects the check without falling back to another ref.

Without an event file, CI requires a two-parent merge whose first parent equals
the configured retained tip and an origin URL that identifies the trusted
destination repository. Missing identity or merge evidence fails closed. Sources
retained on an authenticated destination base still require no policy request.

Branch-only source retention **requires an enforced merge-only integration
policy**, rather than a manually selected merge method. Before accepting that
exception, the verifier reads the destination repository's current settings
from the GitHub repository API. Each policy field shall be an explicit Boolean:
`allow_merge_commit: true`, `allow_squash_merge: false` and
`allow_rebase_merge: false`. The response repository and default branch shall
match the destination and retained branch. In CI, `GITHUB_REPOSITORY` identifies
the destination and is cross-checked with the event's base repository when an
event file is supplied; a contributor fork's origin cannot authorize integration.
Local checks resolve the destination from a supported GitHub origin URL.

The API request uses a ten-second timeout and an optional `GH_TOKEN` or
`GITHUB_TOKEN`. Missing settings, insufficient access, rate limits and connection
errors reject branch-only retention; they do not authorize an offline fallback.
The [repository API](https://docs.github.com/en/rest/repos/repos#get-a-repository)
requires read and write contents permissions to expose merge settings.
Positive policy verification with the existing read-only workflow
credential is therefore not established. No workflow permission or repository
setting is changed by this verifier. Existing default-retained sources continue
to verify offline. Enabling the exception requires separately authorized
merge-only settings and policy-read access.

A merge commit preserves the original authenticated source snapshots without a
later index rewrite. Automatic repinning is not implemented: a replacement
revision could contain different source bytes and would require full
reconstruction before acceptance. Manual merge selection alone does not satisfy
the policy gate. Later privileged policy changes or direct history rewrites are
outside the evidence established by a policy read.

After merging, verification on the default branch requires source ancestry in
the retained default ref, even when the old feature or pull-request ref remains.
A squash-merged orphan fails with a message identifying the missing retention
and the merge-commit requirement. For recovery after squash or rebase,
maintainers shall fetch `refs/pull/<number>/head` and merge that original head
into `main` with a merge commit through the normal reviewed integration path.
The recovered ancestry shall retain every indexed source revision; restoring
a pull ref alone does not repair default-branch retention. No index revision
or stored fingerprint is substituted. Maintainers shall rerun the inventory
check against the updated default ref afterward. A retention error identifies
the retained ref and resolved SHA; if that ref is stale, fetch it before retrying.

Temporary-repository tests cover added, changed and unchanged entries,
advancing default tips, detached CI merges without pull refs, invalid event
heads, both merge styles, unrelated revisions and unchanged digest validation.
Policy tests cover unsafe or incomplete settings, strict Boolean values,
destination identity, fork origins, unavailable responses and offline handling
of sources already retained on the default branch.
The entry comparison uses the merge base with the authenticated head, rather
than the latest retained inventory: a main-only metadata edit does not turn an
untouched pull-request entry into a changed entry. No workflow or atlas is
regenerated by this change.

A Git checkout needs the indexed commits and blobs, their complete ancestry to
the retained ref, and matching committed atlas files at `HEAD`. Artifact digests
are checked against those committed blobs, so automatic LF-to-CRLF checkout
conversion does not reject committed evidence. Checkout content differences
after Git's configured conversion are reported separately in `working_tree_drift`.
A shallow clone, missing object, missing ref or detached temporary branch alone
is insufficient. The verifier
does not fetch, modify Git metadata or silently use current source files.
Keep the index in retained history alongside the atlas artifacts. Its digests
are trusted reviewable metadata, not signatures or an independent trust service.

## Reviewed regeneration records

A new computed atlas may be inventoried in the same change as its sources.
Its index entry uses `source_publication: first-matching-artifact-publication`
instead of `source_revision`, with the usual complete source map, basis,
fingerprint and four artifact digests. Build the source map with
`source_record(workflow_id, archive_reader(source_root))`, verify it with
`verify_sources`, and record the exact generated artifact digests. Add a new
entry; preserve every historical entry and artifact. A branch-only publication
makes `test_all_retained_bases_reconstruct` fail before merge.
Omitting its entry while publishing the computed manifest also makes
`test_inventory_covers_every_computed_manifest` fail.

The trusted record remains subject to review. Verification searches retained
commits in `HEAD` ancestry that changed any recorded artifact or source, oldest
first. The selected commit must match every digest and reproduce the fingerprint.
Old records continue to require their pinned revision in `origin/main` ancestry.
Both selection fields
together are rejected. An exact frozen legacy record instead uses its archived
publication and archived main-ancestry evidence. The result reports the full source
revision and preserves the manifest's original `code_version`.

For `first-matching-artifact-publication` records only, retained publications
take priority. When none matches, verification also searches the authenticated
pull-request head and its ancestors outside the retained ref, under any merge
policy and without a policy request. Every artifact digest, source digest and
reconstructed fingerprint shall match at the selected revision. A PR-only match
also requires the supplied row to equal the inventory row committed at the PR
head, and the recorded source digests to equal the checked-out revision, which is
the synthetic merge in pull-request CI. An implicit `HEAD` is available only on an
attached local feature branch outside CI, and only when the retained ref names a
branch; with a bare commit, supply `--pr-head`. A detached checkout or tag run requires retained evidence unless an
explicit or authenticated PR head is supplied. The result reports
`publication: pr-head` before integration or
`publication: retained` when retained history supplies the matching bytes,
including after squash or rebase integration. The record binds those bytes
without a self-referential commit ID. Historical `source_revision` entries and
their merge-only exception remain unchanged.

The retained ref is `origin/main` locally and the destination base in
pull-request CI. A new publication present only on a pull-request branch is
therefore not verifiable before merge. After merge or squash integration, the
publication resolves from an updated default-branch checkout with a refreshed
retained ref. After a squash, fetching the retained ref alone is insufficient
from the original pull-request checkout: its `HEAD` history still lacks the
squash commit. Resolution does not establish verification success; the verifier
also checks artifact digests at the checked-out revision and the recorded
status. The result reports the resolved full source revision; the manifest's
original `code_version` is preserved.

Until the new sources and artifacts are committed and reachable from both
`HEAD` and the retained ref, verification fails with
`No committed publication matches regeneration evidence`. This is an expected
pre-publication rejection, not permission to bypass verification or the package
reconstruction test. Re-run from the updated default branch after fetching the
retained ref, or supply an up-to-date `--retained-ref` from that checkout.
As with historical records, digest reconstruction establishes source identity,
not proof of numerical execution or engineering qualification.

For a source archive, retain every file named in an entry's `sources` map at its
repository-relative path, preserving exact bytes and line endings. The archive
must be accompanied by the trusted UTF-8 index and unchanged atlas artifacts.
Artifact bytes and line endings must also be preserved exactly: converting LF
YAML or JSON artifacts to CRLF changes their digests and is rejected by archive
verification. Binary grid files must remain byte-for-byte unchanged.
After extracting it, call `verify_sources(record, archive_reader(source_root))`
and `verify_artifacts(record, artifact_root)`. No Git installation is required
for those operations. Archive verification establishes byte agreement and
fingerprint reconstruction; it cannot establish Git ancestry. A digest map
alone cannot recover missing bytes. Symbolic links or directory junctions at or
below the archive root, missing files, changed bytes, omitted wrapper digests and unsupported algorithms
are rejected. Symlinked parent directories above the archive root are allowed.

## Follow-up

These retained publication snapshots do not reconstruct their stored fingerprint:

| Atlas | Status | Evidence needed |
| --- | --- | --- |
| `fowt_mooring/b4046a89d219` | `NOT_EVALUATED` | A retained source archive or revision matching the stored basis; the matching recorded object is outside retained ancestry. |
| `free_span/914ec0881a84` | `NOT_EVALUATED` | Source bytes matching the stored basis; the recorded revision is unavailable and inspected retained candidates do not reconstruct it. |
| `riser_fatigue/f272ab682259` | `NOT_EVALUATED` | A retained historical refresh table matching the stored basis; the matching recorded object is outside retained ancestry. |
| `riser_fatigue/f2ca1d87007d` | `NOT_EVALUATED` | Retained touchdown source bytes matching the stored basis; the matching recorded object is outside retained ancestry. |

Their index entries bind the available publication evidence and preserve the
disagreement. `NOT_EVALUATED` does not permit use of these snapshots as matching
source evidence. Resolving the gaps requires authentic retained source evidence,
not replacement of the stored fingerprint, grid or acceptance criteria.
