# Pull request check time after the December gate changes

The median for both required checks was **136 seconds**, 16 seconds over the
120-second target, on the seven merge commits based on main at or after #5528.
Six exceeded the target. A hosted median for the draft is **not established**.
No workflow was dispatched for this measurement.

## Hosted measurements

| Median (s) | Older bases (23) | Includes #5528 (7) | All runs (30) |
| --- | ---: | ---: | ---: |
| Both required checks | 359 | 136 | 333 |
| PR fast gate | 323 | 136 | 268.5 |
| Wait for fast-gate runner | 125 | 7 | 90.5 |
| Fast-gate job | 170 | 116 | 134.5 |
| Checkout | 25 | 26 | 25.5 |
| Python and uv cache | 20 | 19 | 20 |
| Selection | 9 | 9 | 9 |
| Selected tests including environment setup | 87 | 58 | 62 |
| Quality Gates | 211 | 67 | 160.5 |
| Separate structure job | 38 | 35 | 37 |
| Structure validator | 1 | 1 | 1 |

Table 1. [Thirty executed gates and their matching jobs](pr-gate-december.csv).
The samples differ in load and changes tested. The difference between columns
cannot be attributed to the merges alone. Each row has its own median.

The latest 30 triggers at 05:33 UTC on 21 December included six skipped jobs.
The other 24 had a median of 333 s for the fast gate and 360 s for both checks.
The table covers 30 executed gates through [run 50735682492](https://github.com/vamseeachanta/digitalmodel/actions/runs/50735682492),
including 26 successes and four failures. All started after #5528.
The checkout logs show that only seven used a base containing #5521,
#5527 and #5528. The other runs include stacked changes and older bases.
The 24 starts from 04:37:22 to 04:37:54 UTC on 21 December overlapped.
One current-base gate waited 370 s for a 110 s job.

Use the following read-only queries in the repository. Match the two required
checks by head SHA and creation time. Use the first parent shown in the
checkout log and verify ancestry with `git merge-base --is-ancestor`.
Check the merge commit because the run's head SHA names the PR branch.

```sh
gh run list --event pull_request --workflow pr-fast.yml --limit 30 \
  --json databaseId,createdAt,updatedAt,headSha,attempt,status,conclusion
gh api "repos/{owner}/{repo}/actions/runs/$run/attempts/$attempt/jobs"
gh api --allow-escape-sequences "repos/{owner}/{repo}/actions/jobs/$job/logs" > "${TMPDIR:?}/$job.log"
```

Increase the limit until 30 completed jobs with steps are available. Repeat
for `quality-gates.yml` and `repo-structure.yml`. The required time ends at the
later update of Domain test aggregate and Run Quality Gates. Wall time starts
at run creation. Wait ends at job start. Job and step times use their start
and completion fields. Hosted step times include setup within the step.

## Local comparison on the same merge commit

| Median (s) | Before | Draft |
| --- | ---: | ---: |
| Select, six trials | 6.65 | 2.50 |
| Run tests, six trials | 29.36 | 39.45 |
| Total, six trials | 35.90 | 41.84 |
| Total, first three trials | 26.85 | 42.80 |
| Total, three interleaved trials | 46.97 | 37.38 |

Table 2. Python 3.12.16 on merge `3d1327d86`, base `194058488`, head
`0fcf91fd6`. [Hosted run 50732703051](https://github.com/vamseeachanta/digitalmodel/actions/runs/50732703051)
took 98 s including 9 s for selection and 27 s for tests. The 24 selected
files matched the hosted selection byte for byte. All 536 JUnit cases
matched by name and outcome in all 12 local runs.

The selector was faster in every draft trial. A reduction in total time is
not established. Local tests slowed during the first series. One unchanged
Git merge fixture took 0.64 s in the first baseline run and 34.38 s in the
third draft run. The second series alternated versions in pairs, reversing
the order for the middle pair. The totals include process startup and
exclude queue, checkout, dependency setup and upload.

| Version | First three totals (s) | Interleaved totals (s) |
| --- | --- | --- |
| Original | 25.721, 26.851, 37.059 | 58.876, 46.966, 34.747 |
| Draft | 40.887, 42.799, 72.348 | 60.444, 35.834, 37.383 |

Table 3. The [local replay procedure](../../scripts/ci/README.md#earlier-pull-request-timing-and-replay-commands)
used `HEAD^1` and `HEAD` at the merge commit, first unmodified and then
with the draft gate, workflow and test changes applied. The environment
was already provisioned. Four workers ran the contracts, with one BLAS
thread per process. Pytest used `--durations=15` and no cache provider.

## Changes

- Ready PRs share the Quality Gates runner and checkout with the structure
  validator. The validator still uses the merge commit's first parent for
  retirements. Main and manual runs keep the standalone job and its full tests.
- Quality Gates on PRs and Text Encoding leave large documentation assets
  out of the working tree. The index retains all paths. Applying the patterns
  with `git sparse-checkout check-rules` to `git ls-tree -rl` at `3d1327d86`
  reduced the checkout from 22,019 to 16,735 files and from 1,676,077,702
  to 409,618,047 uncompressed bytes per job. Network bytes and elapsed savings
  are not established. The fast gate keeps its full checkout.
- A PR outside the source tree needs live test shards and extras. If their
  generated table already differs from the committed table, freshness is
  settled and the selector avoids tracing unused source imports. A matching
  table still gets the full comparison. Source changes keep the import graph.
  On `194058488` the original and draft generators produced identical tables
  and module readers for the combined 30 diffs. All 11 changes outside the
  source tree gave identical selections, reasons and environment requirements.
- The test-selection audit accounted for 94.8 summed JUnit seconds across
  the seven runs on current bases. Its synthetic collection and execution now load
  the explicit measurement plugin and pytest builtins without auto-loading
  unrelated plugins. All repository contracts still run.
- Two negative reporting collection controls took 5.745 and 5.600 s in
  [run 50732147437](https://github.com/vamseeachanta/digitalmodel/actions/runs/50732147437)
  and 5.126 and 5.548 s in
  [run 50732145014](https://github.com/vamseeachanta/digitalmodel/actions/runs/50732145014).
  Both move to the main and nightly runs under the existing 5 s rule.
  The CI harness still collects the real reporting folder and verifies both
  required modules on PRs. Privacy checks, smoke and the workflow registry
  retain their existing coverage.
