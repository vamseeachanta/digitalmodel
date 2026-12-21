# Main health and workflow times

Of 30 domain runs, 23 were cancelled and the remaining seven failed. Each push selected changes since its own predecessor, so a later run could not recover a cancelled range. Separate run IDs keep pending and running checks independent. Develop looks back to the last finished run to cover interruptions. Every main push runs the full matrix. The fast gate now follows generator inputs, command arguments, prerequisites, published files and sidecars as well as the source trace. A base change reruns selection. Pages waits for freshness checks before its single strict build.

A local five-path selection benchmark found the same nine matches in 0.26 seconds, down from 8.90 seconds by searching only test modules and manifests. This measures the path lookup alone. The PR target is about two minutes. Broad changes and regeneration can take longer. A separate nightly sweep runs every domain. The changes for #5482 are tracked separately.

Run `python3.12 scripts/ci/main_health.py` with GitHub CLI access. The command prints one JSON record. Exit 0 requires successful push workflows at the current main commit and a successful scheduled run started within 36 hours. This allows 12 hours for scheduling delays. Exit 1 includes incomplete checks and lookup errors. Both normal and `--dry-run` modes are read-only. The log lists test identifiers found in failed job logs, which can be incomplete after a timeout or log expiry. The nightly commit may differ from the current commit.

## Docs and atlas PR filters

At `f07a8de6e`, neither workflow ran on PRs. The filters restore 34 of 100
possible runs if all 50 PRs are ready. They leave 27 PRs with neither check.
With the 18 drafts still waiting, 12 docs and 11 atlas runs qualify.

| Workflow | Supplied p50 | Main PR policy | Filtered if ready | All 50 without filters | Filtered estimate |
| --- | ---: | ---: | ---: | ---: | ---: |
| Build API Docs | 127 s | 0 | 20 | 6,350 s | 2,540 s |
| Parametric atlas drift | 158 s | 0 | 14 | 7,900 s | 2,212 s |

The estimates sum one median per selected workflow. The 9,498 s difference
is relative to running both on every PR. The increase over main is 4,752 s.
These sums exclude the selector, queueing and overlap. Hosted elapsed time
after the change is unknown.

The replay used the same 769 changed paths from the 50 most recently created
PRs through #5522, including stacked PRs. GitHub file counts matched each
list after pagination. For each head, compare the triggers at `f07a8de6e`
with `pr_workflows.select(paths)` using the recorded inputs in this checkout.
The selector compares the merge with its first parent and includes both
sides of renames. The live main ruleset required only `Domain test aggregate`
and `Run Quality Gates` on 20 December 2026. Neither depends on these calls.

<details>
<summary>PR numbers and head commits grouped by path match</summary>

**Both (11)**

```text
5522@22f1af418 5521@549c3cf7a 5515@ae5703edd 5504@87bda4143 5499@33fa05ec6
5496@1a8060565 5493@f90e78260 5491@f47315f14 5487@3e31b67c0 5486@6cc5fb9ce
5473@5fa63b86b
```

**Docs only (9)**

```text
5518@1006f2d4f 5516@97f6c5e7e 5511@cbad3f40e 5506@2739ab7f3 5503@9a662ea0d
5502@59d4a8176 5480@794b24c27 5459@c6ccd113f 5458@d3bcbcf9f
```

**Atlas only (3)**

```text
5481@b47624b36 5471@b1c65931e 5462@2e7fce554
```

**Neither (27)**

```text
5520@06ca1d1c6 5519@02203c646 5517@82404f916 5514@a325e9946 5513@1ce68b0b6
5512@bbcc38728 5510@68a5dca35 5507@2640a57dd 5505@1c5e88d44 5501@05cbb3d17
5500@3177f9d78 5498@6b5edf72e 5497@ab0505c49 5495@b474cfe97 5494@d1def9a31
5492@425287640 5490@99f48d38a 5485@e284e503e 5479@88c2b57ea 5478@6a5ddbffa
5477@6fe5a0612 5476@364a2ac9f 5475@7378b6e51 5474@bc4cf3e68 5469@a99f5a217
5468@b04da65f4 5460@95d3e681e
```

</details>

## Test selection on pull requests

`pr-fast.yml` runs the required PR check. For a changed Python module the
selector keeps the tests that read the module directly or through helpers,
package imports and fixtures. Tests of sibling modules in the same domain
stay in the full runs unless another changed path selects them.
Tests that mention source paths can audit whole folders and stay eligible.
Deleted files, package initializers and modules without a known reader retain
the broader unit selection. The static graph cannot see every dynamic import.
Changed tests, smoke, contracts, data pins and workflow checks keep their own
routes. Main and nightly run every domain. Develop uses its push diff.

The selector sums per-file seconds within each group and starts the longest
groups and files first. Multiple nodes in a file count once. Ordering preserves
extras, isolated processes and the existing slow-test rules. The selector
tests reuse parsed ownership and atlas inputs. Merge tests share a read-only
remote where history matches and copy the working repository for each case.

| Change | Selection (s) | Tests (s) | Total (s) | Files or nodes | Domains |
| --- | ---: | ---: | ---: | ---: | ---: |
| Stability, `cae258767` → `d28bf0239` | 6.5 → 5.9 | 94.2 → 71.0 | 100.7 → 76.9 | 159 → 132 | 14 → 8 |
| CI, `70d517225` → `f07a8de6e` | 8.0 → 6.2 | 84.2 → 74.9 | 92.2 → 81.1 | 48 → 48 | 7 → 7 |

| Pytest group (s) | Stability | CI |
| --- | ---: | ---: |
| Regular | 45.8 → 39.7 | 52.7 → 41.7 |
| Contracts | 14.0 → 12.4 | 11.8 → 11.7 |
| Workflow node or isolated registry | 21.1 → 18.8 | 19.5 → 21.4 |
| CFD | 13.1 → full matrix only | Outside selection |

The stability PR ran 4,461 of 5,372 cases. A separate 19.4 s replay of
the 27 deferred files covered the other 911 cases. All names and outcomes
matched, including skips and expected failures. All 27 files remain in the
full matrix. Sorting preserved all 22 domains and their runner assignments.

The CI replay retained all 1,796 original cases and added seven passing
checks. JUnit case times summed by file fell from 20.02 to 10.26 s for
workflow triggers and from 7.90 to 2.81 s for the selector tests. These
sums overlap across workers and are already included in the regular group.
The isolated registry took 1.9 s longer. A single pair cannot establish why.

One local run per version and range used the source tree at `f07a8de6e`
and the commands below with Python 3.12.16 and `--durations=30`. Only the
gate and its tests changed between runs. Totals include process startup.
The timed commands exclude checkout, queueing, dependency setup and upload.
Hosted PR duration remains unmeasured.

The full matrix uses `test_durations.json` from nightly JUnit. PR ordering also
uses `pr_durations.json` after selection. To refresh it, run
`scripts/ci/measure_durations.py` with a separate `--out` for each baseline
regular group's JUnit file. Keep the maximum per file over five seconds across
the samples. These hints never decide whether a test runs.

## Earlier pull request timing and replay commands

The CI change took 129.5 s locally, close to the 120 s target. The broader
change took 175.7 s. Hosted completion time after the change is not established.
These measurements cover selection and tests. They exclude the queue, checkout,
cache restore, dependency installation and artifact upload.

| Base → head | Selected files | Before (s) | After (s) | Passing cases before → after | Skips | Expected failures |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| `d4c2f491e` → `816b48759` | 24 | 34.6 | 60.4 | 529 → 530 | 0 | 0 |
| `816b48759` → `cae258767` | 56 | 139.3 | 129.5 | 1,962 → 1,967 | 203 | 2 |
| `d4c2f491e` → `d28bf0239` | 192 | 241.4 | 175.7 | 6,822 → 6,827 | 214 | 5 |

Table 1. One paired replay per range on the same machine. The small change
took 34.3 s on repeat. Its pipe capacity import test took 1.5 s before and
12.1 s on the first replay after the change. The cause is not established.

Each pair selected the same files. JUnit showed no failures, errors or changes
of outcome for matching cases. The two larger selections replaced 11 cases
covering the former smoke exception with 16 cases covering smoke, isolation,
cache settings and path matching. The small selection gained the path check.
The workflow registry ran in isolation in both versions. Distributing its
172 cases across workers reduced its wall time from 52.6 to 35.9 s in the CI
change and from 70.5 to 36.5 s in the broader change.

For each row, use the same source checkout at `d28bf0239`, first with the
original gate and then with these changes. Set `BASE` and `HEAD` to the row's
commits and use a fresh output directory for each run. The runs used an
existing Python 3.12 test environment, one BLAS thread per process, and
`-p no:cacheprovider --durations=20` on each pytest invocation. Add the wall
times of the two commands before rounding.

```sh
out=$(mktemp -d "${TMPDIR:?}/gate.XXXXXXXX")
export OPENBLAS_NUM_THREADS=1 OMP_NUM_THREADS=1 MKL_NUM_THREADS=1 NUMEXPR_NUM_THREADS=1
export PYTHONPATH="$PWD/src:$PWD" LLM_WIKI_PATH="$PWD"
time python scripts/ci/fast_gate.py select --pr --base "$BASE" --head "$HEAD" \
  --out "$out/selection.json"
time python - run --enforce --workers 4 --selection "$out/selection.json" \
  --junit "$out/junit.xml" --out "$out/result.json" <<'PY'
from scripts.ci import fast_gate

original = fast_gate.pytest_command
def timed(*args, **kwargs):
    return original(*args, **kwargs) + ["-p", "no:cacheprovider", "--durations=20"]

fast_gate.pytest_command = timed
raise SystemExit(fast_gate.main())
PY
```

PR updates cancel earlier runs of the same workflow for that PR. Each push
to main or develop keeps its own checks.

## Before the changes on 20 December 2026

Sampled up to 30 latest runs per workflow with `gh api repos/{owner}/{repo}/actions/workflows/FILE/runs?per_page=30`. Times in seconds include queueing, from `created_at` to `updated_at` for completed runs excluding skips and cancellations. Shares use all sampled runs. Failed job steps and selected logs identify causes. Cancellation events show which trigger was affected. Forecasts above have yet to be measured on hosted runners.

| Workflow | Runs | Median (s) | Slowest (s) | Cancelled | Failed | Observations |
|---|---:|---:|---:|---:|---:|---|
| `capabilities-surface-monitor.yml` | 0 | — | — | — | — | No standalone runs. |
| `capability-card-links.yml` | 9 | 114 | 10096 | 0 (0.0%) | 0 (0.0%) | — |
| `capability-datasets-published.yml` | 0 | — | — | — | — | No standalone runs. |
| `docs.yml` | 30 | 156 | 179 | 9 (30.0%) | 2 (6.7%) | Push cancellations under shared concurrency. Generated HTML differed on main. |
| `full-matrix-sweep.yml` | 30 | 1764.5 | 174802 | 0 (0.0%) | 18 (60.0%) | Shard tests, including stale map evidence, runner setup, dependency setup and result extraction. |
| `gmsh-meshing-tests.yml` | 30 | 643 | 2858 | 13 (43.3%) | 0 (0.0%) | Push cancellations under shared concurrency. |
| `pages.yml` | 30 | 85 | 103 | 10 (33.3%) | 0 (0.0%) | Push cancellations under shared concurrency. |
| `parametric-atlas-drift.yml` | 30 | 209 | 264 | 11 (36.7%) | 4 (13.3%) | Push cancellations under shared concurrency. Parametric tests including the default atlas version. |
| `pr-base-change.yml` | 30 | — | — | 0 (0.0%) | 0 (0.0%) | All 30 metadata edits skipped the jobs. |
| `pr-fast.yml` | 30 | 189 | 576 | 1 (3.3%) | 4 (13.3%) | Superseded PR runs can cancel. One unfinished run. Selected tests failed on published data, atlas provenance, routing and report evidence. |
| `publish.yml` | 0 | — | — | — | — | No standalone runs. |
| `quality-gates-by-domain.yml` | 30 | 1394 | 1762 | 23 (76.7%) | 7 (23.3%) | Push cancellations under shared concurrency. Domain tests failed in all seven completed runs. Harness failures in three. See #5482. |
| `quality-gates.yml` | 30 | 75 | 94 | 0 (0.0%) | 0 (0.0%) | — |
| `repo-structure.yml` | 30 | 45 | 108 | 5 (16.7%) | 0 (0.0%) | Push cancellations under shared concurrency. |
| `store-data-tests.yml` | 30 | 50 | 186 | 0 (0.0%) | 1 (3.3%) | Mooring component schema test collection. |
| `text-encoding.yml` | 30 | 51 | 78 | 0 (0.0%) | 0 (0.0%) | — |
| `uv-cache-warm.yml` | 18 | 91 | 158 | 3 (16.7%) | 0 (0.0%) | Push cancellations under shared concurrency. |
| `workflow-automation-tests.yml` | 30 | 100.5 | 197 | 0 (0.0%) | 0 (0.0%) | — |

For pull requests alone, `pr-fast.yml` finished 28 runs with a median of 189 seconds and a maximum of 576 seconds.

GitHub limits [concurrency queues](https://docs.github.com/en/actions/how-tos/write-workflows/choose-when-workflows-run/control-workflow-concurrency). Pages publications queue in order, up to 100 pending. [Reusable workflows](https://docs.github.com/en/actions/reference/workflows-and-actions/reusing-workflow-configurations) set timeouts on each executing job.
