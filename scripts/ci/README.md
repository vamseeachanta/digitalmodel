# Main health and workflow times

Of 30 domain runs, 23 were cancelled and the remaining seven failed. Each push selected changes since its own predecessor, so a later run could not recover a cancelled range. Separate run IDs keep pending and running checks independent. Develop looks back to the last finished run to cover interruptions. Every main push runs the full matrix. The fast gate now follows generator inputs, command arguments, prerequisites, published files and sidecars as well as the source trace. A base change reruns selection. Pages waits for freshness checks before its single strict build.

A local five-path selection benchmark found the same nine matches in 0.26 seconds, down from 8.90 seconds by searching only test modules and manifests. This measures the path lookup alone. The PR target is under a minute. Broad changes and regeneration can take longer. A separate nightly sweep runs every domain. The changes for #5482 are tracked separately.

Run `python3.12 scripts/ci/main_health.py` with GitHub CLI access. The command prints one JSON record. Exit 0 requires successful push workflows at the current main commit and a successful scheduled run started within 36 hours. This allows 12 hours for scheduling delays. Exit 1 includes incomplete checks and lookup errors. Both normal and `--dry-run` modes are read-only. The log lists test identifiers found in failed job logs, which can be incomplete after a timeout or log expiry. The nightly commit may differ from the current commit.

## CI image for pull request jobs

`pr-fast.yml` and `quality-gates.yml` restore one squashfs file from the Actions
cache instead of checking out 1.7 GB and unpacking the 725 MB uv cache.
`scripts/ci/ci_image.sh build` writes it: the uv-managed Python 3.12, the
bytecode-compiled test environment, the uv cache (with the cached
`--with assetutilities` environment), `generate_owners.py` parse results by file
content, and a blob-less depth-1 snapshot of main with its files written out.
`ci_image.sh prepare` mounts it under writable overlays, fetches the merge commit
at depth 2 without blobs, fetches the blobs that differ in one request and writes
those files. `tests/workflows/test_ci_image.py` compares the result with an
ordinary depth-2 checkout. `uv-cache-warm.yml` refreshes the image on main every
six hours and on lockfile changes; `pr-fast.yml` builds one only for a pull
request whose `uv.lock` or image script has no image. The key prefix is
`ci-image-v1-` plus a hash of `uv.lock` and `ci_image.sh`. Any failure in the
mount step unmounts it and the previous checkout path runs.

## Test selection on pull requests

`pr-fast.yml` runs the required PR check. For a changed Python module the
selector keeps the tests that read the module directly or through helpers,
package imports and fixtures. Within the changed source unit it also follows
imports inside functions. Limiting that search to the unit keeps dispatchers
from pulling in unrelated domains. Tests of unrelated sibling modules stay
in the full runs unless another changed path selects them.
Tests that mention source paths can audit whole folders and stay eligible.
Deleted files, package initializers and modules without a known reader retain
the broader unit selection. The static graph cannot see every dynamic import.
Changed tests, smoke, contracts, data pins and workflow checks keep their own
routes. Main and nightly run every domain. Develop uses its push diff.

The four PR runners read the same merge commit. Each uses the final selection
and assigns files in descending order of recorded seconds to the runner with
less work. Ties use file path, then runner file count and runner number.
Files without timings use the median positive time in the selection. Without
timings the split balances file counts. All selected nodes of a file stay
together. Only runner 1 checks generated pages. Each runner provisions its
own prerequisites. The required `Domain test aggregate` verifies all four verdicts
and compares the combined lists with the original selection. For local replay,
add `--runner-count 4 --runner N` to `select --pr`, with N from 1 to 4.
Omit `--runner` for the full list. Local two-part replay remains the default.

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

## Docs and atlas input checks

Ready pull requests call docs and atlas validation when recorded generator or atlas inputs change. Both also run nightly. Pages validates every main push and publishes only when publication inputs change. Duration-based PR test selection remains unchanged. Structure validation runs in the required Quality Gates job; the full structure suite remains on main and nightly.
