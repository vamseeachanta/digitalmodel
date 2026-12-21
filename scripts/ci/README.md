# Main health and workflow times

Of 30 domain runs, 23 were cancelled and the remaining seven failed. Each push selected changes since its own predecessor, so a later run could not recover a cancelled range. Separate run IDs keep pending and running checks independent. The push selector also looks back to the last finished run to cover interruptions. The fast gate now follows generator inputs, command arguments, prerequisites, published files and sidecars as well as the source trace. A base change reruns selection. Pages waits for freshness checks before its single strict build.

A local five-path selection benchmark found the same nine matches in 0.26 seconds, down from 8.90 seconds by searching only test modules and manifests. This measures the path lookup alone. Allow about 3 minutes for a typical PR. Broad changes and regeneration can exceed that. Every push now consumes its full runner time. The full matrix still runs once nightly. The changes for #5482 are tracked separately.

Run `python3.12 scripts/ci/main_health.py` with GitHub CLI access. The command prints one JSON record. Exit 0 requires successful push workflows at the current main commit and a successful scheduled run started within 36 hours. This allows 12 hours for scheduling delays. Exit 1 includes incomplete checks and lookup errors. Both normal and `--dry-run` modes are read-only. The log lists test identifiers found in failed job logs, which can be incomplete after a timeout or log expiry. The nightly commit may differ from the current commit.

## Pull request timing on the same changes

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
to main or develop keeps its own checks because it covers a separate diff.
The nightly full matrix still checks every domain.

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
