# Per-merge domain matrix pilot (22 Dec 2026)

Owner decision, 22 Dec 2026: CI speed first, run as a measured pilot. The
domain test matrix stops running on every merge to `main`. The client-identifier
and numeric-text scans move from after the merge to the pull request.

## What changed

| Item | Before | After |
| --- | --- | --- |
| Quality Gates by Domain (`quality-gates-by-domain.yml`) | Push to `main` and `develop`, manual dispatch | Push to `develop`, manual dispatch |
| Quality Gates (`quality-gates.yml`) | Pull request, push to `main` and `develop` | Pull request, push to `develop` |
| Client-identifier scan (`scripts/legal/check_identifiers.py`) | After merge only: `tests/legal` in the domain matrix and the nightly | Also on each pull request, on its changed files, in `Run Quality Gates`; a finding fails the check |
| Numeric-text scan (`scripts/legal/check_numeric_text.py`) | After merge only, as above | Also on each pull request, `HEAD^1` against the merge commit, in `Run Quality Gates`; an undeclared numeric change fails the check |
| Engineering register step | Every changed `.md` and `.rst` file | Deliverables only: `docs/reports/`, `docs/articles/` and `calc-*.md` pages, without plans or outlines |
| `quality_gates_cli` step and `uv pip install -e .` | In `Run Quality Gates` | Removed |
| `scripts/ci/main_health.py` | Needs push runs of both gate workflows on `main` | Needs the `repo-structure.yml` push run and the nightly |

Table 1: CI changes of this pilot.

Unchanged: the required pull request check `Domain test aggregate`
(`pr-fast.yml`), the required check `Run Quality Gates`, and `tests/legal` in
the nightly Full Matrix Sweep (shard `workflows`).

The scans run through `scripts/ci/pr_legal_scans.py`, which writes the wall
time of each scan to the job summary. A numeric change made on purpose (a
calculation fix) is declared with a commit trailer `Numbers-changed: <reason>`
in the last commit of the pull request (the job checks out the merge commit at
depth 2, so earlier commits are not visible); the scan then lists the change
without failing. On the 49
commits on `main` before this pilot, 19 changed a number in a JSON, YAML or CSV
file and would have needed the trailer, and 5 added an atlas `.parquet` file
that the identifier scan cannot read and that the uninspectable baseline does
not list. The identifier scan took 0.1 s to 0.9 s on the changed files of each
of the 15 most recent of those commits.

## Baseline, 20 to 22 Dec 2026 (58.6 h)

| Measure | Value |
| --- | --- |
| Quality Gates by Domain runs, one per push to `main` | 315 |
| Runs green | 0 |
| Runs failed / cancelled / pending | 146 / 108 / 61 |
| Jobs per run | about 24 |
| Self-hosted runner-hours per run | about 2.3 |
| Self-hosted runner-hours used by the 146 finished runs | 336 of about 700 available (12 runners) |
| Median delay from merge to result | 6.7 h |
| Nightly Full Matrix Sweep, delay from schedule to start, 22 Dec | still queued 3.5 h after its scheduled start |
| Quality Gates push runs on `main` passed | 315 of 315 |
| Engineering register step failures on pull requests | 11, of which 10 were words such as `safe`, `our` and `conservative` in plans and READMEs |

Table 2: baseline before the pilot.

## Measures this pilot is judged by

| Measure | Source | Direction sought |
| --- | --- | --- |
| Self-hosted runner-hours per day | Job durations of runs on self-hosted runners (Actions API, `runs/{id}/jobs`) | Down from about 137 per day (336 h in 58.6 h) |
| Delay from schedule to start of the nightly Full Matrix Sweep | `run_started_at` minus the cron time (07:17 UTC) of `full-matrix-sweep.yml` schedule runs | Down from 3.5 h or more |
| Pull request failures of `Run Quality Gates` | Conclusions of the `Run Quality Gates` job on pull request runs, by failing step | Register failures in plans and READMEs fall to zero; each scan failure is a finding to review |

Table 3: pilot measures.

The scan wall times in the job summary are read with the third measure. The
pilot is reviewed after one week of data; a reversal restores the push
triggers.
