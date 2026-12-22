# PR check times

Measured: 2026-12-21T21:45:21.168436+00:00

Sample: latest 100 completed pull_request workflow runs targeting main, newest-created first; latest attempt only.
Required checks from the live main branch rules: Domain test aggregate, Run Quality Gates.

Method: read-only gh api; paginated runs and attempt jobs. Empty PR associations are resolved through the commit/pulls endpoint (current base).
Base attribution for missing associations is approximate: another PR sharing the commit may match; historical event-time base is unavailable.
For reruns, run_started_at replaces workflow creation as the attempt anchor; rerun enqueue time is unavailable. New collections freeze a creation/completion cutoff and deduplicate IDs.
Workflow queue = creation to first executed job start; runtime = first start to last job completion, including dependent-job waits.
Job queue = job creation to start (may include dependency wait); runtime = completion minus start. GitHub does not expose pure runner queue separately.
Skipped jobs and workflows without executed jobs are excluded from timings, counted below. Failed/cancelled executions remain included; these are not successful-only latency claims.
Seconds; median and nearest-rank p90. No sum of parallel runtimes. Required path = workflow creation to required-job completion, including prerequisites.
Rerun: `python scripts/ci/pr_check_times.py --repo OWNER/REPO`; optional `--snapshot FILE` saves evidence; `--input FILE` renders it offline.

| Workflow | n | Queue median | Queue p90 | Run median | Run p90 |
|---|---:|---:|---:|---:|---:|
| PR docs and atlas inputs | 15 | 8.0 | 32.0 | 145.0 | 191.0 |
| PR fast gate | 15 | 7.0 | 58.0 | 137.0 | 277.0 |
| Quality Gates | 16 | 9.0 | 23.0 | 63.5 | 80.0 |
| Text Encoding | 25 | 8.0 | 22.0 | 44.0 | 50.0 |

| Job | n | Queue median | Queue p90 | Run median | Run p90 |
|---|---:|---:|---:|---:|---:|
| PR docs and atlas inputs / Build API Docs / docs | 8 | 21.0 | 41.0 | 142.0 | 160.0 |
| PR docs and atlas inputs / paths | 15 | 8.0 | 31.0 | 10.0 | 13.0 |
| PR fast gate / Domain test aggregate | 15 | 7.0 | 22.0 | 4.0 | 8.0 |
| PR fast gate / PR tests (runner 1) | 15 | 7.0 | 58.0 | 88.0 | 267.0 |
| PR fast gate / PR tests (runner 2) | 15 | 10.0 | 58.0 | 98.0 | 203.0 |
| Quality Gates / Run Quality Gates | 16 | 9.0 | 22.0 | 63.5 | 80.0 |
| Text Encoding / Text encoding on changed Python lines | 25 | 7.0 | 22.0 | 44.0 | 50.0 |

| Required completion path | n | Median | p90 |
|---|---:|---:|---:|
| PR fast gate / Domain test aggregate | 15 | 149.0 | 282.0 |
| Quality Gates / Run Quality Gates | 16 | 79.5 | 90.0 |

Four-runner sensitivity (n=15): median 123.5 s, p90 210.5 s.
For each original runner, subtract half its selected-test step from its completion; take the later adjusted completion and retain the observed aggregate lag.
This optimistic estimate holds queues and other work fixed. Extra setup, serial files, generated pages and changed queue contention can erase the saving. It is not a measured speedup.

| Last-finishing test runner step | n | Median | p90 |
|---|---:|---:|---:|
| Run the selected tests | 15 | 53.0 | 123.0 |
| Checkout the merge commit | 15 | 26.0 | 27.0 |
| Install uv and Python 3.12 (with cache) | 15 | 20.0 | 22.0 |

| Job / step | n | Median | p90 |
|---|---:|---:|---:|
| PR docs and atlas inputs / Build API Docs / docs / Brand token guard | 8 | 0.0 | 1.0 |
| PR docs and atlas inputs / Build API Docs / docs / Build docs unless Pages builds the artifact | 7 | 15.0 | 18.0 |
| PR docs and atlas inputs / Build API Docs / docs / Complete job | 8 | 0.0 | 1.0 |
| PR docs and atlas inputs / Build API Docs / docs / Generated HTML freshness | 8 | 77.0 | 85.0 |
| PR docs and atlas inputs / Build API Docs / docs / Install uv | 8 | 7.0 | 9.0 |
| PR docs and atlas inputs / Build API Docs / docs / Post Install uv | 7 | 0.0 | 1.0 |
| PR docs and atlas inputs / Build API Docs / docs / Post Run actions/checkout@11d5960a326750d5838078e36cf38b85af677262 | 8 | 0.0 | 1.0 |
| PR docs and atlas inputs / Build API Docs / docs / Post Run actions/setup-node@49933ea5288caeca8642d1e84afbd3f7d6820020 | 7 | 0.0 | 0.0 |
| PR docs and atlas inputs / Build API Docs / docs / Post Set up Python | 7 | 0.0 | 0.0 |
| PR docs and atlas inputs / Build API Docs / docs / Run actions/checkout@11d5960a326750d5838078e36cf38b85af677262 | 8 | 27.0 | 30.0 |
| PR docs and atlas inputs / Build API Docs / docs / Run actions/setup-node@49933ea5288caeca8642d1e84afbd3f7d6820020 | 8 | 4.0 | 5.0 |
| PR docs and atlas inputs / Build API Docs / docs / Set up Python | 8 | 0.5 | 1.0 |
| PR docs and atlas inputs / Build API Docs / docs / Set up job | 8 | 2.0 | 2.0 |
| PR docs and atlas inputs / Build API Docs / docs / Validate docs routing | 8 | 4.0 | 5.0 |
| PR docs and atlas inputs / Build API Docs / docs / Validate structure standard links | 8 | 3.5 | 4.0 |
| PR docs and atlas inputs / paths / Complete job | 15 | 0.0 | 0.0 |
| PR docs and atlas inputs / paths / Post Run actions/checkout@11d5960a326750d5838078e36cf38b85af677262 | 15 | 0.0 | 1.0 |
| PR docs and atlas inputs / paths / Post Run astral-sh/setup-uv@d0cc045d04ccac9d8b7881df0226f9e82c39688e | 15 | 1.0 | 2.0 |
| PR docs and atlas inputs / paths / Run actions/checkout@11d5960a326750d5838078e36cf38b85af677262 | 15 | 2.0 | 2.0 |
| PR docs and atlas inputs / paths / Run astral-sh/setup-uv@d0cc045d04ccac9d8b7881df0226f9e82c39688e | 15 | 1.0 | 2.0 |
| PR docs and atlas inputs / paths / Run uv run --no-project --with pyyaml==6.0.2 python scripts/ci/pr_workflows.py | 15 | 2.0 | 2.0 |
| PR docs and atlas inputs / paths / Set up job | 15 | 1.0 | 2.0 |
| PR fast gate / Domain test aggregate / Complete job | 15 | 0.0 | 0.0 |
| PR fast gate / Domain test aggregate / Download both test reports | 15 | 1.0 | 1.0 |
| PR fast gate / Domain test aggregate / Set up job | 15 | 1.0 | 2.0 |
| PR fast gate / Domain test aggregate / Verify both results and the combined selection | 15 | 0.0 | 1.0 |
| PR fast gate / PR tests (runner 1) / Checkout the merge commit | 15 | 27.0 | 28.0 |
| PR fast gate / PR tests (runner 1) / Complete job | 15 | 0.0 | 0.0 |
| PR fast gate / PR tests (runner 1) / Fetch the history of main | 6 | 10.0 | 11.0 |
| PR fast gate / PR tests (runner 1) / Install Gmsh runtime libraries | 3 | 7.0 | 19.0 |
| PR fast gate / PR tests (runner 1) / Install uv and Python 3.12 (with cache) | 15 | 20.0 | 22.0 |
| PR fast gate / PR tests (runner 1) / Open the browser once before the report tests | 1 | 49.0 | 49.0 |
| PR fast gate / PR tests (runner 1) / Post Checkout the merge commit | 15 | 0.0 | 1.0 |
| PR fast gate / PR tests (runner 1) / Post Install uv and Python 3.12 (with cache) | 10 | 0.0 | 1.0 |
| PR fast gate / PR tests (runner 1) / Read the nightly test budget | 15 | 1.0 | 2.0 |
| PR fast gate / PR tests (runner 1) / Run the selected tests | 15 | 22.0 | 123.0 |
| PR fast gate / PR tests (runner 1) / Select test files | 15 | 9.0 | 11.0 |
| PR fast gate / PR tests (runner 1) / Set up job | 15 | 1.0 | 2.0 |
| PR fast gate / PR tests (runner 1) / Upload selection and results | 15 | 1.0 | 1.0 |
| PR fast gate / PR tests (runner 2) / Checkout the merge commit | 15 | 26.0 | 28.0 |
| PR fast gate / PR tests (runner 2) / Complete job | 15 | 0.0 | 0.0 |
| PR fast gate / PR tests (runner 2) / Fetch the history of main | 1 | 10.0 | 10.0 |
| PR fast gate / PR tests (runner 2) / Install Gmsh runtime libraries | 6 | 8.5 | 26.0 |
| PR fast gate / PR tests (runner 2) / Install uv and Python 3.12 (with cache) | 15 | 20.0 | 21.0 |
| PR fast gate / PR tests (runner 2) / Open the browser once before the report tests | 1 | 23.0 | 23.0 |
| PR fast gate / PR tests (runner 2) / Post Checkout the merge commit | 15 | 0.0 | 1.0 |
| PR fast gate / PR tests (runner 2) / Post Install uv and Python 3.12 (with cache) | 12 | 0.0 | 0.0 |
| PR fast gate / PR tests (runner 2) / Read the nightly test budget | 15 | 1.0 | 3.0 |
| PR fast gate / PR tests (runner 2) / Run the selected tests | 15 | 46.0 | 111.0 |
| PR fast gate / PR tests (runner 2) / Select test files | 15 | 7.0 | 10.0 |
| PR fast gate / PR tests (runner 2) / Set up job | 15 | 2.0 | 2.0 |
| PR fast gate / PR tests (runner 2) / Upload selection and results | 15 | 1.0 | 2.0 |
| Quality Gates / Run Quality Gates / Check engineering register changes | 16 | 0.0 | 1.0 |
| Quality Gates / Run Quality Gates / Check report provenance ratchet | 16 | 0.0 | 1.0 |
| Quality Gates / Run Quality Gates / Checkout code | 16 | 26.0 | 29.0 |
| Quality Gates / Run Quality Gates / Complete job | 16 | 0.0 | 0.0 |
| Quality Gates / Run Quality Gates / Create reports directory | 16 | 0.0 | 0.0 |
| Quality Gates / Run Quality Gates / Install dependencies | 16 | 14.0 | 23.0 |
| Quality Gates / Run Quality Gates / Install uv (with cache) | 16 | 8.0 | 9.0 |
| Quality Gates / Run Quality Gates / Post Checkout code | 16 | 0.0 | 1.0 |
| Quality Gates / Run Quality Gates / Post Install uv (with cache) | 16 | 0.0 | 1.0 |
| Quality Gates / Run Quality Gates / Post Set up Python | 16 | 0.0 | 0.0 |
| Quality Gates / Run Quality Gates / Run Quality Gates | 16 | 7.0 | 9.0 |
| Quality Gates / Run Quality Gates / Set up Python | 16 | 0.0 | 1.0 |
| Quality Gates / Run Quality Gates / Set up job | 16 | 2.0 | 3.0 |
| Quality Gates / Run Quality Gates / Summarize PR results | 16 | 0.0 | 0.0 |
| Quality Gates / Run Quality Gates / Upload coverage reports | 16 | 0.0 | 1.0 |
| Quality Gates / Run Quality Gates / Upload quality gate results | 16 | 1.0 | 2.0 |
| Quality Gates / Run Quality Gates / Validate repository structure | 16 | 1.0 | 1.0 |
| Text Encoding / Text encoding on changed Python lines / Check changed text calls | 25 | 2.0 | 3.0 |
| Text Encoding / Text encoding on changed Python lines / Complete job | 25 | 0.0 | 0.0 |
| Text Encoding / Text encoding on changed Python lines / Post Run actions/checkout@11d5960a326750d5838078e36cf38b85af677262 | 25 | 0.0 | 1.0 |
| Text Encoding / Text encoding on changed Python lines / Post Run actions/setup-python@a26af69be951a213d495a4c3e4e4022e16d87065 | 25 | 0.0 | 1.0 |
| Text Encoding / Text encoding on changed Python lines / Post Run astral-sh/setup-uv@d4b2f3b6ecc6e67c4457f6d3e41ec42d3d0fcb86 | 25 | 2.0 | 3.0 |
| Text Encoding / Text encoding on changed Python lines / Run actions/checkout@11d5960a326750d5838078e36cf38b85af677262 | 25 | 29.0 | 31.0 |
| Text Encoding / Text encoding on changed Python lines / Run actions/setup-python@a26af69be951a213d495a4c3e4e4022e16d87065 | 25 | 0.0 | 1.0 |
| Text Encoding / Text encoding on changed Python lines / Run astral-sh/setup-uv@d4b2f3b6ecc6e67c4457f6d3e41ec42d3d0fcb86 | 25 | 2.0 | 4.0 |
| Text Encoding / Text encoding on changed Python lines / Set up job | 25 | 1.0 | 2.0 |
| Text Encoding / Text encoding on changed Python lines / Test the checker | 25 | 3.0 | 5.0 |

Workflows with no executed jobs: {"PR base change": 2, "PR docs and atlas inputs": 9, "PR fast gate": 9, "Quality Gates": 9}

Skipped jobs: {"PR base change / Gates on the new base": 2, "PR base change / Tests on the new base": 2, "PR docs and atlas inputs / Build API Docs": 16, "PR docs and atlas inputs / Parametric atlas drift": 24, "PR docs and atlas inputs / paths": 9, "PR fast gate / Domain test aggregate": 9, "PR fast gate / PR tests (runner ${{ matrix.runner }})": 9, "Quality Gates / Run Quality Gates": 9}

Excluded jobs with incomplete timestamps: {"50900245760 / PR tests (runner 1)": 1}

Conclusions: {"failure": 8, "skipped": 29, "success": 63}

Run IDs: 50905968948, 50905968997, 50905969061, 50904664263, 50904663887, 50904664064, 50904663949, 50902697094, 50902697049, 50902697011, 50902697100, 50901621082, 50901621276, 50901621138, 50901621096, 50900263545, 50900263491, 50900263419, 50900263310, 50900259358, 50900259265, 50900259090, 50900259249, 50900245667, 50900245866, 50900245760, 50900245763, 50900238529, 50900238551, 50900238556, 50900231684, 50900231667, 50900231651, 50900231756, 50900003296, 50900003464, 50900002760, 50900003112, 50899866263, 50899866184, 50899866359, 50899866373, 50899488547, 50899488253, 50899488484, 50899488181, 50899337072, 50899337570, 50899337176, 50899337063, 50898275867, 50898275865, 50898275781, 50898275870, 50897077962, 50897078403, 50897077917, 50897078016, 50896458378, 50896458299, 50896458288, 50896458377, 50896144552, 50896144817, 50896144775, 50896144903, 50895969809, 50895969628, 50895969747, 50895969700, 50895942873, 50895942791, 50895942766, 50895942885, 50895119591, 50895112017, 50894897562, 50894897604, 50894897556, 50894897578, 50894882106, 50894882121, 50894882088, 50894881977, 50894869822, 50894869788, 50894869774, 50894869991, 50894863419, 50894863368, 50894863364, 50894863398, 50894855618, 50894855667, 50894855595, 50894855641, 50893434157, 50893434173, 50893434179, 50893434151

## Findings and change, 2026-12-21

The required critical path is **Domain test aggregate** through the slower PR test runner: median **149 s**, p90 **282 s**. Run Quality Gates completes at median **79.5 s**, p90 **90 s**. These distributions have different samples and are not paired by PR head. Optional docs builds can finish later; the table above includes them.

The three largest recurring costs on the last-finishing test runner are:

1. Selected tests: **53 s median / 123 s p90** (15 executions). The step includes environment setup and serial pytest groups, so its full duration is not parallelizable test work.
2. Full merge checkout: **26 s / 27 s** (15 executions). Selected tests can read repository data and history; removing checkout content requires separate coverage evidence.
3. Cached uv/Python setup: **20 s / 22 s** (15 executions). A sampled successful job restored a 760,124,293-byte archive; download took about four seconds and extraction about thirteen. Source: workflow run 50902697094, job 157126961732, read through `gh api` job logs. Browser warmup was another 49 s on one critical runner, too small a sample for a recurring-cost claim.

The change expands the test partition from two to four runners using the same duration-based assignment. File nodes remain together; extras, isolated groups, smoke tests, contracts, slow-test policy and nightly coverage are preserved. Generated pages run once, on runner 1. The required aggregate reads all four selection/result pairs with the Python standard library and rejects missing reports, duplicate or omitted selections, mismatched counts, unsuccessful runner status or failed verdicts. No test or check is removed or deferred by this change. Local two-runner replay remains the default; hosted runs explicitly request four.

The step-based sensitivity predicts **123.5 s median / 210.5 s p90**, versus **149 / 282 s**. This assumes each original runner's selected-test step halves and all other timing stays fixed, then recomputes the parallel maximum per run. It is an optimistic estimate, not a demonstrated speedup. Four runners repeat checkout/setup and increase runner consumption; additional queue pressure, indivisible tests and serial page generation can reduce or eliminate the saving. The approximately 120-second target is not established at p90.

Validation: **131 passed, 130 deselected in 7.41 s**, one pytest invocation with plugin autoload disabled. This includes five measurement tests, ten focused workflow tests and 116 selector/gate tests. The four-runner coverage test compares the combined final selection with the unsplit selection and preserves each test's group rules and single page execution. The executed aggregate rejects failed/cancelled/skipped runners, missing reports and a duplicate selection. UTF-8/LF and `git diff --check` are checked separately.

Gaps: no hosted run of the change, no full-suite run, and no observed head-to-main latency because this task leaves changes uncommitted. Two existing integration tests that write Git metadata were excluded. One existing budget integration test failed because its nested pytest requires the timeout plugin while autoload is disabled; it was excluded from the final focused run. The initial temporary-directory permission errors were resolved with a writable test directory. One API response included an incomplete duplicate runner record, listed above; its completed counterpart and aggregate are included. All 100 sampled runs have attempt 1 and unique IDs. Base attribution through commit associations cannot prove the historical base for an empty association.

For continued measurement, rerun the script after the next 100 completed PR workflow runs and compare required completion-path median/p90, failure rate and runner consumption. The script regenerates the tables and sensitivity; this dated interpretation describes only this baseline. Record actual latest-ready-head-to-merge duration separately when changes can be merged; workflow duration alone does not establish branch-to-main time.

## Checkout, setup and slow tests, 2026-12-21 (follow-up)

Each PR test runner spent **26 s** on the full checkout and then **20 s** restoring uv (median, last-finishing runner, table above). Of the restore, about 4 s is the download of the 760,124,293-byte cache and about 13 s is extraction. The environment build that follows takes under 1 s for 313 packages (run 50913193672), so a separately cached prebuilt environment would save little. The restore itself is the cost.

**Change 1: checkout runs beside the uv restore.** The runner copies the root files only (uv.lock, uv.toml, pyproject.toml; a blob-less depth-1 fetch, about 1 s). It then starts the depth-2 fetch of the merge commit in the background and restores uv from that copy. Before selection it waits for the full tree and checks that HEAD is the merge commit and the work tree is clean. Every test still sees the whole tree. Expected saving per runner: the shorter of the two steps, less the copy, about 15 to 19 s, and every runner saves it. CPU and disk contention between `git index-pack`, the checkout and the cache extraction can reduce it. The saving is not established until measured.

**Rejected: light checkout per runner.** `docs/domains` is 1,358 MB of the 1,684 MB tree. The rule of `tests/workflows/test_light_checkout.py` was applied to each runner's selected test inputs and the `digitalmodel` modules they import when loaded. It leaves out no runner: **0 of 64** runner selections, rebuilt from 16 recent PR selections split four ways. Every runner imports a module that names `docs/domains`, and the always-run contract `tests/docs/test_digitalmodel_routing_contract.py` reads it. A blob-less root-only clone widened to the full tree took **78.7 s**, against **27.5 s** for a depth-2 clone, measured on one workstation on 2026-12-21. The server packs an explicit list of 20,871 objects more slowly than a whole commit.

**Change 2: the slow-test budget reaches the PR gate.** The budget (#5526, 20 Dec) deselects exact test IDs above their limit on PRs. It was published only when every nightly shard passed. No scheduled sweep passed from 18 to 21 Dec, so no budget was ever published and every PR ran every slow test. Now:

- a sweep publishes the budget when every shard wrote its JUnit report, test failures included. Failed tests are not listed and stay on the PR gate. A shard without a report stops the measurement, and nothing is published;
- the PR gate reads the newest budget among the scheduled sweeps on main of the last seven days.

**Change 3: 10 s limit.** `integration_seconds` falls from 20 to 10 (`unit_seconds` stays 2). Every test above 10 s on the PR path now runs nightly only, except the mandatory lists: smoke tests, repository contracts, `slow_tests.txt` and the security, credential and privacy patterns in `scripts/ci/test_budget.toml`. In the sampled JUnit reports of 16 recent PR runs, the longest mandatory-list case took 3.9 s (`tests/contracts/test_mcp_ported_functions.py`). Cases above 10 s in those reports: `test_line_pipe_sweep::test_complete_grid_and_schedule_aliases` (19.1 s), `test_report_overflow_1625::test_wide_table_and_many_chips_do_not_widen_the_page` (19.0 s) and `test_reporting_ci_registration::test_reporting_folder_really_collects_required_modules[None]` (11.5 s). Each runs on PRs only until the first budget that lists it.

**Every test still runs somewhere.** The budget is built from the nightly JUnit reports, so each listed ID ran in that sweep. The nightly shards do not load `budget_plugin` (`test_nightly_budget_reaches_only_the_pull_request_gate`). A run without the PR marker filter keeps every deferred case (`test_budget_defers_only_exact_cases_and_nightly_runs_them`). Contracts and explicit nodes never read the budget (`test_budget_never_filters_explicit_nodes_or_contracts`).

Estimate before hosted measurement: required path median about 149 to 133 s from change 1. The p90 (282 s) depends on the selected-test step (123 s p90), which changes 2 and 3 cut once a nightly publishes a budget. That size is not established until a budget exists. Re-measure with `scripts/ci/pr_check_times.py` after at least five hosted runs of this change.
