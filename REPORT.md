> **Reworked by the spark manager, 25 Nov, to team option (c) (fleet-ops#577 7151766296).** Quality Gates by Domain keeps `push: [main, develop]` (touched shards on 3.11 still run on a push to main); only the Quality Gates 3.11/3.12 matrix stops on main pushes. The by-domain workflow and `docs/ci/flaky-register.md` are back at origin/main; `tests/workflows/test_ci_triggers.py` and `docs/ci/rerun-rules.md` updated to match. 196 trigger and contract tests pass; ruff clean. Sections below describe the first version.

# DM-1 · Main-push quality gates

A push to `main` now starts zero jobs in `Quality Gates` and `Quality Gates by Domain`. Both workflows filter pushes to `develop` at the trigger, before GitHub creates a run. The pull-request jobs build and test the head merged into the current base tip. The owner identified up-to-date, CLEAN pull requests as the merge prerequisite.

| Event | Quality Gates | Quality Gates by Domain |
| --- | --- | --- |
| Push to `main` | No run | No run |
| Push to `develop` | Python 3.11 and 3.12 | Touched domains, with the full fallback for an unavailable base |
| Pull request | Existing 3.11 matrix and aggregate | Existing domain selection, harness, aggregates and shadow checks |
| Manual dispatch | No trigger | Existing full-domain selection |

## Consumer and guard checks

- Repository searches covered workflow filenames, check names, `workflow_run` subscriptions, status/check API queries, badges, timing scripts, trigger assertions and push-lane documentation. No in-repository status or dashboard reader was found that requires either workflow's check on a main commit. The required PR check names remain `Run Quality Gates` and `Domain test aggregate`.
- Neither target contains an independent push-only guard. The report-provenance and engineering-register steps already run on the PR merge tree. The separate `Repository Structure` workflow retains its own main-push trigger.
- The timing collector requests pull-request runs of the domain workflow. The main-baseline reader requests `full-matrix-sweep.yml`. The flaky register can still validate historical main-push evidence while the nightly sweep supplies new evidence. The operating guidance in `docs/ci/rerun-rules.md` and `docs/ci/flaky-register.md` now describes these routes.
- Parsed YAML compared with `d87ca8b4` differed only by removing `main` from the two push branch lists. All 11 other workflow files matched the base byte for byte. The explicitly preserved `full-matrix-sweep.yml` still has a historical header comment describing a touched-domain run on a main push. Its actual triggers are the nightly schedule and manual dispatch.

## Assertion accounting

- In `tests/workflows/test_ci_triggers.py`, the push-branch equality from `test_pull_request_accepts_any_base` moved into `test_gate_push_branches`. Its four cases assert the exact branch lists for both changed workflows and for the atlas and Gmsh workflows. The original test retains every PR-filter assertion.
- `test_push_to_main_still_runs_the_touched_domains` became `test_push_to_develop_still_runs_the_touched_domains`. The old main-inclusion expectation became an exact develop-only push filter. Both original shell-routing assertions remain there, covering touched mode and the missing-base fallback.
- The draft-condition test now checks push job eligibility for every configured push branch. The required-check name test still covers a push, using `develop`, and the same three PR events. In `tests/contracts/test_o04_ecosystem_config.py` only the matrix comment changed. No test was dropped or skipped.

## Local verification

All measured invocations used `uv run --offline --no-project --python <interpreter> python -m pytest --durations=0 -p no:cacheprovider`, with this worktree's `src` on `PYTHONPATH`.

| Scope | Passed | Failed | Pytest elapsed |
| --- | ---: | ---: | ---: |
| Both touched test files, before | 192 | 0 | 22.87 s |
| Both touched test files, after | 196 | 0 | 22.47 s |
| Additional CI/workflow contracts, after | 462 | 0 | 69.73 s |

The before/after pair used the same Python 3.12.3 interpreter and pytest 8.4.2. Four explicit branch cases account for the additional tests. Before the workflow edits, the focused regression probe failed on both outdated quality-gate filters and the domain push expectation (3 failed, 2 passed).

The 462 additional cases came from these files:

- `tests/workflows/` — `test_sweep_parity.py`, `test_fast_gate_shadow.py`, `test_light_checkout.py`
- `tests/scripts/` — `test_detect_touched_domains.py`, `test_ci_baseline.py`, `test_step_timings.py`, `test_orphan_tests.py`, `test_reporting_ci_registration.py`
- `tests/contracts/` — `test_vba_credit.py`, `test_flaky_register_schema.py`, `test_test_environment_docs.py`

The first additional-contract run had 459 passes and 3 reporting-collection failures because its environment lacked Jinja2, Loguru and Plotly. The full 462-case group then passed on Python 3.12.15 with those dependencies and pytest 8.4.2. Both runs used this checkout.

The supplied 122 runner-hours over three days and 44 merged commits are historical context. Actual hosted savings, live merge settings and off-repository consumers were not independently verified. The local timings measure contract verification. The CI saving comes from eliminating the two workflow runs per main push.
