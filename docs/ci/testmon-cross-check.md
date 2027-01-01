# pytest-testmon as a fast-gate cross-check (issue #5806)

Measured 23 Dec 2026 (batch c171) on five pull requests merged to main from 21 to 22 Dec 2026.

## Answer

**Recommendation: adopt pytest-testmon as an optional cross-check beside the fast gate. Do not let it replace or narrow `scripts/ci/fast_gate.py`.**

- Across the five pull requests, 16 tests that pass at the base commit failed once the pull request's changes outside `tests/` were applied. The replay keeps the base tests, so it does not show that these 16 failed after merge. The fast gate caught 14 and testmon caught 11. Together they caught all 16.
- testmon missed 5 of these failures: 4 in #5677 and 1 in #5682. Neither pull request would have passed a testmon-only run, because both testmon runs exited 1 ([pytest: tests failed](https://docs.pytest.org/en/stable/reference/exit-codes.html)). In #5677 testmon caught the other 6. In #5682 it caught none of the regressions, and the JSON does not record which test failed. The replay therefore shows five missed failures, not a pull request that testmon alone would have passed.
- The gate missed 2 failures and testmon caught both. They were the hull-wastage goldens broken by #5722. They reached main and needed a follow-up pull request, #5758. The gate missed them because the ownership map omits this dependency (see [Gate miss](#gate-miss-on-5722)).
- The gate ran 10,678 tests and testmon ran 846. The gate ran 12.62 times as many tests. Across the five runs testmon took 158.1 s against 132.7 s for the gate. The timings do not separate collection from execution.
- The optional `make testmon-check` target added here changes no default, no CI job and no dependency.

This replay does not meet the promotion rule proposed in #5806. The rule requires 30 days of shadow data with no regression that testmon misses and the gate catches. The five replays contain five such misses.

## Results

| PR | Change | Scope targets | Breaks | Fast gate: tests / s / caught | testmon: tests / s / caught | Missed by testmon | Missed by gate |
|---|---|---:|---:|---|---|---:|---:|
| #5729 | ISO 19901-1 spreading factor (`morison.py`, register YAML) | 55 | 0 | 956 / 20.2 / 0 | 20 / 8.3 / 0 | 0 | 0 |
| #5722 | DNV-RP-C201 kappa branches, flat-bar fET (numbers change) | 422 | 3 | 2259 / 21.3 / 1 | 381 / 22.5 / 3 | 0 | 2 |
| #5751 | hull_library orchestration reports partial failures | 590 | 2 | 1149 / 14.3 / 2 | 130 / 23.6 / 2 | 0 | 0 |
| #5677 | rope catalogue EA from maker elongation (CSV, numbers move) | 626 | 10 | 652 / 18.5 / 10 | 97 / 82.6 / 6 | 4 | 0 |
| #5682 | chain mass per metre, FPSO mooring atlas rebuilt | 206 | 1 | 5662 / 58.4 / 1 | 218 / 21.1 / 0 | 1 | 0 |
| **Total** | | | **16** | **10,678 / 132.7 / 14** | **846 / 158.1 / 11** | **5** | **2** |

Table 1. Non-skipped tests, wall time in seconds and regressions caught per selector. Each selector ran once per replay under Python 3.12 with 4 xdist workers on 4 CPUs, `-m "not slow"` and a 60 s per-test timeout. Times exclude CI setup and the testmon database build.

The JSON fields `scope_files`, `gate_files` and `files` count pytest targets. A target can be a file or an individual test node. For example, #5722 selected 87 gate targets across 84 files because four workflow nodes share one file. Scope includes targets missing at B. The reference and testmon runs used 48, 418, 587, 625 and 195 targets (55−7, 422−4, 590−3, 626−1 and 206−11).

Tests missed by testmon:

- #5677: `test_aqwa_reference_data::test_q12_stiffness_reproduces_the_published_elongation` at B reads only `rope.csv`, through `importlib.resources`, and #5677 changed that file. testmon tracks Python code, not data files, so a CSV change alone does not select it.
- #5677: `test_berth_stiffness_example::test_hmpe_lines_are_flagged_as_estimates`, `test_berth_stiffness_example::test_table_values` and `test_berth_worked_example::test_key_results`. Their fixtures load `examples/mooring/berth_stiffness_ropes.py` and `examples/mooring/berth_worked_example.py` in-process with `exec_module` and call `compute()`. Both scripts reach `berth_stiffness.py`, which the pull request changed together with the rope CSV files. The JSON records failures caught, without per-test selection traces. The reason for these three misses is not established.
- #5682: `test_fpso_atlas_query_current_4354::test_shipped_query_interpolates_instead_of_escalating`. It reads `atlases/fpso_mooring_full/` files (`default.txt` and `grid.parquet`) directly. A separate test reads the manifest. The pull request changed those files and no Python file that the test imports. The gate selected it because the pull request also changed the test file itself. Rerunning `fast_gate.py select --pr --base ff7b410a --head 31bc8da9` gives the reason "changed test file (not yet in OWNERS.toml)" and 206 selected targets at `05899b073`, matching the run. In the replay the test stays at its base version.

Tests missed by the gate:

- #5722: `hull_wastage_screen/test_survey.py::test_synthetic_survey_golden` and `hull_wastage_screen/test_workflow.py::test_example_workflow`. Both fail at merge commit `7924088f` and pass on current main after #5758 ("update goldens to the #5722 C201 flat-bar fET result").

Other costs:

- Building the database took 1.6 to 2.3 times as long as the reference run, which is the whole scope on the changed tree without testmon. The lowest is #5722 at 109.3 s against 67.4 s, and the highest is #5751 at 540.4 s against 236.1 s. The other three are 1.8 (#5729), 2.1 (#5677) and 2.0 (#5682). In CI it would come from a cache kept on main.
- testmon also re-runs every test that failed on its previous run. Locally this means a red test stays selected until it passes.

## Method

The script is `scripts/oss_pilots/testmon_vs_fast_gate.py`, unchanged from #5807. For each merge commit M with base B = M^1:

1. Run `fast_gate.py select --pr --base B --head M` with the gate at `05899b073`, the parent of the pilot report. The gate regenerates ownership in memory and uses tracked tests in that checkout.
2. Start with the selected targets. Count targets outside the gate's `whole` list by top-level test directory. At 3 or more, add every `test_*.py` under that directory at B, except in `contracts`, `scripts`, `docs` and `workflows`. In #5682 this would add 925 targets to the 206 selected, giving 1,131 targets. The pilot used `--dir-min 1000` to fit a 10-minute foreground run, limiting testmon to the gate's 206 targets.
3. Build the testmon database over the scope at B.
4. Apply changes outside `tests/` and keep the tests at B. This checks whether each selector catches failures of the original tests, including those that pin a superseded value.
5. Run the scope without testmon as the reference, then the gate targets, then the scope under `pytest --testmon-forceselect`.

A regression here passes at B and fails in the reference run. A selector catches it if the same test fails in that selector's run. The [run summaries](testmon-cross-check-results.json) give the counts and failure sets. The pilot script emits the measurements. The combined record also identifies each PR and its `dir_min`.

Gate targets missing at B numbered 7 of 55 for #5729, 4 of 87 for #5722, 3 of 51 for #5751, 1 of 34 for #5677 and 11 of 206 for #5682. Each PR added one test file among these. The other missing files reached main after B. The pilot excluded all missing targets before invoking pytest. The pull requests mix numerical changes in Python, CSV data, atlases and orchestration code.

Environment notes:

- pytest-testmon 2.4.2 with coverage 7.18.0. The `test` extra pins coverage 7.3.2, which testmon 2.4.2 cannot use (#5806).
- `tests/workflows/test_durable_workflows.py` failed to collect until `scrapy` was installed. It is a dependency of the assetutilities git tag and is missing when assetutilities is installed with `--no-deps`.
- `uv run --with` cannot override the coverage pin within one resolution, and `uv run` without `--frozen` rewrote `uv.lock`. The optional target therefore builds its own virtual environment with `uv pip install --override`. The override file also pins `wkhtmltopdf==0.2`, because that release is yanked and assetutilities requires it.

## Gate miss on #5722

`src/digitalmodel/hull_wastage_screen/buckling.py` imports `digitalmodel.structural.structural_analysis.panel_buckling` at module level. `screen.py` reaches `buckling.py` through a function-level import (`from .buckling import buckling_screen`, line 301 at 7924088f). On main, the `[sources."src/digitalmodel/structural/structural_analysis/"]` entry of `tests/OWNERS.toml` lists no `hull_wastage_screen` test. A change to `panel_buckling.py` therefore does not select the hull-wastage goldens. For this workflow the gate selected `test_workflow_registry[hull-wastage-screen]`. Its individual outcome is not established by the run summaries.

`scripts/ci/generate_owners.py` follows function-local source imports only within the unit being narrowed. The import inside `screen.py` lies outside the structural analysis unit. A separate issue for the mapping should be opened. It is a change to a required gate and needs its own review.

## Optional wiring

```bash
make testmon-check TESTMON_ARGS="tests/scripts/test_oss_pilot_testmon.py"
make testmon-check TESTMON_ARGS="tests/structural tests/asset_integrity"
```

The target marks `.venv-testmon` ready only after installation succeeds, so a failed install retries on the next run. It builds the environment with the `test` extra, the pinned assetutilities tag, pytest-testmon 2.4.2 and coverage 7.10 or later. It then runs `pytest --testmon-forceselect -m "not slow" -p no:randomly -n logical`. `.testmondata*` and `.venv-testmon/` are git-ignored. The target is not a prerequisite of `fast-check`, `full-check` or any workflow, and `pyproject.toml` and `uv.lock` are unchanged.

Use it after `make fast-check`, not instead of it. Treat any test that testmon selects and the gate leaves out as a possible gate gap.

## Next step (advice)

- The shadow job proposed in #5806 should report the set difference: tests testmon selects that the gate does not. Check each failure against the base and the gate selection before attributing it to an ownership gap.
- testmon selection should never remove a test from the gate.

## Nightly shadow (#8761)

`.github/workflows/testmon-shadow.yml` runs `make testmon-check TESTMON_WORKERS=auto` over `tests` nightly on main and uploads `.testmondata` as the `testmondata` artifact (kept 7 days). It requires no check and its pytest exit status goes to the step summary only; the Full Matrix Sweep still reports test failures.

`scripts/ci/testmon_shadow.py` compares a fast-gate selection with `pytest --testmon-forceselect --collect-only --verbosity=-1` output and writes the tests testmon selects whose file or node the gate left out. It reads the selection and never writes it, so testmon removes no test from the gate. Running it on each pull request against the nightly database is the next step; promotion still needs 30 days of shadow data.
