# pytest-testmon as a fast-gate cross-check (issue #5806)

Measured 23 Dec 2026 (batch c171) on five pull requests merged to main from 21 to 22 Dec 2026.

## Answer

**Recommendation: adopt pytest-testmon as an optional cross-check beside the fast gate. Do not let it replace or narrow `scripts/ci/fast_gate.py`.**

- Across the five pull requests, 16 tests that pass at the base commit failed once the pull request's changes outside `tests/` were applied. The replay keeps the base tests, so it does not show that these 16 failed after merge. The fast gate caught 14 and testmon caught 11. Together they caught all 16.
- testmon missed 5 of these failures: 4 in #5677 and 1 in #5682. Neither pull request would have passed a testmon-only run, because both testmon runs exited 1 ([pytest: tests failed](https://docs.pytest.org/en/stable/reference/exit-codes.html)). In #5677 testmon caught the other 6. In #5682 it caught none of the regressions, and the JSON does not record which test failed. The replay therefore shows five missed failures, not a pull request that testmon alone would have passed.
- The gate missed 2 failures and testmon caught both. They were the hull-wastage goldens broken by #5722. They reached main and needed a follow-up pull request, #5758. Their cause is a gap in the generated `tests/OWNERS.toml`, and that gap is still on main (see [Gate miss](#gate-miss-on-5722)).
- testmon ran 846 tests where the gate ran 10,678, about 13 times fewer. It was not faster overall: 158.1 s against 132.7 s summed over the five runs. Collecting the widened scope costs more time than the skipped tests save.
- The optional `make testmon-check` target added here changes no default, no CI job and no dependency.

The promotion rule proposed in #5806 cannot be met. It allows promotion after 30 days of shadow data with no regression that testmon misses and the gate catches, and this sample already has five.

## Results

| PR | Change | Scope files | Breaks | Fast gate: tests / s / caught | testmon: tests / s / caught | Missed by testmon | Missed by gate |
|---|---|---:|---:|---|---|---:|---:|
| #5729 | ISO 19901-1 spreading factor (`morison.py`, register YAML) | 55 | 0 | 956 / 20.2 / 0 | 20 / 8.3 / 0 | 0 | 0 |
| #5722 | DNV-RP-C201 kappa branches, flat-bar fET (numbers change) | 422 | 3 | 2259 / 21.3 / 1 | 381 / 22.5 / 3 | 0 | 2 |
| #5751 | hull_library orchestration reports partial failures | 590 | 2 | 1149 / 14.3 / 2 | 130 / 23.6 / 2 | 0 | 0 |
| #5677 | rope catalogue EA from maker elongation (CSV, numbers move) | 626 | 10 | 652 / 18.5 / 10 | 97 / 82.6 / 6 | 4 | 0 |
| #5682 | chain mass per metre, FPSO mooring atlas rebuilt | 206 | 1 | 5662 / 58.4 / 1 | 218 / 21.1 / 0 | 1 | 0 |
| **Total** | | | **16** | **10,678 / 132.7 / 14** | **846 / 158.1 / 11** | **5** | **2** |

Table 1. Tests run, wall time in seconds and regressions caught for each selector. One pytest process per selector, 4 xdist workers on 4 CPUs, Python 3.12, `-m "not slow"`, 60 s per-test timeout. The times leave out CI runner setup and the testmon database build. "Scope files" is `scope_files` in the JSON and still counts the gate files that do not exist at B; the testmon and reference runs used the files that do exist: 48, 418, 587, 625 and 195 (55−7, 422−4, 590−3, 626−1 and 206−11).

Tests missed by testmon:

- #5677: `test_aqwa_reference_data::test_q12_stiffness_reproduces_the_published_elongation` at B reads only `rope.csv`, through `importlib.resources`, and #5677 changed that file. testmon tracks Python code, not data files, so a CSV change alone does not select it.
- #5677: `test_berth_stiffness_example::test_hmpe_lines_are_flagged_as_estimates`, `test_berth_stiffness_example::test_table_values` and `test_berth_worked_example::test_key_results`. Their fixtures load `examples/mooring/berth_stiffness_ropes.py` and `examples/mooring/berth_worked_example.py` in-process with `exec_module` and call `compute()`. Both scripts reach `berth_stiffness.py`, which the pull request changed together with the rope CSV files. This check did not trace why testmon left these three tests out. The cause is not established.
- #5682: `test_fpso_atlas_query_current_4354::test_shipped_query_interpolates_instead_of_escalating`. It reads `atlases/fpso_mooring_full/` files (`default.txt`, the atlas manifest) directly. The pull request changed those files and no Python file that the test imports. The gate selected it because the pull request also changed the test file itself. Rerunning `fast_gate.py select --pr --base ff7b410a --head 31bc8da9` gives the reason "changed test file (not yet in OWNERS.toml)" and 206 selected files, matching the run. In the replay the test stays at its base version.

Tests missed by the gate:

- #5722: `hull_wastage_screen/test_survey.py::test_synthetic_survey_golden` and `hull_wastage_screen/test_workflow.py::test_example_workflow`. Both fail at merge commit `7924088f` and pass on current main after #5758 ("update goldens to the #5722 C201 flat-bar fET result").

Other costs:

- Building the database took 1.6 to 2.3 times as long as the reference run, which is the whole scope on the changed tree without testmon. The lowest is #5722 at 109.3 s against 67.4 s, and the highest is #5751 at 540.4 s against 236.1 s. The other three are 1.8 (#5729), 2.1 (#5677) and 2.0 (#5682). In CI it would come from a cache kept on main.
- testmon also re-runs every test that failed on its previous run. Locally this means a red test stays selected until it passes.

## Method

The script is `scripts/oss_pilots/testmon_vs_fast_gate.py`, unchanged from #5807. For each merge commit M with base B = M^1:

1. `fast_gate.py select --pr --base B --head M` gives the gate's selection, using the current gate code and `tests/OWNERS.toml`.
2. The scope is the gate's files plus every test file in a top-level `tests/<dir>` that holds at least 3 gate files. This lets testmon pick tests the gate does not select. For #5682 the widened scope (576 files) was too large for a 10-minute foreground run, so the scope was the gate's 206 files (`--dir-min 1000`). In that run testmon could only drop tests, not add them.
3. testmon builds its database over the scope at B.
4. The pull request's changes outside `tests/` are applied. The tests stay at B, so a test that pins an old number fails. Those failures are the regressions both selectors have to catch.
5. The script runs the whole scope without testmon as the reference, then the gate's files, then the scope under `pytest --testmon-forceselect`.

A regression is a test that passes at B and fails on the changed tree. The raw results are in `docs/ci/testmon-cross-check-results.json`. Some gate files do not exist at B: 7 of 55 for #5729, 4 of 87 for #5722, 3 of 51 for #5751, 1 of 34 for #5677 and 11 of 206 for #5682. The selection was run in the 23 Dec checkout with that day's `tests/OWNERS.toml`, and the gate columns count only the files that exist at B. Each pull request's own new test file is among the missing ones (each adds exactly one), and the rest are test files that reached main after B and that the 23 Dec OWNERS map selects. The pull requests were chosen to mix numerical changes in Python, CSV data, atlases and orchestration code.

Environment notes:

- pytest-testmon 2.4.2 with coverage 7.18.0. The `test` extra pins coverage 7.3.2, which testmon 2.4.2 cannot use (#5806).
- `tests/workflows/test_durable_workflows.py` failed to collect until `scrapy` was installed. It is a dependency of the assetutilities git tag and is missing when assetutilities is installed with `--no-deps`.
- `uv run --with` cannot override the coverage pin within one resolution, and `uv run` without `--frozen` rewrote `uv.lock`. The optional target therefore builds its own virtual environment with `uv pip install --override`. The override file also pins `wkhtmltopdf==0.2`, because that release is yanked and assetutilities requires it.

## Gate miss on #5722

`src/digitalmodel/hull_wastage_screen/buckling.py` imports `digitalmodel.structural.structural_analysis.panel_buckling` at module level. `screen.py` reaches `buckling.py` through a function-level import (`from .buckling import buckling_screen`, line 301 at 7924088f). On main, the `[sources."src/digitalmodel/structural/structural_analysis/"]` entry of `tests/OWNERS.toml` lists no `hull_wastage_screen` test. A change to `panel_buckling.py` therefore does not select the hull-wastage goldens. The gate ran only the `test_workflow_registry[hull-wastage-screen]` node, and that node passed.

The root cause in `scripts/ci/generate_owners.py` is not established; this check did not trace the generator. A separate issue for the mapping should be opened. It is a change to a required gate and needs its own review.

## Optional wiring

```bash
make testmon-check                       # whole suite: builds .venv-testmon and .testmondata on the first run
make testmon-check TESTMON_ARGS="tests/structural tests/asset_integrity"
```

The target builds `.venv-testmon` once with the `test` extra, the pinned assetutilities tag, pytest-testmon 2.4.2 and coverage 7.10 or later. It then runs `pytest --testmon-forceselect -m "not slow" -p no:randomly -n logical`. `.testmondata*` and `.venv-testmon/` are git-ignored. The target is not a prerequisite of `fast-check`, `full-check` or any workflow, and `pyproject.toml` and `uv.lock` are unchanged.

Use it after `make fast-check`, not instead of it. Treat any test that testmon selects and the gate leaves out as a possible gate gap.

## Next step (advice)

- The shadow job proposed in #5806 should report the set difference: tests testmon selects that the gate does not. Each such test that fails is evidence of an OWNERS gap like the one above.
- testmon selection should never remove a test from the gate.
