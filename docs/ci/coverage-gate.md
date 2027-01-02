# Coverage gate for CI changes

Run the old and proposed CI commands against the same base SHA, once per Python version, extras set and obligation. Keep application and test sources identical for a selection change. Write evidence outside the checkout so that the first run's reports do not dirty the second run.

For an intentional overlay, pass `collect --overlay PATH [PATH ...]` before the pytest separator. Give each path relative to the repository root. Collection records Git's changed paths, including staged changes and individual untracked, non-ignored files. It also records the blob ID from `git hash-object` for each declared regular file. A deletion has no file to hash and fails the dirty-worktree check. Preserve the overlay files with the PR for reproduction.

A clean record must carry an empty `changed_paths` list; a record without the inventory fails with `dirty worktree`. Compare accepts dirty evidence only when the record contains a nonempty changed-path inventory and every changed path has a declared blob ID. Compare can check the inventory and the presence and format of those IDs in the record. It cannot re-read the original tree or independently verify the recorded contents.

For example, from the base checkout with the gate available, run this comparison of a harness expansion in the active test environment.

```sh
base=$(git rev-parse HEAD)
gate=scripts/ci/coverage_gate.py
evidence=$(mktemp -d)
printf '%s\n' '["py312-test"]' > "$evidence/envs.json"
printf '%s\n' '["scripts/ci/detect_touched_domains.py"]' > "$evidence/modules.json"

python "$gate" collect --env py312-test --out "$evidence/before" --obligation pre-merge -- \
  tests/scripts/test_select_family_tests.py --cov=scripts/ci -q
# Apply the proposed workflow change before collecting the after evidence.
python "$gate" collect --env py312-test --out "$evidence/after" --obligation pre-merge \
  --overlay .github/workflows/quality-gates-by-domain.yml -- \
  tests/scripts/test_select_family_tests.py tests/scripts/test_closure_selection.py --cov=scripts/ci -q
python "$gate" compare --kind consolidation --commit "$base" \
  --before "$evidence/before" --after "$evidence/after" --report "$evidence/report.md" \
  --required-envs "$evidence/envs.json" --required-modules "$evidence/modules.json" \
  --touched-modules "$evidence/modules.json" --closure "$closure" \
  --pr-path-nodes "$pr_path_nodes" --nightly-path-nodes "$nightly_path_nodes"
```

Substitute the actual pytest commands and coverage file keys for the fix. List every required environment and module even if both commands could omit it. Each environment directory contains `junit.xml`, `coverage.json` and `env.json` with the base commit, clean-worktree flag, pytest command, Python version, obligation, pytest exit code and completion flag. Collection uses pytest-cov when installed. For coverage.py alone, set the source in the coverage configuration and omit pytest-cov options. Collect preserves the pytest exit code for a completed run. An interrupted run, absent artifact or unavailable collector fails.

A run stopped early or narrowed to a replayed subset can still write both reports. Collect refuses `-x` (including combined flags such as `-qx`), `--exitfirst`, `--maxfail`, `--sw`, `--stepwise`, `--sw-skip`, `--stepwise-skip`, `--sw-reset`, `--stepwise-reset`, `--lf` and `--last-failed` in the pytest arguments and in `PYTEST_ADDOPTS`. Compare reports `incomplete run` when a recorded command contains one of these options.

Collect fresh before and after evidence when relying on screening of `addopts` in a pytest configuration file. During collection, the `coverage_gate_options` plugin records the effective `maxfail`, stepwise and `--lf` settings. For example, `addopts = -x` produces `--maxfail=1` and makes the run incomplete even if every test passes. An absent options record also makes the run incomplete. Compare reads the saved completion flag. An older record can pass comparison without establishing that configuration options were screened.

When one test fails during both its call and its fixture teardown, pytest 8.4.2 writes two `<testcase>` elements for it and counts it once in `tests`. Compare merges only a preceding call failure and its teardown error within the same suite. A duplicate from another suite or a preceding passing element is invalid input.

Compare tracks setup, call and teardown failures separately. If only the teardown failure remains, a previous assertion failure counts as hidden unless the call record shows a pass. A recorded pass contradicts a JUnit skip followed by a teardown error in the same testcase. Compare rejects that evidence as invalid.

Collect records call-phase outcomes in `env.json` as `call_outcomes`. These distinguish a passed call followed by a teardown error or skip from a setup-only run with no call. Compare checks exact suite totals when this evidence is present. A skipped call combined with a teardown error is one failed node. Configured `--setup-only` and `--collect-only` make collection incomplete; explicit arguments are refused before running. Missing option or call-phase records produce diagnostics and make collection incomplete. The temporary collector plugin is omitted from reported coverage while configured omissions are preserved.

Legacy XML without call-phase evidence cannot establish whether a call passed before a standalone teardown error or skip. Compare accepts only totals in the range of those native possibilities; it cannot independently establish that calls ran. Fresh collection is required when relying on exact phase accounting or setup-only screening. [Native JUnit fixtures](../../tests/scripts/fixtures/coverage_gate/teardown-phases/) cover passed calls, setup-only runs, teardown skips and skipped calls with teardown errors. Comparison reports are written in UTF-8.

Coverage keys are compared with `/` separators, so evidence collected on Windows matches POSIX module names. Two keys that become identical after this normalisation are invalid input.

Compare the pre-merge and daily obligations separately. Use fresh before/after roots with `--obligation daily` for the full nightly suite. In the example, set `closure`, `pr_path_nodes` and `nightly_path_nodes` to the paths of three JSON string lists. `--closure` contains required pytest node IDs, `--pr-path-nodes` contains nodes selected on the proposed PR path, and `--nightly-path-nodes` contains nodes selected nightly. Include dependents, family, engine and the structure check when building the closure. Pre-merge consolidation without these manifests fails with `pre-merge closure not checked`.

Both consolidation and removal require `--touched-modules`. Supply the coverage file keys as a JSON string list. When there are no touched modules, supply `[]` and the report records `line check: no touched modules`. Omitting the flag writes a FAIL report and exits 2.

- **Consolidation** checks per-environment node identities, outcomes, skip reasons and executed-line inclusion for each touched module.
- **Removal** also requires `--mapping mapping.json`, a reviewed JSON object mapping each removed ID to a replacement that passed in the same environment and obligation.
- **Selection** compares shard names. Run `python "$gate" compare --kind selection --before before.json --after after.json --closure closure.json --commit "$base" --report selection.md`. All three inputs are JSON string lists. Before and after can also be directories containing `selected-shards.json`. The report identifies missing closure shards and shards dropped outside the closure. Attach the run evidence separately for each obligation.

The Markdown verdict starts with `Coverage gate at <sha8>: PASS` or `Coverage gate at <sha8>: FAIL (<reasons>)`. Each environment row gives before/after node counts, after outcomes, losses, new failures, changed skip reasons and lost line counts by module. Details name affected IDs or files and count omitted entries. Compare exits **0** for PASS, **1** for a failed evidence check, and **2** for invalid input or usage. Both nonzero codes fail the gate.

Keep `--report` separate from every input, including repeated options. Invalid commands can replace a stale PASS with FAIL at a separate path. If an evidence directory cannot be listed, compare refuses a report with another hard link or a report path that enters that directory at any step. Compare follows the report's links one at a time, up to 40, and checks every path it meets, so a report link or directory link that passes through the unlisted directory and out again is refused. A link hidden inside an unlisted directory cannot be inferred from an external target alone.

Review still covers weaker assertions in tests that run and lost branches on lines that remain covered.
