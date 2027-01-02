# Advisory family test selection

New modules and tests need no entry in `config/ci/module-families.json`.
Stage the files with Git. The selector builds the inventory in memory from
the tracked Python paths under `src/digitalmodel/` and `tests/`. It explains
which families and test files a change would select and compares them with
the active domain detector. It does not run tests or change CI dispatch.

## How paths get a family

`family_for_path` in `scripts/ci/generate_module_families.py` uses
`config/ci/module-family-rules.json`. A source path becomes a dotted module
name, with a package initializer mapped to the package itself. ENGINE names
take precedence, then the longest matching module prefix, then the default
family `platform`. Prefixes match whole path components.

Tests take the longest matching test prefix first. Otherwise the first folder
under `tests/` stands for the corresponding top-level package. For example,
`tests/fatigue/test_damage.py` and `src/digitalmodel/fatigue/damage.py` both
select `structural`. A test directly under `tests/` takes the default.

ENGINE holds the root package `digitalmodel` (exact name only) and, with their
descendants, `__main__`, `_compat`, `citations`, `common.assumption_ledger`,
`engine`, `infrastructure.utils.private_paths`, `reporting`, `run_contract` and
`units`. Until dependencies are measured, each application family lists
every ENGINE module and an ENGINE change selects every family.

## Check or clean up a branch

The generator and selector validate the rules before building the inventory.
Write `families`, `engine_exact` and `engine_prefixes` as JSON arrays of names,
even for a single entry such as `["digitalmodel.engine"]`. Use JSON objects
for `module_prefixes` and `test_prefixes`. Each prefix and the default must
route to a declared application family. Missing or null collections stop
selection and cleanup.

Keep `module_to_family` and `test_file_to_family` empty in the version-two
repository file. The file is then the same on every branch, so it cannot
conflict. `--check` refuses any row in a version-two file, even one that agrees
with the rules; `--prune` removes matching rows. To change an assignment,
edit `config/ci/module-family-rules.json`. The regression test reads the
original inventory, rules and source paths from the same Git revision so
later rule changes leave the historical comparison intact.

The selector expands the repository file in either schema version, even
when it contains only some matching rows. It also expands any version-two
file using the repository rules, and verifies each row it finds.
A wrong family, a stale path, a duplicate key or a damaged dependency list
fails the check and stops cleanup before any write. Run these commands from
the repository root after staging new paths.

```sh
python scripts/ci/generate_module_families.py --check  # read only
python scripts/ci/generate_module_families.py --prune  # remove redundant rows
```

## Check a standalone inventory

The selector reads a separate version-one file exactly as written. Run
`python scripts/ci/generate_module_families.py --out branch.json --check`
before selecting from it. Even with the default rules, the check fails if
any tracked module or test assignment is missing. Checking leaves the file
untouched.

## Use custom rules

Pass a separate `--out` path when `--rules` points to another file. Both
ordinary writes and `--prune` save a complete version-one inventory there.
With custom rules, `--check` also rejects version-two files because the
selector would expand them with the repository rules.

```sh
python scripts/ci/generate_module_families.py --rules branch-rules.json --out branch.json
python scripts/ci/generate_module_families.py --rules branch-rules.json --out branch.json --check
python scripts/ci/select_family_tests.py --families-file branch.json \
  --changed-path src/digitalmodel/fatigue/assessment.py
```

## Explain a selection

Use two revision endpoints or supply changed paths directly.

```sh
python scripts/ci/select_family_tests.py \
  --base origin/main --head HEAD
python scripts/ci/select_family_tests.py \
  --changed-path src/digitalmodel/engine.py \
  --changed-path tests/test_engine.py
```

The comparison uses `git diff --name-only --no-renames` between those endpoints,
matching the current detector. It does not compute a merge base. Renames expose
both paths, deletions retain their old paths, and an empty diff selects nothing.
The repository inventory reflects the current index. An untracked or deleted
path absent from that inventory selects every family.

An explicit `--families-file` can also supply an independent version-one
inventory with its own `families`, module and test assignments and
`family_to_engine_deps`. The selector validates that inventory and uses its
exact contents, including any measured dependency lists.

For each changed path, `reasons` reports the rule and selected families.

- `module-home` selects the family of a Python module or package initializer.
- `test-home` selects the family of a test file.
- `engine-dependents` selects ENGINE and each family that lists the changed
  module as a dependency.
- `unmapped` selects every family and adds the path to `unmapped_paths`.

`test_roots` contains sorted, unique test file paths. Exact files preserve
homes in directories containing several families. The selector does not
import files or collect tests.

`domain_comparison` reports the current detector's domains and roots, plus
`family_only_test_files` and `domain_only_test_files` within the inventory.
Revision comparisons include record pins from both endpoints and
revision-aware configuration routing. Explicit paths use the detector without
revision metadata. These differences do not establish collection parity or
enumerate active-domain test files missing from the inventory.

## Continual improvement

Measure ENGINE dependencies, collection parity and runtime savings before
using family selection to dispatch CI jobs.
