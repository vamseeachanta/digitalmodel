# How code is built here

This file restates rules that other files already set. Each rule names its source.
Where sources disagree, the conflict is listed at the end. No rule here is new.

## Layout

- Code lives in `src/digitalmodel/`, tests in `tests/`, examples in `examples/`
  and docs in `docs/`.
  Source: `AGENTS.md` line 35; checked by `scripts/maintenance/verify_repo_structure.py`
  in `.github/workflows/quality-gates.yml`.
- Each module is listed in `docs/README.md`, the operator map and
  `docs/registry/module-routing.yaml`.
  Source: `AGENTS.md` line 36.

## Public API

- A function named in an `mcp-candidate` issue keeps a stable signature.
  A test pins its parameter names and one worked example.
  Source: `AGENTS.md` line 27; `tests/contracts/test_mcp_candidate_functions.py`.
- A function that a website tool ports is pinned in
  `tests/contracts/mcp_ported_functions.yaml`. Change the table and the website together.
  Source: `AGENTS.md` line 28.
- Module reports list the module's public API.
  Source: `docs/README.md`, module report rows (for example line 74).

## Units

- Force, moment and pressure are SI inside the engine. kN, kN·m and MPa appear
  only at legacy `orcaflex` and `mooring` interfaces.
  Source: `docs/UNITS.md` rule 1.
- A conversion happens once, at a named boundary, through a module-level constant.
  Source: `docs/UNITS.md` rule 1.
- A bare-float force name carries a unit suffix.
  Source: `docs/UNITS.md` rule 2; `tests/contracts/test_force_units_boundary_contract.py`.
- Each pinned MCP function states the unit of every input and of the output.
  Source: `tests/contracts/mcp_candidate_functions.yaml`, field `units`.

## Input domain

- A function refuses unusable input with a `ValueError` that names the input.
  Source: `tests/contracts/mcp_candidate_functions.yaml`, header.
- Refused values are listed per function. Examples are NaN, infinite, boolean,
  complex and non-numeric values.
  Source: `tests/contracts/mcp_candidate_functions.yaml`, field `limits.refused`.
- A recent fix refuses NaN, infinite, None, boolean and text inputs and names the argument.
  Source: `changelog.d/6421-bourgoyne-young-finite-inputs.md`.

## Sources and calculations

- Every changed calculation gets a test that asserts a sourced value.
  Source: `AGENTS.md` line 26.
- Cite the method and clauses in code and in the manifest. Keep the inputs,
  command and test so another engineer can repeat the result.
  Source: `docs/vision/CALCULATIONS-VISION.md`, "Give the answer".
- A value without a source is written `not established`, with the gap named.
  Source: `AGENTS.md` line 14.
- A reference value names its source: a cited table or a closed form worked by hand.
  Source: `tests/contracts/mcp_ported_functions.yaml`, header ("hand").
- Citations follow `docs/standards/calc-output-citation.md`.
- A changed number in a JSON, YAML or CSV file fails the scan unless a commit
  carries a `Numbers-changed: <reason>` trailer.
  Source: `scripts/ci/pr_legal_scans.py`; `.github/workflows/quality-gates.yml`.

## Tests and checks

- Before each pull request run `make fast-check`. It runs
  `scripts/ci/fast_gate.py select --pr`, then `run --enforce`, as CI does.
  Source: `AGENTS.md` line 29; `.github/workflows/pr-fast.yml`.
- The base is `origin/main`. The full suite runs nightly on main.
  Source: `AGENTS.md` lines 30-31.
- A failed or missing result never shows as a pass in any report writer.
  Source: `tests/contracts/test_report_writers_never_pass.py`.
- A diagnostic report or a strict xfail is not evidence that a geometry defect is repaired.
  Source: `.claude/rules/geometry-validation.md`.
- Formatter changes keep lint behaviour for untouched files.
  Source: `.claude/rules/formatter-scope.md`.

## Pull requests

- One issue per pull request. Use `Closes #N` only when every acceptance item is met.
  Source: `AGENTS.md` line 20.
- Add one changelog item to `changelog.d/<issue>-<short-name>.md`.
  Leave `CHANGELOG.md` to the release process.
  Source: `AGENTS.md` line 21.

## Report pages

- Every script that writes HTML is registered in the generated-page registry.
  Source: `tests/contracts/test_generated_html_registry.py`, run on every pull request.
- Committed `docs/api/**` HTML is rebuilt from its script and checked for drift.
  Source: `scripts/check_generated_html.py`.
- Module reports are built by scripts such as `scripts/reports/build_subsea_pipeline_module_report.py`.
- Report modules adopt the approved report skeleton.
  Source: `scripts/enforcement/check-report-provenance.py`, run in `.github/workflows/quality-gates.yml`.
- Reports and articles follow the engineering register.
  CI blocks violations in changed deliverables.
  Source: `.claude/rules/engineering-register.md`; `.github/workflows/quality-gates.yml`.

## Conflicts and gaps

1. NumPy scalars: no source says to refuse them. The fix in
   `changelog.d/6421-bourgoyne-young-finite-inputs.md` accepts a NumPy scalar
   and returns a Python float.
2. None: `docs/UNITS.md` rule 1 shows `_kn_to_n` passing None through.
   The fix in `changelog.d/6421-bourgoyne-young-finite-inputs.md` refuses None.
3. Malformed text and the full accepted domain are stated only for each pinned
   MCP function. No source requires every public function to state and enforce its domain.
4. One module per pull request is not stated. `AGENTS.md` line 20 sets one issue
   per pull request.
5. No source requires a new test to fail on the unfixed code. `AGENTS.md` asks
   for a test that asserts a sourced value.
6. Units in names are enforced only for force names in four packages
   (`docs/UNITS.md` scope). No source covers other quantities.
7. A public API is pinned only for MCP functions and listed in some module reports.
   No source requires a declared public API for every module.
