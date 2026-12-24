# Domain check contexts (issue #706)

Full-domain baseline sweeps and touched-domain routing report under different
check contexts. A required check is a stable aggregate that reports on every
pull request; a per-domain matrix context is never required.

## Enforcement on `main` (read 24 Dec 2026)

`main` has no classic branch protection (the branch protection API returns
"Branch not protected"). The repository ruleset `protect-main` is active: it
blocks deletion and non-fast-forward pushes, requires a pull request, and
requires two status checks, `Domain test aggregate` and `Run Quality Gates`.
Re-read the ruleset before any change to these contexts:
`gh api repos/vamseeachanta/digitalmodel/rules/branches/main`.

## Contexts

| Context | Status | Workflow | When it runs |
| --- | --- | --- | --- |
| `Domain test aggregate` | required | `pr-fast.yml` | Each pull request: selected tests and the smoke set |
| `Run Quality Gates` | required | `quality-gates.yml` | Each pull request and each push to `develop` |
| `tests-<domain>` | not required | `quality-gates-by-domain.yml` | Push to `develop` (touched domains); manual dispatch (every domain) |
| `sweep-tests-<domain>` | not required | `full-matrix-sweep.yml` | Nightly schedule on `main`; manual dispatch |
| `Full matrix sweep result` | not required | `full-matrix-sweep.yml` | After the nightly shards; diagnostic baseline of `main` |

Table 1: check contexts of the domain tests.

The `tests-<domain>` and `sweep-tests-<domain>` names come from a matrix and
report only for the domains a run selects, so a pull request that touches no
domain receives none of them. Requiring one would leave such a pull request
waiting for a check that never reports.

## Rules

1. `quality-gates-by-domain.yml` has no schedule trigger. The scheduled full
   sweep is `full-matrix-sweep.yml`, under its own context names.
2. Only the stable aggregates in Table 1 may be required.
3. A pull request that changes `.github/`, `scripts/ci/` or `tests/DOMAINS.md`
   runs the CI harness tests in the PR gate (`CI_PATHS` in
   `scripts/ci/fast_gate.py`). It does not run the full matrix.

`tests/workflows/test_domain_check_contexts.py` checks this note against the
workflows.

## Open decisions

- Manual dispatch of `quality-gates-by-domain.yml` still runs every domain
  under the `tests-<domain>` names. The 22 Dec 2026 pilot
  (`per-merge-matrix-pilot.md`) kept that trigger. Issue #706 asks for no manual
  full sweep in this workflow. Removing the trigger needs a maintainer decision.
- Issue #706 asks that a workflow-file change pass the full matrix or carry a
  maintainer override. The PR gate runs the harness tests only (rule 3). A
  full-matrix run for workflow-file pull requests needs a maintainer decision.
