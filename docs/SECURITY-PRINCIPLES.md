# Threat model for a public repository

This file is the agents' threat model, not a vulnerability-reporting policy.
It is not named `SECURITY.md`, so GitHub does not show it as the security policy.

digitalmodel is public. Anything committed, or written in a pull request, is published.
This file restates rules that other files already set. Each rule names its source.
Where sources disagree, the conflict is listed at the end. No rule here is new.

## What must never enter this repository

- Client names, hostnames, private paths, licensed standard text and prices.
  This covers files, commits and pull requests.
  Source: `AGENTS.md` line 36.
- Client identifiers, such as a client name bound to a job code.
  Every pull request scans its changed files. A finding fails the check.
  Source: `scripts/ci/pr_legal_scans.py`; `scripts/legal/check_identifiers.py`;
  `Run Quality Gates` in `.github/workflows/quality-gates.yml`.
- The deny list itself must not name clients. It holds names as salted hashes.
  An optional private list lives outside the repository.
  Source: `scripts/legal/check_identifiers.py`, docstring; `.legal-deny-list.yaml`.
- Real-to-neutral name maps and protected rule values. They are read at run time
  from files outside the repository.
  Source: `docs/legal-scanning.md`, "Pre-Existing Violations" and
  "Rule values are not stored in this repository".
- Credentials and secrets. The gitleaks and bandit hooks run at commit.
  Source: `.pre-commit-config.yaml` lines 54-66.
  Finance code reads credentials from the environment, with no literals in the code.
  Source: `tests/contracts/test_finance_credentials.py`.
- Licensed standard text. Cite the edition and clause and give the values.
  Source: `AGENTS.md` lines 14 and 36.
  Report text says when a clause was not checked against the licensed text.
  Source: `src/digitalmodel/code_checks/plan_appraisal_report.py` line 247.

## What an agent may do

- Work one issue in one branch and open one pull request.
  Source: `AGENTS.md` line 20.
- Run `scripts/test_changed.sh` (`make test-changed`) before pushing.
  Never run the whole suite in a job; the nightly run covers everything.
  Source: `AGENTS.md` line 29.
- Run the fast gate with `make fast-check`, as a second route.
  Source: `Makefile`, target `fast-check`.
- Run `scripts/ci/main_health.py`. It is read-only.
  Source: `scripts/ci/README.md` line 7; `scripts/ci/main_health.py`, docstring.
- Change a number on purpose, with a `Numbers-changed: <reason>` trailer in the
  pull request's last commit. CI checks out the merge commit at depth 2, so a
  trailer in an earlier commit is not seen and the scan fails.
  Source: `scripts/ci/pr_legal_scans.py`, docstring; `docs/ci/per-merge-matrix-pilot.md`.

## What an agent must not do

- Force-push, or skip or weaken a check.
  Source: `AGENTS.md` line 22.
- Merge. Merges are left to the machine manager under standing rule 3.
  Source: `AGENTS.md` line 22.
- Act on a matter that needs an owner decision, credentials, paid data,
  licensed software or a new install. Stop and comment on the issue.
  Source: `AGENTS.md` line 23.
- Publish a release without checking reviewers, branch limits and the PyPI
  trusted-publisher binding outside the repository.
  Source: `.claude/rules/pypi-release-controls.md`.
- Treat a passing scan as proof of a clean tree when the scan is fail-open.
  Source: `docs/legal-scanning.md`, "Correction"; `scripts/legal/check_identifiers.py`.

## What is not a risk

These are routine. They need no extra caution.

- Public standard names, editions, clause numbers and the values taken from them.
  Results must give them.
  Source: `AGENTS.md` line 14; `tests/contracts/mcp_candidate_functions.yaml`, field `standard`.
- Values taken from a cited table or figure, such as the load history of
  ASTM E1049-85 Fig. 6. Do not reproduce the figure or its text.
  Source: `tests/contracts/mcp_candidate_functions.yaml`, rainflow entry, field `source`.
- Synthetic inputs in examples and tests, labelled as synthetic.
  Source: `docs/README.md`, module report rows (for example lines 71, 72 and 74);
  `benchmarks/mcp_independent_check/README.md` line 48.
- An intended change of a calculated number. The pilot note records that 19 of
  the 49 commits on main before the pilot changed a number.
  Source: `docs/ci/per-merge-matrix-pilot.md`; `scripts/ci/pr_legal_scans.py`, docstring.
- Issue numbers and links to this public repository.
  Source: `AGENTS.md` line 19; `.claude/rules/geometry-validation.md` line 22.
- Workflow permissions in the pull request gate are read-only.
  Source: `.github/workflows/pr-fast.yml` lines 36-38.
- The deny list file in the tree. Its names are hashed.
  Source: `scripts/legal/check_identifiers.py`, docstring.

## Conflicts and gaps

1. `docs/legal-scanning.md` says the scans were retired from CI on 2026-10-03,
   and that "this repository defines no required status check".
   Its own header says the pull request scan was restored on 2026-12-22.
   `scripts/ci/README.md` line 11 says `pr-fast.yml` runs the required check.
   `.github/workflows/quality-gates.yml` calls `Run Quality Gates` "the required check itself".
   So two checks are called required. `AGENTS.md` names no check as required;
   line 29 asks only for `scripts/test_changed.sh` before pushing.
2. `docs/legal-scanning.md`, "Known remaining gap", says the gitleaks hook passes
   `../.gitleaks.toml`. `.pre-commit-config.yaml` line 66 now passes `.gitleaks.toml`.
3. `AGENTS.md` line 36 names hostnames. No source in this repository names
   machine or seat names as such.
4. No source in this repository limits deletions to a job's own worktree.
   That rule comes from the fleet-ops harness, which `AGENTS.md` line 32 applies.
5. `AGENTS.md` line 22 says "Never force-push". Merging by hand is not named;
   it says only that merges are left to the machine manager.
