---
purpose: Engineering digital twin — asset integrity, cathodic protection, GIS, hydrodynamics, field development
entry_points: [src/digitalmodel/engine.py, src/digitalmodel/asset_integrity/, src/digitalmodel/cathodic_protection/]
test_command: uv run --no-project --python 3.12 --no-sources --with 'assetutilities @ git+https://github.com/vamseeachanta/assetutilities.git@v0.2.1' --with-editable '.[test]' python -m pytest
depends_on: [assetutilities]
maturity: beta
---
# digitalmodel

## Objective
digitalmodel is the one calculation engine behind the engineering MCP tools on aceengineer.com.
It holds offshore, subsea and marine engineering calculations, each tied to the clause of the code or standard it implements.
Engineers, and the agents working for them, use it to size, check and re-assess pipelines, risers, moorings, structures and cathodic protection.
The work reaches users as MCP tools (the website's `mcp-server/tools` ports these functions and checks parity against main), as lookup tables and atlases, and as worked-example reports.

## How to pick work
- Take the highest-priority open issue labelled `agent-ready` (`priority:critical`, then `high`, `medium`, `low`; oldest first within a priority).
- Skip an issue that an open pull request or a `pump/*` or `desk/*` branch already references (by number in the title, body, branch name or commit message).
- One issue per pull request. Reference it with `Closes #N` only when every acceptance item is met.
- Changelog: add `changelog.d/<issue>-<short-name>.md` (one Markdown list item, no heading); do not edit `CHANGELOG.md`, so open pull requests stop conflicting with each other. The release folds the fragments in (`changelog.d/README.md`).
- Run the tests of the touched modules (`make fast-check`, below). Add a value-asserting test for every calculation you change.
- Never merge, never force-push, never skip or weaken a check. Stop and comment on the issue if it needs an owner decision, credentials, paid data, licensed software or a new install.
- `mcp-candidate` issues name a function to expose next on the MCP server; the digitalmodel side is a pinned worked-example test and a stable signature.

## Fast check (run before every pull request)
`make fast-check` selects the tests of the modules changed against `origin/main` plus the smoke set, and runs them as the required PR gate does. It finishes in under 3 minutes with a warm uv cache: 38 s for the last three commits of main (116 test files, 2,961 tests), measured 19 Dec 2026. Set `FAST_BASE=<ref>` to compare against another base. A shallow clone needs the merge base first: `git fetch --deepen=50 origin main`.

## Full check
`make full-check` runs the whole suite on one machine: 131 s with 4 processes on 4 cores, measured 19 Dec 2026. It leaves the tests over 0.05 s in `scripts/ci/nightly_only_tests.txt` to the nightly run. Add `FULL_ARGS=--all` to include them. No gate or workflow reads that list.

## Repo rules
Standing rules: the 10 rules in fleet-ops `harness/AGENTS.md`. This file adds only what is specific to this repo.
- Purpose: offshore, subsea and marine engineering calculations in Python (public repo). Code is in `src/digitalmodel/`, tests in `tests/`, examples in `examples/`, docs in `docs/`.
- Routing: `docs/README.md`, `docs/maps/digitalmodel-operator-map.md` (module, source, tests, docs) and `docs/registry/module-routing.yaml`.
- `make fast-check` wraps the two commands of `.github/workflows/pr-fast.yml` (`scripts/ci/fast_gate.py select --pr`, then `run --enforce`).
- `tests/contracts/mcp_ported_functions.yaml` lists the functions the aceengineer.com MCP tools port. Changing one of their signatures or results fails the smoke set; update that table and the website together.
- The full suite runs nightly on main. A slow test moves to the nightly run; never skip or weaken a check.
- Repo rules in `.claude/rules/`: engineering writing register, geometry validation evidence, formatter scope, PyPI release controls. They apply to every agent, not only Claude.
- Public repo: no client names, hostnames or private paths in any file, commit or PR.
