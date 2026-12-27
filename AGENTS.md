---
purpose: Engineering engine for project reports, articles and public MCP tools
entry_points: [src/digitalmodel/engine.py, src/digitalmodel/asset_integrity/, src/digitalmodel/cathodic_protection/]
test_command: uv run --no-project --python 3.12 --no-sources --with 'assetutilities @ git+https://github.com/vamseeachanta/assetutilities.git@v0.2.1' --with 'wkhtmltopdf==0.2' --with-editable '.[test]' python -m pytest
depends_on: [assetutilities]
maturity: beta
---
# digitalmodel

## Objective

Solver-neutral offshore methods, analysis-input databases and lookup tables, each with golden cases and the spread between codes, ready to become a Deckhand tool.

- Serves: More useful MCP tools; Every tool proven right
- Measure: Closed slices that ended in a live tool; functions with pinned cases.
- Ecosystem objective: watch real-world work, help with the Deckhand MCP, reach people, do the work, offer paid support, and improve every cycle.
- Seamless rule: each repository states what it hands to the next layer and one measure. Work that moves neither this repository's measure nor an ecosystem objective's measure waits.

## Mission
The [mission](.claude/product/mission.md) comes first. Deliver finished engineering work that engineers use, trust and pay for.
digitalmodel supplies offshore, subsea and marine calculations in Python for project reports and articles. The public MCP tools on aceengineer.com use them for senior-engineer opinion and deliverables.
Calculate and write in one pass. Show how the result changes with the project, the code, the regulator and the engineering inputs.
Lead with the decision. Give the value, units, limit, margin, source edition and clause. For missing evidence write `not established` and name the gap.
## How to pick work
- Use the [road map](ROADMAP.md) to set priorities. Name the decision and deliverable each issue serves.
- Take the highest-priority open `agent-ready` issue (`priority:critical`, then `high`, `medium`, `low`). Take the oldest within a priority.
- Skip an issue that an open pull request or a `pump/*` or `desk/*` branch already references (by number in the title, body, branch name or commit message).
- One issue per pull request. Reference it with `Closes #N` only when every acceptance item is met.
- Add one list item without a heading to `changelog.d/<issue>-<short-name>.md`. Leave `CHANGELOG.md` to the [release process](changelog.d/README.md).
- Leave merges to the machine manager under standing rule 3. Never force-push, skip or weaken a check.
- Stop and comment on the issue if it needs an owner decision, credentials, paid data, licensed software or a new install.
## Checks
- Follow the [calculation guide](docs/vision/CALCULATIONS-VISION.md). Add a test that asserts a sourced value for every calculation you change.
- For issues labelled `mcp-candidate`, keep the named function's signature stable and pin a worked example in a test.
- The website's `mcp-server/tools` ports Python functions and checks parity against main. The smoke tests check signatures and results in `tests/contracts/mcp_ported_functions.yaml`. Update the table and website together.
- How to test: run `scripts/test_changed.sh` (`make test-changed`) before pushing. It runs the PR gate's selection for the branch. Never run the whole suite in a job; the nightly run covers everything.
## Repo rules
The 10 standing rules in fleet-ops `harness/AGENTS.md` apply. These rules cover this repo.
- Code lives in `src/digitalmodel/`, tests in `tests/`, examples in `examples/` and docs in `docs/`.
- Find each module in [docs/README.md](docs/README.md), [the operator map](docs/maps/digitalmodel-operator-map.md) and [the registry](docs/registry/module-routing.yaml).
- All agents follow `.claude/rules/` for engineering writing, geometry validation, formatter scope and PyPI release controls.
- Keep client names, hostnames, private paths, licensed standard text and prices out of public files, commits and pull requests.
- Read [the product](docs/PRODUCT.md), [design](docs/DESIGN.md) and [security](docs/SECURITY-PRINCIPLES.md) principles; each cites its source rule.
- Before writing a new script, run `python scripts/reusable/find_script.py "words of the need"` and reuse or extend a suitable match.
- Give each new script a record in `scripts/reusable/` as `NAME.json` beside `NAME.py`, following `find_script.json`.
- Run `python scripts/reusable/find_script.py --check` to validate the records and their scripts.
