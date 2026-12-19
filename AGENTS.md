---
purpose: Engineering digital twin — asset integrity, cathodic protection, GIS, hydrodynamics, field development
entry_points: [src/digitalmodel/engine.py, src/digitalmodel/asset_integrity/, src/digitalmodel/cathodic_protection/]
test_command: uv run --no-project --python 3.11 --no-sources --with-editable '.[test]' python -m pytest
depends_on: [assetutilities]
maturity: beta
---
# digitalmodel
Standing rules: the 10 rules in fleet-ops `harness/AGENTS.md`. This file adds only what is specific to this repo.
- Purpose: offshore, subsea and marine engineering calculations in Python (public repo). Code is in `src/digitalmodel/`, tests in `tests/`, examples in `examples/`, docs in `docs/`.
- Routing: `docs/README.md`, `docs/maps/digitalmodel-operator-map.md` (module, source, tests, docs) and `docs/registry/module-routing.yaml`.
- PR check (touched modules plus smoke, as `.github/workflows/pr-fast.yml` runs it): `uv run --no-project --with pyyaml python scripts/ci/fast_gate.py select --pr --base origin/main --head HEAD --out sel.json`, then `uv run --python 3.12 --no-sources --extra test --with 'assetutilities @ git+https://github.com/vamseeachanta/assetutilities.git@v0.2.1' python scripts/ci/fast_gate.py run --enforce --selection sel.json --junit junit.xml --out result.json`. `make fast-check` runs the same two steps.
- `tests/contracts/mcp_ported_functions.yaml` lists the functions the aceengineer.com MCP tools port. Changing one of their signatures or results fails the smoke set; update that table and the website together.
- The full suite runs nightly on main. A slow test moves to the nightly run; never skip or weaken a check.
- Repo rules in `.claude/rules/`: engineering writing register, geometry validation evidence, formatter scope, PyPI release controls. They apply to every agent, not only Claude.
- Public repo: no client names, hostnames or private paths in any file, commit or PR.
