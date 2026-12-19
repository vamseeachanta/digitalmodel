# MCP drift check: live Node server against digitalmodel

Evidence for the MCPCLOUD1 drift check (2026-12-16). Each adapter in `adapters/`
maps the public tool's arguments onto the digitalmodel function the Node port cites
(`portedFrom`) and returns a dict shaped like the tool's `result`. Glue the adapter
adds is marked `glue:` in the code.

```bash
# from the repository root, in an environment with digitalmodel installed
python scripts/mcp_public/drift/drift.py tests/mcp_public/fixtures/mcp-golden.json [tool ...]
python scripts/mcp_public/drift/fuzz.py pipe_burst stability_weight   # seeded random inputs
```

`drift.py` compares every numeric leaf present in both results (relative difference)
and lists string and boolean mismatches. Live replies from https://www.aceengineer.com/api/mcp are cached in
`results/live_cache.json` (not committed). `results/` holds the rows from the 2026-12-16 run. The summary and causes are in the
aceengineer-website report `docs/mcp/ONE-ENGINE.md`, section 1.

`bsee_production_lookup` has no digitalmodel port; its adapter recomputes the totals
from the bundled CSV and checks field GC478 and lease G35662 for 2024 against
worldenergydata `examples/workflows/bsee-production-summary/ogora2024_GC478.csv`.
