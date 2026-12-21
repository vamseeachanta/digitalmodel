- MCP contract (#5044): `tests/contracts/mcp_ported_functions.yaml` lists the
  19 functions that the aceengineer.com MCP tools port, with their parameter
  names and one reference value each. `tests/contracts/test_mcp_ported_functions.py`
  checks them to a relative tolerance of 1e-9 and is in the pull request smoke
  set. `make fast-check` runs the pull request gate locally.
- pipeline_pressure (#5044): importing `pipeline_pressure_workflow` before
  `pipeline_pressure` no longer fails with a circular ImportError; the API RP
  1111 workflow names are re-exported from `pipeline_pressure` on first access.
