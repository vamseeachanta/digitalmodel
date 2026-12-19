"""Public read-only MCP tools served from digitalmodel (one engine).

Prototype of the Python successor to the Node server in aceengineer-website
(mcp-server/). Each tool calls the digitalmodel function it cites directly;
only argument checks, unit renames and the response envelope live here.

Public data and public methods only. Client and family data never reach this
server (ecosystem rule 5): no tool reads local files other than the bundled
specs, and no tool makes outbound calls.

Layout:
    core.py      tool registry, schema validation, envelope, input hash (no MCP import)
    tools/       one module per tool: SPEC (from specs/<name>.json), cross_check, compute
    app.py       ASGI app on the official MCP Python SDK (stateless Streamable HTTP)

The MCP SDK is installed only in the server image (config/deploy/mcp-public/requirements.txt);
it is not a digitalmodel dependency, so the repository lock keeps its current mcp version.
"""
