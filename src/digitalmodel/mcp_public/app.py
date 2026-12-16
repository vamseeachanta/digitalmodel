"""ASGI app: stateless MCP Streamable HTTP on the official MCP Python SDK (v2).

    uvicorn digitalmodel.mcp_public.app:create_app --factory --host 0.0.0.0 --port 8080

The SDK serves protocol 2026-07-28 (server/discover, per-request _meta) and the
legacy initialize handshake on the same endpoint. JSON replies, no sessions.
The SDK is imported inside the functions: it is installed only in the server
image (config/deploy/mcp-public/requirements.txt), not as a digitalmodel
dependency, and the tool core does not need it.
"""

from __future__ import annotations

import json
import logging
import time

from digitalmodel.mcp_public import core

MAX_BODY_BYTES = 64 * 1024
log = logging.getLogger("digitalmodel.mcp_public")


def build_server():
    import mcp_types as types
    from mcp.server.lowlevel.server import Server
    from mcp.shared.exceptions import MCPError

    tools = [types.Tool.model_validate(entry) for entry in core.list_tools()]

    async def on_list_tools(ctx, params):
        return types.ListToolsResult(tools=tools)

    async def on_call_tool(ctx, params):
        started = time.monotonic()
        try:
            is_error, payload = core.call_tool(params.name, params.arguments)
        except core.UnknownTool as exc:
            raise MCPError(types.INVALID_PARAMS, str(exc)) from None
        # Logs carry tool, status and duration only; never inputs or the input hash.
        log.info(
            json.dumps(
                {
                    "event": "mcp_tool_call",
                    "tool": params.name,
                    "status": "error" if is_error else "ok",
                    "duration_ms": round(1000 * (time.monotonic() - started)),
                }
            )
        )
        if is_error:
            return types.CallToolResult(
                content=[types.TextContent(type="text", text=payload)], is_error=True
            )
        return types.CallToolResult(
            content=[
                types.TextContent(
                    type="text",
                    text=json.dumps(payload, ensure_ascii=False, separators=(",", ":")),
                )
            ],
            structured_content=payload,
            is_error=False,
        )

    return Server(
        core.SERVER_NAME,
        version=core.SERVER_VERSION,
        title=core.SERVER_TITLE,
        instructions=core.INSTRUCTIONS,
        website_url=core.WEBSITE_URL,
        on_list_tools=on_list_tools,
        on_call_tool=on_call_tool,
    )


def create_app(path: str = "/api/mcp"):
    """Starlette app serving MCP at `path` (the public route on the website domain)."""
    from mcp.server.transport_security import TransportSecuritySettings
    from starlette.middleware.cors import CORSMiddleware

    server = build_server()
    app = server.streamable_http_app(
        streamable_http_path=path,
        stateless_http=True,
        json_response=True,
        max_request_body_size=MAX_BODY_BYTES,
        host="0.0.0.0",  # public service: no localhost DNS-rebinding allowlist
        transport_security=TransportSecuritySettings(
            enable_dns_rebinding_protection=False
        ),
    )
    app.add_middleware(
        CORSMiddleware,
        allow_origins=["*"],
        allow_methods=["POST", "GET", "OPTIONS"],
        allow_headers=[
            "content-type",
            "accept",
            "mcp-protocol-version",
            "mcp-session-id",
        ],
        expose_headers=["mcp-session-id"],
    )
    return app
