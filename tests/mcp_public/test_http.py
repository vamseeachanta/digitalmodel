"""The ASGI app over MCP Streamable HTTP, both protocol eras (needs mcp>=2.3, as in the server image)."""

from __future__ import annotations

import asyncio
import json

import pytest

from importlib.metadata import PackageNotFoundError, version

try:  # the mcp package has no __version__; read the distribution metadata
    _MCP = tuple(int(p) for p in version("mcp").split(".")[:2])
except PackageNotFoundError:
    _MCP = (0, 0)
if _MCP < (2, 3):
    pytest.skip(
        "needs mcp>=2.3 (config/deploy/mcp-public/requirements.txt)",
        allow_module_level=True,
    )
httpx = pytest.importorskip("httpx")

from digitalmodel.mcp_public import core  # noqa: E402
from digitalmodel.mcp_public.app import create_app  # noqa: E402

LEGACY = {
    "content-type": "application/json",
    "accept": "application/json, text/event-stream",
    "mcp-protocol-version": "2025-11-25",
}
MODERN_META = {
    "io.modelcontextprotocol/protocolVersion": "2026-07-28",
    "io.modelcontextprotocol/clientCapabilities": {},
    "io.modelcontextprotocol/clientInfo": {"name": "test", "version": "1"},
}
BURST = {
    "outside_diameter_m": 0.46875,
    "wall_thickness_m": 0.03125,
    "smys_mpa": 448.16,
    "smts_mpa": 530.9,
}


def post_all(messages):
    app = create_app()

    async def run():
        replies = []
        async with app.router.lifespan_context(app):
            transport = httpx.ASGITransport(app=app)
            async with httpx.AsyncClient(
                transport=transport, base_url="http://testserver"
            ) as client:
                for headers, body in messages:
                    r = await client.post(
                        "/api/mcp", headers=headers, content=json.dumps(body)
                    )
                    replies.append((r.status_code, r.json()))
        return replies

    return asyncio.run(run())


def modern(method, params=None):
    headers = {**LEGACY, "mcp-protocol-version": "2026-07-28", "mcp-method": method}
    params = {"_meta": MODERN_META, **(params or {})}
    if "name" in params:
        headers["mcp-name"] = params["name"]
    return headers, {"jsonrpc": "2.0", "id": 1, "method": method, "params": params}


def test_legacy_handshake_list_and_call():
    (s1, init), (s2, listed), (s3, called), (s4, unknown) = post_all(
        [
            (
                LEGACY,
                {
                    "jsonrpc": "2.0",
                    "id": 1,
                    "method": "initialize",
                    "params": {
                        "protocolVersion": "2025-11-25",
                        "capabilities": {},
                        "clientInfo": {"name": "t", "version": "1"},
                    },
                },
            ),
            (LEGACY, {"jsonrpc": "2.0", "id": 2, "method": "tools/list"}),
            (
                LEGACY,
                {
                    "jsonrpc": "2.0",
                    "id": 3,
                    "method": "tools/call",
                    "params": {"name": "pipe_burst", "arguments": BURST},
                },
            ),
            (
                LEGACY,
                {
                    "jsonrpc": "2.0",
                    "id": 4,
                    "method": "tools/call",
                    "params": {"name": "nope", "arguments": {}},
                },
            ),
        ]
    )
    assert (s1, s2, s3) == (200, 200, 200)
    assert init["result"]["serverInfo"]["name"] == core.SERVER_NAME
    assert init["result"]["instructions"] == core.INSTRUCTIONS
    assert [t["name"] for t in listed["result"]["tools"]] == [
        t["name"] for t in core.list_tools()
    ]
    assert all(t["annotations"]["readOnlyHint"] for t in listed["result"]["tools"])
    result = called["result"]
    assert result["isError"] is False
    assert json.loads(result["content"][0]["text"]) == result["structuredContent"]
    assert result["structuredContent"]["notice"] == core.NOTICE
    assert unknown["error"]["code"] == -32602


def test_modern_discover_and_call():
    (s1, discovered), (s2, called) = post_all(
        [
            modern("server/discover"),
            modern(
                "tools/call",
                {"name": "pipe_burst", "arguments": {**BURST, "smts_mpa": 1}},
            ),
        ]
    )
    assert (s1, s2) == (200, 200)
    assert discovered["result"]["capabilities"]["tools"] is not None
    assert called["result"]["isError"] is True
    assert (
        called["result"]["content"][0]["text"]
        == "Input refused. smts_mpa must be at least smys_mpa"
    )
