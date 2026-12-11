"""The HTTP surface: one path, POST only, plain JSON, no session, size and rate."""

from __future__ import annotations

import asyncio
import json

import httpx
import pytest

from digitalmodel.deckhand_server.http_guard import HttpGuard
from digitalmodel.deckhand_server.server import build_http_app
from digitalmodel.deckhand_server.settings import Limits, Settings

TOKEN = "k" * 43
PATH = f"/{TOKEN}/mcp"
HEADERS = {"accept": "application/json, text/event-stream"}


def test_one_connection_limit_allows_the_current_connection(monkeypatch, commit):
    import uvicorn

    from digitalmodel.deckhand_server.__main__ import main

    monkeypatch.setenv("DECKHAND_PATH_TOKEN", TOKEN)
    monkeypatch.setenv("DECKHAND_BUILD_COMMIT", commit)
    monkeypatch.setenv("DECKHAND_MAX_HTTP_CONNECTIONS", "1")
    monkeypatch.setattr("digitalmodel.deckhand_server.logs.configure_logging", lambda: None)
    monkeypatch.setattr("logging.captureWarnings", lambda enabled: None)
    options = {}
    monkeypatch.setattr(uvicorn, "run", lambda app, **kwargs: options.update(kwargs))
    assert main(["--transport", "http"]) == 0
    # Uvicorn includes the just-accepted socket when it tests >= limit.
    assert options["limit_concurrency"] == 2


def _rpc(method: str, params: dict, request_id: int = 1) -> dict:
    return {"jsonrpc": "2.0", "id": request_id, "method": method, "params": params}


@pytest.fixture
def exchange(lifespan, commit):
    """Send requests to a new application and return the responses."""

    def run(*requests: dict, limits: Limits = Limits()) -> list[httpx.Response]:
        async def session():
            app = build_http_app(Settings(TOKEN, commit, limits))
            transport = httpx.ASGITransport(app=app)
            async with (
                lifespan(app),
                httpx.AsyncClient(
                    transport=transport, base_url="http://deckhand.test"
                ) as client,
            ):
                return [
                    await client.request(
                        **{"method": "POST", "url": PATH, "headers": HEADERS} | request
                    )
                    for request in requests
                ]

        return asyncio.run(session())

    return run


def test_initialize_list_and_call_without_a_session(exchange, valid_calls):
    arguments = valid_calls["weather_window"]
    responses = exchange(
        {
            "json": _rpc(
                "initialize",
                {
                    "protocolVersion": "2025-06-18",
                    "capabilities": {},
                    "clientInfo": {"name": "test", "version": "1"},
                },
            )
        },
        {"json": _rpc("tools/list", {})},
        {
            "json": _rpc(
                "tools/call", {"name": "weather_window", "arguments": arguments}
            )
        },
    )
    for response in responses:
        assert response.status_code == 200
        assert response.headers["content-type"] == "application/json"
        assert "mcp-session-id" not in response.headers
    opening, listing, answer = (response.json()["result"] for response in responses)
    assert opening["serverInfo"]["name"] == "Deckhand Tools"
    assert len(listing["tools"]) == 5
    assert answer["isError"] is False
    assert answer["structuredContent"]["result"]["pass_fail"] == "PASS"
    # Clients that read only the text block get the same envelope.
    assert json.loads(answer["content"][0]["text"]) == answer["structuredContent"]


def test_every_other_path_is_404_and_does_not_use_up_the_rate(exchange):
    paths = ["/", "/mcp", f"/{TOKEN}", f"{PATH}/", f"/{TOKEN[:-1]}x/mcp", "/%E2%82%AC"]
    responses = exchange(
        *({"url": path, "json": {}} for path in paths),
        *({"url": path, "method": "GET"} for path in paths),
        {"json": _rpc("tools/list", {})},
        {"json": _rpc("tools/list", {})},
        limits=Limits(http_requests_per_minute=1),
    )
    assert [r.status_code for r in responses] == [404] * 12 + [200, 429]
    assert responses[0].content == b""
    assert responses[-1].headers["retry-after"] == "60"


@pytest.mark.parametrize("method", ["GET", "DELETE", "PUT", "OPTIONS"])
def test_only_post_is_answered(exchange, method):
    (response,) = exchange({"method": method})
    assert (response.status_code, response.headers["allow"]) == (405, "POST")


def test_body_size_is_capped_with_and_without_a_declared_length(exchange):
    async def chunks():
        for _ in range(3):
            yield b" " * 1000

    limits = Limits(max_body_bytes=2000)
    declared, streamed, small = exchange(
        {"content": b" " * 2001},
        {"content": chunks()},
        {"json": _rpc("tools/list", {})},
        limits=limits,
    )
    assert "content-length" not in streamed.request.headers
    statuses = [r.status_code for r in (declared, streamed, small)]
    assert statuses == [413, 413, 200]


@pytest.mark.parametrize(
    "content",
    [b"not json", b"[]", b"[" * 60000, b'{"jsonrpc": "2.0"}'],
    ids=["text", "list", "deep nesting", "incomplete"],
)
def test_malformed_messages_are_refused(exchange, content):
    headers = HEADERS | {"content-type": "application/json"}
    broken, after = exchange(
        {"content": content, "headers": headers}, {"json": _rpc("tools/list", {})}
    )
    assert broken.status_code >= 400
    assert after.status_code == 200


def test_a_batch_cannot_carry_several_calls(exchange, valid_calls):
    one = _rpc(
        "tools/call",
        {"name": "weather_window", "arguments": valid_calls["weather_window"]},
    )
    (response,) = exchange({"json": [one, one]})
    assert response.status_code == 400


def _drive(guard: HttpGuard, scope: dict, receive) -> list[dict]:
    async def run():
        sent: list[dict] = []

        async def send(message):
            sent.append(message)

        await guard(scope, receive, send)
        return sent

    return asyncio.run(run())


async def _unreachable(*_):
    raise AssertionError("the request reached the application")


def test_slow_body_times_out_and_a_lost_client_gets_no_answer():
    guard = HttpGuard(_unreachable, PATH, Limits(body_timeout_s=0.05))
    scope = {"type": "http", "path": PATH, "method": "POST", "headers": []}

    async def never():
        await asyncio.sleep(30)

    async def gone():
        return {"type": "http.disconnect"}

    assert _drive(guard, scope, never)[0]["status"] == 408
    assert _drive(guard, scope, gone) == []


def test_websocket_is_closed():
    guard = HttpGuard(_unreachable, PATH, Limits())
    sent = _drive(guard, {"type": "websocket", "path": PATH}, _unreachable)
    assert sent == [{"type": "websocket.close", "code": 1008}]
