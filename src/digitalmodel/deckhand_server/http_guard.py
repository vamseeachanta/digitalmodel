"""ASGI wrapper that refuses a request before the protocol library sees it.

Order: exact path (else 404), request rate (429), POST only (405), body size
(413) and body arrival time (408). Scanner traffic on other paths is answered
first, so it cannot use up the request rate of real callers.
"""

from __future__ import annotations

import asyncio
import hmac
import time
from collections.abc import Awaitable, Callable, MutableMapping
from typing import Any

from digitalmodel.deckhand_server.limits import RateWindow
from digitalmodel.deckhand_server.settings import Limits

Message = MutableMapping[str, Any]
Receive = Callable[[], Awaitable[Message]]
Send = Callable[[Message], Awaitable[None]]


class _Refused(Exception):
    def __init__(self, status: int) -> None:
        self.status = status


class _Disconnected(Exception):
    """The client left before its body arrived; nobody is there to answer."""


class HttpGuard:
    """Wrap the MCP application behind one path and the HTTP ceilings."""

    def __init__(
        self,
        app: Callable[..., Awaitable[None]],
        path: str,
        limits: Limits,
        clock: Callable[[], float] = time.monotonic,
    ) -> None:
        self._app = app
        self._path = path.encode("ascii")
        self._limits = limits
        self._rate = RateWindow(limits.http_requests_per_minute, clock)

    async def __call__(self, scope: Message, receive: Receive, send: Send) -> None:
        if scope["type"] == "lifespan":
            await self._app(scope, receive, send)
            return
        if scope["type"] != "http":
            await send({"type": "websocket.close", "code": 1008})
            return
        try:
            body = await self._admit(scope, receive)
        except _Refused as refusal:
            await _answer(send, refusal.status)
            return
        except _Disconnected:
            return

        delivered = False

        async def replay() -> Message:
            nonlocal delivered
            if delivered:
                return await receive()
            delivered = True
            return {"type": "http.request", "body": body, "more_body": False}

        await self._app(scope, replay, send)

    async def _admit(self, scope: Message, receive: Receive) -> bytes:
        path = scope["path"].encode("utf-8", "surrogatepass")
        if not hmac.compare_digest(path, self._path):
            raise _Refused(404)
        if not self._rate.allow():
            raise _Refused(429)
        if scope["method"] != "POST":
            raise _Refused(405)
        for name, value in scope["headers"]:
            if name.lower() == b"content-length" and (
                not value.isdigit() or int(value) > self._limits.max_body_bytes
            ):
                raise _Refused(413)
        try:
            return await asyncio.wait_for(
                self._read_body(receive), self._limits.body_timeout_s
            )
        except TimeoutError:
            raise _Refused(408) from None

    async def _read_body(self, receive: Receive) -> bytes:
        body = bytearray()
        while True:
            message = await receive()
            if message["type"] == "http.disconnect":
                raise _Disconnected
            body += message.get("body", b"")
            if len(body) > self._limits.max_body_bytes:
                raise _Refused(413)
            if not message.get("more_body", False):
                return bytes(body)


async def _answer(send: Send, status: int) -> None:
    headers = [(b"content-length", b"0")]
    if status == 405:
        headers.append((b"allow", b"POST"))
    if status == 429:
        headers.append((b"retry-after", b"60"))
    if status in (408, 413):
        headers.append((b"connection", b"close"))
    await send({"type": "http.response.start", "status": status, "headers": headers})
    await send({"type": "http.response.body", "body": b""})
