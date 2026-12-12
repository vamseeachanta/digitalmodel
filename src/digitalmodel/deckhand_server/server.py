"""Build the Deckhand Tools MCP server, for stdio or for HTTP."""

from __future__ import annotations

import json
import time
from collections.abc import Awaitable, Callable
from io import TextIOWrapper
from typing import Any, BinaryIO

import anyio
from fastmcp import FastMCP
from mcp.server.lowlevel import NotificationOptions
from mcp.server.stdio import stdio_server
from fastmcp.exceptions import ToolError
from fastmcp.tools.tool import Tool, ToolResult
from pydantic import ValidationError

from digitalmodel.deckhand_server.bsee import load_table
from digitalmodel.deckhand_server.envelope import (
    NOTICE,
    build_envelope,
    input_hash,
    package_version,
)
from digitalmodel.deckhand_server.http_guard import HttpGuard
from digitalmodel.deckhand_server.limits import CallGate, LimitReached
from digitalmodel.deckhand_server.logs import log_call
from digitalmodel.deckhand_server.settings import Limits, Settings
from digitalmodel.deckhand_server.tools import TOOLS, RefusedInput, ToolSpec

SERVER_NAME = "Deckhand Tools"
INSTRUCTIONS = (
    "Read-only engineering screening tools from AceEngineer. Ask the user for a "
    "missing input; do not guess it. Report the warnings, assumptions and method "
    "references with the numbers. For a production lookup give the oil, gas and "
    "water totals together, with the source file and its retrieval date. Show this "
    f'notice word for word: "{NOTICE}"'
)
_MAX_REPORTED_ERRORS = 10


class DeckhandTool(Tool):
    """A tool that hands the raw arguments to Deckhand's own call path."""

    handler: Callable[[dict[str, Any]], Awaitable[ToolResult]]

    async def run(self, arguments: dict[str, Any]) -> ToolResult:
        """Run the tool."""
        return await self.handler(arguments)


def _describe(error: ValidationError) -> str:
    """Say which field broke which rule, without the value that broke it."""
    details = error.errors(
        include_url=False, include_context=False, include_input=False
    )
    lines = []
    for detail in details[:_MAX_REPORTED_ERRORS]:
        if detail["type"] == "extra_forbidden":
            lines.append("unknown field: use only the fields in the tool's schema")
            continue
        where = ".".join(str(part) for part in detail["loc"])
        lines.append(f"{where}: {detail['msg']}" if where else detail["msg"])
    if len(details) > _MAX_REPORTED_ERRORS:
        lines.append(f"and {len(details) - _MAX_REPORTED_ERRORS} more")
    return "Input refused. " + "; ".join(dict.fromkeys(lines))


def _make_handler(
    spec: ToolSpec, gate: CallGate, version: str, commit: str, tester_key: int
) -> Callable[[dict[str, Any]], Awaitable[ToolResult]]:
    async def handle(arguments: dict[str, Any]) -> ToolResult:
        started = time.perf_counter()
        digest = input_hash(spec.name, arguments)
        status = "error"
        try:
            gate.count_call()
            data = spec.input_model.model_validate_json(json.dumps(arguments))
            outcome = await gate.run(spec.compute, data)
            envelope = build_envelope(
                tool=spec.name,
                arguments=arguments,
                arguments_hash=digest,
                outcome=outcome,
                functions=spec.functions,
                links=spec.links,
                version=version,
                commit=commit,
            )
            # Refuse to send NaN or infinity as if it were a result.
            json.dumps(envelope, allow_nan=False)
            status = "ok"
            return ToolResult(structured_content=envelope)
        except LimitReached as error:
            status = error.status
            raise ToolError(str(error)) from None
        except ValidationError as error:
            status = "invalid_input"
            raise ToolError(_describe(error)) from None
        except RefusedInput as error:
            status = "refused"
            raise ToolError(f"Input refused. {error}") from None
        except Exception:
            # The message of an unexpected exception may repeat an input value.
            raise ToolError(
                "The calculation could not be completed for these inputs."
            ) from None
        finally:
            log_call(
                key=tester_key,
                tool=spec.name,
                input_hash=digest,
                duration_ms=round((time.perf_counter() - started) * 1000, 1),
                status=status,
            )

    return handle


def build_server(limits: Limits, build_commit: str, tester_key: int = 0) -> FastMCP:
    """Create the server with its five tools, and nothing else.

    ``tester_key`` is the number written with every call in the log: 0 for
    internal tests, 1 to 5 for the pilot testers (Appendix L.5).
    """
    load_table()  # a missing or altered data file stops the server here
    server: FastMCP = FastMCP(
        name=SERVER_NAME,
        instructions=INSTRUCTIONS,
        version=package_version(),
        mask_error_details=True,
    )
    # The protocol library would otherwise check arguments against the schema
    # first, and such refusals would be neither counted nor logged here.
    server._mcp_server.call_tool(validate_input=False)(server._mcp_call_tool)
    gate = CallGate(limits)
    for spec in TOOLS:
        server.add_tool(
            DeckhandTool(
                name=spec.name,
                title=spec.title,
                description=spec.description,
                parameters=spec.input_model.model_json_schema(),
                annotations={
                    "title": spec.title,
                    "readOnlyHint": True,
                    "destructiveHint": False,
                    "idempotentHint": True,
                    "openWorldHint": spec.open_world,
                },
                handler=_make_handler(
                    spec, gate, package_version(), build_commit, tester_key
                ),
            )
        )
    return server


async def serve_stdio(server: FastMCP, protocol_out: BinaryIO) -> None:
    """Serve one client over standard input and output until it disconnects.

    ``protocol_out`` is the real standard output, taken before anything else
    ran. The caller points ``sys.stdout`` at standard error, so a library that
    prints cannot corrupt the protocol stream.
    """
    writer = anyio.wrap_file(TextIOWrapper(protocol_out, encoding="utf-8"))
    async with stdio_server(stdout=writer) as (read_stream, write_stream):
        await server._mcp_server.run(
            read_stream,
            write_stream,
            server._mcp_server.create_initialization_options(NotificationOptions()),
        )


def build_http_app(settings: Settings) -> HttpGuard:
    """Stateless Streamable HTTP with plain JSON replies, behind the guard."""
    server = build_server(settings.limits, settings.build_commit)
    app = server.http_app(
        path=settings.mcp_path,
        transport="http",
        json_response=True,
        stateless_http=True,
    )
    return HttpGuard(app, settings.mcp_path, settings.limits)
