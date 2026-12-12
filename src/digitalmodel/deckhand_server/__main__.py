"""Run Deckhand Tools: ``python -m digitalmodel.deckhand_server``.

The default is the local stdio server that Claude Code, Claude Desktop and
Codex start themselves as a child process. It opens no port and needs no
address, token, tunnel or account. ``--transport http`` keeps the HTTP server
of the 10 Dec build for a later public endpoint; the pilot does not use it.
"""

from __future__ import annotations

import argparse
import logging
import secrets
import sys

from digitalmodel.deckhand_server.settings import (
    Settings,
    SettingsError,
    StdioSettings,
)


def _parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(
        prog="python -m digitalmodel.deckhand_server",
        description="Deckhand Tools: read-only engineering screening tools over MCP.",
    )
    parser.add_argument(
        "--transport",
        choices=("stdio", "http"),
        default="stdio",
        help="stdio (default): started by the assistant's client on this machine; "
        "http: a server on --host and --port, not used by the pilot",
    )
    parser.add_argument(
        "--host",
        default="127.0.0.1",
        help="http only: address to listen on (default: this machine only)",
    )
    parser.add_argument("--port", type=int, default=8765, help="http only")
    parser.add_argument(
        "--check",
        action="store_true",
        help="stdio: load the server once, print its name, tools, commit and tester "
        "key, and exit (also warms the import cache before a client starts it)",
    )
    parser.add_argument(
        "--new-token",
        action="store_true",
        help="http only: print a new value for DECKHAND_PATH_TOKEN and exit",
    )
    return parser


def _run_stdio() -> int:
    # Keep the real standard output for the protocol, then send everything
    # else that would print there to standard error, before any library loads.
    real_stdout = sys.stdout
    sys.stdout = sys.stderr
    try:
        return _serve_stdio(real_stdout.buffer)
    finally:
        sys.stdout = real_stdout


def _serve_stdio(protocol_out) -> int:
    try:
        settings = StdioSettings.from_env()
    except SettingsError as error:
        print(f"Deckhand Tools did not start: {error}", file=sys.stderr)
        return 2

    import anyio

    from digitalmodel.deckhand_server.logs import configure_logging
    from digitalmodel.deckhand_server.server import build_server, serve_stdio

    server = build_server(settings.limits, settings.build_commit, settings.tester_key)
    configure_logging(log_file=settings.log_file, max_bytes=settings.log_max_bytes)
    logging.captureWarnings(True)  # a warning text may repeat an input value
    anyio.run(serve_stdio, server, protocol_out)
    return 0


def _run_http(args: argparse.Namespace) -> int:
    try:
        settings = Settings.from_env()
    except SettingsError as error:
        print(f"Deckhand Tools did not start: {error}", file=sys.stderr)
        return 2

    # Imported here so that --new-token and a settings error answer at once.
    # uvicorn is the web server that the fastmcp dependency brings.
    import uvicorn

    from digitalmodel.deckhand_server.logs import configure_logging
    from digitalmodel.deckhand_server.server import build_http_app

    app = build_http_app(settings)
    configure_logging()
    logging.captureWarnings(True)  # a warning text may repeat an input value
    uvicorn.run(
        app,
        host=args.host,
        port=args.port,
        access_log=False,  # an access log would record the secret path
        log_config=None,
        server_header=False,
        # Uvicorn includes the current connection in its >= limit check.
        limit_concurrency=settings.limits.max_http_connections + 1,
        timeout_keep_alive=5,
        timeout_graceful_shutdown=5,
        ws="none",
    )
    return 0


def main(argv: list[str] | None = None) -> int:
    """Parse the command line and serve until stopped."""
    args = _parser().parse_args(argv)
    if args.new_token:
        print(secrets.token_urlsafe(32))
        return 0
    if args.transport == "http":
        return _run_http(args)
    if args.check:
        return _check()
    return _run_stdio()


def _check() -> int:
    try:
        settings = StdioSettings.from_env()
    except SettingsError as error:
        print(f"Deckhand Tools did not start: {error}", file=sys.stderr)
        return 2
    import asyncio
    import json

    from digitalmodel.deckhand_server.server import build_server

    server = build_server(settings.limits, settings.build_commit, settings.tester_key)
    tools = asyncio.run(server.get_tools())
    print(
        json.dumps(
            {
                "server": server.name,
                "tools": sorted(tools),
                "commit": settings.build_commit,
                "tester_key": settings.tester_key,
                "log_file": str(settings.log_file) if settings.log_file else None,
            },
            indent=2,
        )
    )
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
