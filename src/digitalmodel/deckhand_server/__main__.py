"""Run the Deckhand server: ``python -m digitalmodel.deckhand_server``."""

from __future__ import annotations

import argparse
import logging
import secrets
import sys

from digitalmodel.deckhand_server.settings import Settings, SettingsError


def main(argv: list[str] | None = None) -> int:
    """Parse the command line and serve until stopped."""
    parser = argparse.ArgumentParser(
        prog="python -m digitalmodel.deckhand_server",
        description="Deckhand: read-only engineering screening tools over MCP.",
    )
    parser.add_argument(
        "--host",
        default="127.0.0.1",
        help="address to listen on (default: this machine only)",
    )
    parser.add_argument("--port", type=int, default=8765)
    parser.add_argument(
        "--new-token",
        action="store_true",
        help="print a new value for DECKHAND_PATH_TOKEN and exit",
    )
    args = parser.parse_args(argv)
    if args.new_token:
        print(secrets.token_urlsafe(32))
        return 0
    try:
        settings = Settings.from_env()
    except SettingsError as error:
        print(f"Deckhand did not start: {error}", file=sys.stderr)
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
        limit_concurrency=settings.limits.max_http_connections,
        timeout_keep_alive=5,
        timeout_graceful_shutdown=5,
        ws="none",
    )
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
