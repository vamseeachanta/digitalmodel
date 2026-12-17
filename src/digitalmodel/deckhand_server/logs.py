"""Logging that cannot carry a caller's inputs.

Deckhand Tools writes one JSON line per tool call: tester key, tool, input hash,
time and status. Library records are reduced to logger, level and exception
type, because validation and exception messages can repeat the rejected input.
Lines go to standard error, which the client that started the server keeps, and
optionally to one size-capped, rotating file.
"""

from __future__ import annotations

import json
import logging
import os
import sys
from datetime import datetime, timezone
from logging.handlers import RotatingFileHandler
from pathlib import Path
from typing import Any, TextIO

CALL_LOGGER = logging.getLogger("digitalmodel.deckhand_server.calls")

#: Start-up and bind messages of the web server carry no request content.
_MESSAGE_ALLOWED = "uvicorn.error"


#: Routine records that say nothing new: the MCP library closes its own stream
#: after each stateless reply, and fastmcp repeats a refusal logged as a call.
_ROUTINE = {
    ("mcp.server.streamable_http", "ClosedResourceError"),
    ("fastmcp.fastmcp.tools.tool_manager", "ToolError"),
}


def _is_worth_writing(record: logging.LogRecord) -> bool:
    exception = record.exc_info[0] if record.exc_info else None
    return exception is None or (record.name, exception.__name__) not in _ROUTINE


def log_call(**fields: Any) -> None:
    """Write one call record."""
    CALL_LOGGER.info("call", extra={"deckhand": fields})


class ScrubbingFormatter(logging.Formatter):
    """Format call records in full and every other record without its message."""

    def format(self, record: logging.LogRecord) -> str:
        line: dict[str, Any] = {
            "time": datetime.fromtimestamp(record.created, timezone.utc).isoformat(
                timespec="milliseconds"
            )
        }
        fields = getattr(record, "deckhand", None)
        if record.name == CALL_LOGGER.name and fields is not None:
            line |= {"event": "call", **fields}
        else:
            line |= {
                "event": "library",
                "logger": record.name,
                "level": record.levelname,
            }
            if record.exc_info and record.exc_info[0]:
                line["exception"] = record.exc_info[0].__name__
            elif record.name == _MESSAGE_ALLOWED:
                line["message"] = record.getMessage()
        return json.dumps(line)


def configure_logging(
    stream: TextIO | None = None,
    log_file: Path | None = None,
    max_bytes: int = 1_000_000,
    backup_count: int = 2,
) -> None:
    """Send every logger of the process through the scrubbing formatter.

    Each process writes to standard error and, when configured, to a log
    named with its PID. Each log rotates at ``max_bytes`` and keeps
    ``backup_count`` old files.
    """
    handlers: list[logging.Handler] = [logging.StreamHandler(stream or sys.stderr)]
    if log_file is not None:
        log_file = log_file.with_name(f"{log_file.stem}.{os.getpid()}{log_file.suffix}")
        handlers.append(
            RotatingFileHandler(
                log_file,
                maxBytes=max_bytes,
                backupCount=backup_count,
                encoding="utf-8",
            )
        )
    for handler in handlers:
        handler.setFormatter(ScrubbingFormatter())
        handler.addFilter(_is_worth_writing)
    root = logging.getLogger()
    root.handlers[:] = handlers
    root.setLevel(logging.WARNING)
    for name in list(logging.Logger.manager.loggerDict):
        logger = logging.getLogger(name)
        logger.handlers.clear()
        logger.propagate = True
        logger.setLevel(logging.NOTSET)
    CALL_LOGGER.setLevel(logging.INFO)
    logging.getLogger(_MESSAGE_ALLOWED).setLevel(logging.INFO)
