"""Logging that cannot carry a caller's inputs.

Deckhand writes one JSON line per tool call: tool, input hash, time and status.
Library records are reduced to logger, level and exception type, because
validation and exception messages can repeat the rejected input. Lines go to
standard error only; the container runtime keeps and rotates the file.
"""

from __future__ import annotations

import json
import logging
import sys
from datetime import datetime, timezone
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


def configure_logging(stream: TextIO | None = None) -> None:
    """Send every logger of the process through the scrubbing formatter."""
    handler = logging.StreamHandler(stream or sys.stderr)
    handler.setFormatter(ScrubbingFormatter())
    handler.addFilter(_is_worth_writing)
    root = logging.getLogger()
    root.handlers[:] = [handler]
    root.setLevel(logging.WARNING)
    for name in list(logging.Logger.manager.loggerDict):
        logger = logging.getLogger(name)
        logger.handlers.clear()
        logger.propagate = True
        logger.setLevel(logging.NOTSET)
    CALL_LOGGER.setLevel(logging.INFO)
    logging.getLogger(_MESSAGE_ALLOWED).setLevel(logging.INFO)
