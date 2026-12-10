"""Server limits and their environment variables."""

from __future__ import annotations

import os
import re
from collections.abc import Mapping
from dataclasses import dataclass

#: ``secrets.token_urlsafe(32)`` gives 43 characters of this alphabet.
_TOKEN = re.compile(r"[A-Za-z0-9_-]{32,128}")
_COMMIT = re.compile(r"[0-9a-f]{7,40}")

#: No call may run longer than this, whatever the environment says.
MAX_CALL_TIMEOUT_S = 60.0


class SettingsError(ValueError):
    """The environment does not describe a server that may start."""


@dataclass(frozen=True)
class Limits:
    """Global ceilings. There is no per-caller limit: callers are anonymous."""

    max_concurrent_calls: int = 4
    max_queued_calls: int = 8
    queue_wait_s: float = 5.0
    calls_per_minute: int = 60
    call_timeout_s: float = MAX_CALL_TIMEOUT_S
    http_requests_per_minute: int = 600
    max_http_connections: int = 64
    max_body_bytes: int = 65_536
    body_timeout_s: float = 10.0

    def __post_init__(self) -> None:
        for name, value in vars(self).items():
            if name == "max_queued_calls":
                if value < 0:
                    raise SettingsError("max_queued_calls must not be negative")
            elif not value > 0:
                raise SettingsError(f"{name} must be positive")
        if self.call_timeout_s > MAX_CALL_TIMEOUT_S:
            raise SettingsError(f"call_timeout_s must not exceed {MAX_CALL_TIMEOUT_S}")


@dataclass(frozen=True)
class Settings:
    """What the HTTP server needs before it may start."""

    path_token: str
    build_commit: str
    limits: Limits = Limits()

    def __post_init__(self) -> None:
        # The messages never repeat the token: they end up in a log.
        if not _TOKEN.fullmatch(self.path_token):
            raise SettingsError(
                "DECKHAND_PATH_TOKEN must be 32 to 128 characters of A-Z, a-z, 0-9, "
                "'_' and '-'; create one with --new-token"
            )
        if not _COMMIT.fullmatch(self.build_commit):
            raise SettingsError(
                "DECKHAND_BUILD_COMMIT must be the git commit of this code "
                "(7 to 40 lower-case hex characters): every result reports it"
            )

    @property
    def mcp_path(self) -> str:
        """The only path the server answers on."""
        return f"/{self.path_token}/mcp"

    @classmethod
    def from_env(cls, env: Mapping[str, str] | None = None) -> Settings:
        """Read the settings; a missing or malformed value stops the server."""
        env = os.environ if env is None else env
        defaults = Limits()
        values = {}
        for name, default in vars(defaults).items():
            raw = env.get(f"DECKHAND_{name.upper()}")
            if raw is None:
                continue
            try:
                values[name] = type(default)(raw)
            except ValueError:
                raise SettingsError(
                    f"DECKHAND_{name.upper()} must be a number"
                ) from None
        return cls(
            path_token=env.get("DECKHAND_PATH_TOKEN", ""),
            build_commit=env.get("DECKHAND_BUILD_COMMIT", ""),
            limits=Limits(**values),
        )
