"""Server settings, limits and their environment variables."""

from __future__ import annotations

import os
import re
from collections.abc import Mapping
from dataclasses import dataclass
from pathlib import Path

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
        return cls(
            path_token=env.get("DECKHAND_PATH_TOKEN", ""),
            build_commit=env.get("DECKHAND_BUILD_COMMIT", ""),
            limits=_limits_from_env(env),
        )


def _limits_from_env(env: Mapping[str, str]) -> Limits:
    defaults = Limits()
    values = {}
    for name, default in vars(defaults).items():
        raw = env.get(f"DECKHAND_{name.upper()}")
        if raw is None:
            continue
        try:
            values[name] = type(default)(raw)
        except ValueError:
            raise SettingsError(f"DECKHAND_{name.upper()} must be a number") from None
    return Limits(**values)


# --- Local stdio server --------------------------------------------------------

#: Key 0 is for internal tests; keys 1 to 5 are the pilot testers (Appendix L.5).
MAX_TESTER_KEY = 5
DEFAULT_LOG_MAX_BYTES = 1_000_000
REPO_ROOT = Path(__file__).resolve().parents[3]


def git_head(root: Path = REPO_ROOT) -> str | None:
    """Commit of the source checkout this code runs from, read from git's files.

    Handles a normal clone, a worktree (``.git`` is a file) and packed refs.
    Returns None outside a checkout, so the caller can stop with a clear message.
    """
    dot_git = root / ".git"
    if dot_git.is_file():
        text = dot_git.read_text(encoding="utf-8").strip()
        if not text.startswith("gitdir:"):
            return None
        git_dir = (root / text.removeprefix("gitdir:").strip()).resolve()
    elif dot_git.is_dir():
        git_dir = dot_git
    else:
        return None
    common = git_dir
    if (git_dir / "commondir").is_file():
        common = (
            git_dir / (git_dir / "commondir").read_text(encoding="utf-8").strip()
        ).resolve()
    head_file = git_dir / "HEAD"
    if not head_file.is_file():
        return None
    head = head_file.read_text(encoding="utf-8").strip()
    if not head.startswith("ref:"):
        return head if _COMMIT.fullmatch(head) else None
    ref = head.removeprefix("ref:").strip()
    for base in (git_dir, common):
        loose = base / ref
        if loose.is_file():
            value = loose.read_text(encoding="utf-8").strip()
            return value if _COMMIT.fullmatch(value) else None
    packed = common / "packed-refs"
    if packed.is_file():
        for line in packed.read_text(encoding="utf-8").splitlines():
            parts = line.split()
            if len(parts) == 2 and parts[1] == ref and _COMMIT.fullmatch(parts[0]):
                return parts[0]
    return None


@dataclass(frozen=True)
class StdioSettings:
    """What the local stdio server needs: no address, token or tunnel.

    The assistant's client (Claude Code, Claude Desktop, Codex) starts the server
    as a child process and talks to it over standard input and output, so
    nothing listens on a port and nothing is reachable from outside the machine.
    """

    build_commit: str
    tester_key: int = 0
    log_file: Path | None = None
    log_max_bytes: int = DEFAULT_LOG_MAX_BYTES
    limits: Limits = Limits()

    def __post_init__(self) -> None:
        if not _COMMIT.fullmatch(self.build_commit):
            raise SettingsError(
                "DECKHAND_BUILD_COMMIT must be the git commit of this code "
                "(7 to 40 lower-case hex characters); it is read from the checkout "
                "when not set, and this code is not in a git checkout"
            )
        if not 0 <= self.tester_key <= MAX_TESTER_KEY:
            raise SettingsError(
                f"DECKHAND_TESTER_KEY must be 0 (internal tests) to {MAX_TESTER_KEY}"
            )
        if self.log_file is not None and not self.log_file.parent.is_dir():
            raise SettingsError(
                "the folder of DECKHAND_LOG_FILE does not exist; create it first"
            )
        if self.log_max_bytes < 10_000:
            raise SettingsError("DECKHAND_LOG_MAX_BYTES must be at least 10000")

    @classmethod
    def from_env(
        cls, env: Mapping[str, str] | None = None, root: Path = REPO_ROOT
    ) -> StdioSettings:
        """Read the settings; a missing or malformed value stops the server."""
        env = os.environ if env is None else env
        commit = env.get("DECKHAND_BUILD_COMMIT") or git_head(root) or ""
        try:
            key = int(env.get("DECKHAND_TESTER_KEY", "0"))
            max_bytes = int(
                env.get("DECKHAND_LOG_MAX_BYTES", str(DEFAULT_LOG_MAX_BYTES))
            )
        except ValueError:
            raise SettingsError(
                "DECKHAND_TESTER_KEY and DECKHAND_LOG_MAX_BYTES must be whole numbers"
            ) from None
        log_file = env.get("DECKHAND_LOG_FILE")
        return cls(
            build_commit=commit,
            tester_key=key,
            log_file=Path(log_file) if log_file else None,
            log_max_bytes=max_bytes,
            limits=_limits_from_env(env),
        )
