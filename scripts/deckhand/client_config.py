"""Print the client configuration for the local Deckhand Tools server, or zip the skill.

The AIECO1 pilot runs Deckhand Tools as a local stdio MCP server (route (a),
design review r1.8). Each client starts the server itself, so the configuration
is only a command line: this checkout's Python and ``-m
digitalmodel.deckhand_server``. This script fills in the absolute paths for this
checkout. It changes no client configuration itself; the owner pastes or runs
what it prints.

Usage, from the repository root:

    .venv/Scripts/python scripts/deckhand/client_config.py claude-code
    .venv/Scripts/python scripts/deckhand/client_config.py claude-desktop
    .venv/Scripts/python scripts/deckhand/client_config.py codex
    .venv/Scripts/python scripts/deckhand/client_config.py mcp-json --out <file>
    .venv/Scripts/python scripts/deckhand/client_config.py skill-zip --out <file.zip>

``--key`` sets the tester key written in the call log (0 = internal tests,
1 to 5 = pilot testers). ``--log`` sets the call log file; the default is
``deckhand-calls.log`` at the repository root, which ``.gitignore`` already
covers through ``*.log``.
"""

from __future__ import annotations

import argparse
import json
import sys
import zipfile
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SKILL_DIR = REPO / "src/digitalmodel/deckhand_server/skills/deckhand-tools"
SERVER_ID = "deckhand-tools"
MODULE_ARGS = ["-m", "digitalmodel.deckhand_server"]


def venv_python(repo: Path = REPO) -> Path:
    """The checkout's own interpreter, where digitalmodel is installed."""
    windows = repo / ".venv" / "Scripts" / "python.exe"
    return windows if sys.platform == "win32" else repo / ".venv" / "bin" / "python"


def server_env(key: int, log_file: Path) -> dict[str, str]:
    return {
        "DECKHAND_TESTER_KEY": str(key),
        "DECKHAND_LOG_FILE": str(log_file),
        "PYTHONUTF8": "1",
    }


def mcp_json(python: Path, env: dict[str, str]) -> dict:
    """The ``mcpServers`` block that Claude Code and Claude Desktop read."""
    return {
        "mcpServers": {
            SERVER_ID: {
                "type": "stdio",
                "command": str(python),
                "args": MODULE_ARGS,
                "env": env,
            }
        }
    }


def _toml_string(value: str) -> str:
    # A TOML literal string keeps Windows backslashes as they are.
    if "'" in value:
        return json.dumps(value)
    return f"'{value}'"


def codex_toml(python: Path, env: dict[str, str]) -> str:
    """The ``[mcp_servers.deckhand-tools]`` table for ``~/.codex/config.toml``."""
    env_items = ", ".join(f"{k} = {_toml_string(v)}" for k, v in env.items())
    return "\n".join(
        [
            f"[mcp_servers.{SERVER_ID}]",
            f"command = {_toml_string(str(python))}",
            f"args = {json.dumps(MODULE_ARGS)}",
            f"env = {{ {env_items} }}",
            "# The first start loads numpy and scipy; allow for a cold disk cache.",
            "startup_timeout_sec = 60",
            "tool_timeout_sec = 120",
        ]
    )


def _quote(value: str) -> str:
    return f'"{value}"' if " " in value else value


def claude_code_text(python: Path, env: dict[str, str]) -> str:
    env_flags = " ".join(f"-e {k}={_quote(v)}" for k, v in env.items())
    block = json.dumps(mcp_json(python, env), indent=2)
    return (
        "# Claude Code: one command, user scope (all projects):\n"
        f"claude mcp add {SERVER_ID} --scope user {env_flags} -- "
        f"{_quote(str(python))} {' '.join(MODULE_ARGS)}\n\n"
        "# Or for one session only, without changing any setting: save this as\n"
        "# deckhand-tools.mcp.json and run claude --mcp-config deckhand-tools.mcp.json\n"
        f"{block}\n\n"
        "# Skill: copy the folder\n"
        f"#   {SKILL_DIR}\n"
        "# to ~/.claude/skills/deckhand-tools (all projects) or to\n"
        "# <project>/.claude/skills/deckhand-tools (one project).\n"
    )


def claude_desktop_text(python: Path, env: dict[str, str]) -> str:
    block = mcp_json(python, env)
    del block["mcpServers"][SERVER_ID]["type"]
    return (
        "# Claude Desktop: Settings > Developer > Edit Config opens\n"
        "#   Windows: %APPDATA%\\Claude\\claude_desktop_config.json\n"
        "#   macOS:   ~/Library/Application Support/Claude/claude_desktop_config.json\n"
        "# Merge this into its \"mcpServers\" object, save, and restart Claude Desktop.\n"
        f"{json.dumps(block, indent=2)}\n\n"
        "# Skill: build the ZIP with\n"
        f"#   {_quote(str(python))} scripts/deckhand/client_config.py skill-zip "
        "--out deckhand-tools-skill.zip\n"
        "# then Settings > Capabilities > Skills > Upload skill (code execution on).\n"
    )


def codex_text(python: Path, env: dict[str, str]) -> str:
    env_flags = " ".join(f"--env {k}={_quote(v)}" for k, v in env.items())
    return (
        "# Codex (CLI, IDE extension and the ChatGPT desktop app share this file):\n"
        "# add this table to ~/.codex/config.toml\n"
        f"{codex_toml(python, env)}\n\n"
        "# Or the same with one command:\n"
        f"codex mcp add {SERVER_ID} {env_flags} -- "
        f"{_quote(str(python))} {' '.join(MODULE_ARGS)}\n\n"
        "# Skill: copy the folder\n"
        f"#   {SKILL_DIR}\n"
        "# to ~/.codex/skills/deckhand-tools\n"
    )


def build_skill_zip(out: Path, skill_dir: Path = SKILL_DIR) -> Path:
    """ZIP the skill folder with the folder at the top, as the upload expects."""
    out.parent.mkdir(parents=True, exist_ok=True)
    with zipfile.ZipFile(out, "w", compression=zipfile.ZIP_DEFLATED) as archive:
        for path in sorted(skill_dir.rglob("*")):
            if path.is_file():
                archive.write(path, Path(skill_dir.name) / path.relative_to(skill_dir))
    return out


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
    parser.add_argument(
        "client",
        choices=("claude-code", "claude-desktop", "codex", "mcp-json", "skill-zip"),
    )
    parser.add_argument("--key", type=int, default=0, help="tester key, 0 to 5")
    parser.add_argument("--log", type=Path, default=REPO / "deckhand-calls.log")
    parser.add_argument("--out", type=Path, help="file to write (mcp-json, skill-zip)")
    args = parser.parse_args(argv)
    if not 0 <= args.key <= 5:
        parser.error("--key must be 0 to 5")

    if args.client == "skill-zip":
        out = args.out or REPO / "dist" / "deckhand-tools-skill.zip"
        print(build_skill_zip(out.resolve()))
        return 0

    python = venv_python()
    if not python.is_file():
        print(
            f"warning: {python} does not exist yet; run `uv sync` first",
            file=sys.stderr,
        )
    env = server_env(args.key, args.log.resolve())
    if args.client == "mcp-json":
        text = json.dumps(mcp_json(python, env), indent=2) + "\n"
        if args.out:
            args.out.write_text(text, encoding="utf-8")
            print(args.out.resolve())
        else:
            print(text, end="")
        return 0
    render = {
        "claude-code": claude_code_text,
        "claude-desktop": claude_desktop_text,
        "codex": codex_text,
    }[args.client]
    print(render(python, env), end="")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
