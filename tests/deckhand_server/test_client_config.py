"""The client snippets of scripts/deckhand/client_config.py are well formed."""

from __future__ import annotations

import importlib.util
import json
import tomllib
import zipfile
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
_spec = importlib.util.spec_from_file_location(
    "deckhand_client_config", REPO / "scripts/deckhand/client_config.py"
)
config = importlib.util.module_from_spec(_spec)
_spec.loader.exec_module(config)

PYTHON = Path(r"C:\work\digital model\.venv\Scripts\python.exe")
ENV = config.server_env(3, Path(r"C:\work\digital model\deckhand-calls.log"))


def test_mcp_json_starts_this_module_over_stdio():
    server = config.mcp_json(PYTHON, ENV)["mcpServers"]["deckhand-tools"]
    assert server["type"] == "stdio"
    assert server["command"] == str(PYTHON)
    assert server["args"] == ["-m", "digitalmodel.deckhand_server"]
    assert server["env"]["DECKHAND_TESTER_KEY"] == "3"
    assert "url" not in server  # no address: nothing listens on a port


def test_codex_table_is_valid_toml_with_windows_paths_intact():
    table = tomllib.loads(config.codex_toml(PYTHON, ENV))["mcp_servers"]
    server = table["deckhand-tools"]
    assert server["command"] == str(PYTHON)
    assert server["args"] == ["-m", "digitalmodel.deckhand_server"]
    assert server["env"] == ENV
    assert server["startup_timeout_sec"] >= 30


def test_desktop_block_is_json_without_the_type_key():
    text = config.claude_desktop_text(PYTHON, ENV)
    block = json.loads(text[text.index("{") : text.rindex("}") + 1])
    assert set(block["mcpServers"]["deckhand-tools"]) == {"command", "args", "env"}


def test_claude_code_command_quotes_paths_with_spaces():
    text = config.claude_code_text(PYTHON, ENV)
    assert f'-- "{PYTHON}" -m digitalmodel.deckhand_server' in text


def test_skill_zip_has_the_folder_at_the_top(tmp_path):
    out = config.build_skill_zip(tmp_path / "skill.zip")
    with zipfile.ZipFile(out) as archive:
        assert archive.namelist() == ["deckhand-tools/SKILL.md"]
