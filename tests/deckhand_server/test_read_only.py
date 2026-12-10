"""The server has no way to write, run a command or open a connection.

Two checks: the source of the package uses none of the calls that would do so,
and running every tool raises none of Python's audit events for them.
"""

from __future__ import annotations

import ast
import sys
from pathlib import Path

import pytest

import digitalmodel.deckhand_server as package
from digitalmodel.deckhand_server.bsee import load_table
from digitalmodel.deckhand_server.tools import TOOLS

SOURCES = sorted(Path(package.__file__).parent.rglob("*.py"))

FORBIDDEN_MODULES = {
    "ctypes", "ftplib", "http", "httpx", "importlib", "multiprocessing", "pickle",
    "pty", "requests", "shutil", "smtplib", "socket", "subprocess", "tempfile",
    "urllib", "webbrowser",
}  # fmt: skip
FORBIDDEN_CALLS = {
    "__import__", "chmod", "eval", "exec", "execv", "makedirs", "mkdir",
    "open", "popen", "remove", "rename", "rmdir", "rmtree", "spawnv",
    "startfile", "symlink_to", "system", "touch", "unlink", "write_bytes", "write_text",
}  # fmt: skip


@pytest.mark.parametrize("path", SOURCES, ids=lambda path: path.name)
def test_source_has_no_write_shell_or_network_call(path):
    for node in ast.walk(ast.parse(path.read_text(encoding="utf-8"))):
        if isinstance(node, ast.Import):
            modules = {alias.name.split(".")[0] for alias in node.names}
        elif isinstance(node, ast.ImportFrom):
            modules = {(node.module or "").split(".")[0]}
        else:
            modules = set()
        assert not modules & FORBIDDEN_MODULES, f"line {node.lineno}"
        if isinstance(node, ast.Call):
            name = getattr(node.func, "attr", getattr(node.func, "id", None))
            assert name not in FORBIDDEN_CALLS, f"line {node.lineno}: {name}"


_WATCHED = ("open", "os.", "shutil.", "socket.", "subprocess.", "tempfile.", "winreg.")
_recording: list[str] | None = None


def _audit(event: str, _args: tuple) -> None:
    if _recording is not None and event.startswith(_WATCHED):
        _recording.append(event)


@pytest.fixture(scope="module")
def audited():
    """An audit hook cannot be removed, so it only records while switched on."""
    sys.addaudithook(_audit)

    def record(function, *args) -> list[str]:
        global _recording
        _recording = []
        try:
            function(*args)
            return _recording
        finally:
            _recording = None

    return record


def test_audit_hook_sees_a_file_being_opened(audited, tmp_path):
    assert "open" in audited((tmp_path / "x").write_text, "x")


@pytest.mark.parametrize("spec", TOOLS, ids=lambda spec: spec.name)
def test_running_a_tool_touches_no_file_process_or_socket(spec, audited, valid_calls):
    load_table()  # read once at server start
    data = spec.input_model.model_validate(valid_calls[spec.name])
    assert audited(spec.compute, data) == []
