"""The two database_legacy copies locate their SQL scripts under
data_manager/data/<server_type>/definitions/functions. The path was built
with Windows separators inside single components ('data_manager\\data',
'definitions\\functions'), so on POSIX the lookup asked for a file whose
name holds literal backslashes and always printed "Not a valid filename".
Each segment must be its own os.path.join argument.
"""

import ast
import importlib
import os
import posixpath
import warnings
from pathlib import Path

import pytest

SRC = Path(__file__).resolve().parents[2] / "src" / "digitalmodel" / "infrastructure"
FILES = [
    SRC / "core" / "database_legacy.py",
    SRC / "persistence" / "database_legacy.py",
]
MODULES = [
    "digitalmodel.infrastructure.core.database_legacy",
    "digitalmodel.infrastructure.persistence.database_legacy",
]


def _join_literals_with_backslash(path: Path) -> list[tuple[int, str]]:
    with warnings.catch_warnings():
        warnings.simplefilter("ignore", SyntaxWarning)
        warnings.simplefilter("ignore", DeprecationWarning)
        tree = ast.parse(path.read_bytes(), str(path))
    hits = []
    for node in ast.walk(tree):
        if (
            isinstance(node, ast.Call)
            and isinstance(node.func, ast.Attribute)
            and node.func.attr == "join"
            and ast.unparse(node.func.value) == "os.path"
        ):
            for arg in node.args:
                if isinstance(arg, ast.Constant) and isinstance(arg.value, str):
                    if "\\" in arg.value:
                        hits.append((node.lineno, arg.value))
    return hits


@pytest.mark.parametrize("path", FILES, ids=lambda p: p.parent.name)
def test_no_os_path_join_argument_holds_a_backslash(path):
    assert _join_literals_with_backslash(path) == []


@pytest.mark.parametrize("modname", MODULES)
def test_sql_script_path_is_portable(modname, monkeypatch):
    with warnings.catch_warnings():
        warnings.simplefilter("ignore", SyntaxWarning)
        warnings.simplefilter("ignore", DeprecationWarning)
        try:
            mod = importlib.import_module(modname)
        except Exception as exc:  # noqa: BLE001
            pytest.skip(f"{modname} does not import here: {exc}")
    db = object.__new__(mod.Database)
    db.server_type = "mssql"
    db.analysis = {}
    seen = []
    # Emulate a POSIX host: join with '/' and record the requested file.
    monkeypatch.setattr(os.path, "join", posixpath.join)
    monkeypatch.setattr(os.path, "isfile", lambda p: seen.append(p) or False)
    db.get_db_version()
    assert seen == ["data_manager/data/mssql/definitions/functions/sql_version.sql"]
