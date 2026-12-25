"""MSSQL ODBC connection strings quote every configured value (#620).

A ';' or '}' in a user name or password used to end the value and add
attributes of its own (for example ``Trusted_Connection=yes``).
"""

import sys
import types
from urllib.parse import unquote_plus

import numpy as np
import pytest

import importlib

from digitalmodel.asset_integrity.common.database import Database as AIDatabase
from digitalmodel.infrastructure.persistence.database_legacy import (
    Database as LegacyDatabase,
)
from digitalmodel.infrastructure.utils.database import Database as UtilsDatabase

# The three Database classes that build the same MSSQL strings.
DATABASES = pytest.mark.parametrize(
    "Database", [AIDatabase, LegacyDatabase, UtilsDatabase],
    ids=["asset_integrity", "persistence_legacy", "utils"])


def make(Database, properties):
    # The two infrastructure copies import a missing ``common.data`` in
    # __init__, so set the properties without it.
    db = Database.__new__(Database)
    db.init_assign_db_properties(properties)
    return db


def odbc_connection_string(pairs):
    # Looked up at call time so the unfixed code fails per test, not on import.
    return importlib.import_module(
        "digitalmodel.infrastructure.utils.odbc").odbc_connection_string(pairs)


def parse_odbc(text):
    """Split an ODBC connection string into (key, value) pairs.

    Follows the ODBC rule: a value that starts with '{' runs to the matching
    '}', and '}}' inside it stands for one '}'.
    """
    pairs = []
    i = 0
    while i < len(text):
        eq = text.index("=", i)
        key = text[i:eq]
        i = eq + 1
        if i < len(text) and text[i] == "{":
            i += 1
            value = []
            while True:
                if text[i] == "}":
                    if i + 1 < len(text) and text[i + 1] == "}":
                        value.append("}")
                        i += 2
                        continue
                    i += 1
                    break
                value.append(text[i])
                i += 1
            value = "".join(value)
        else:
            end = text.find(";", i)
            end = len(text) if end == -1 else end
            value = text[i:end]
            i = end
        pairs.append((key, value))
        if i < len(text) and text[i] == ";":
            i += 1
    return pairs


@pytest.fixture
def captured_urls(monkeypatch):
    urls = []
    fake = types.ModuleType("sqlalchemy")

    class _Engine:
        def connect(self):
            return object()

    def create_engine(url, **kwargs):
        urls.append(url)
        return _Engine()

    fake.create_engine = create_engine
    monkeypatch.setitem(sys.modules, "sqlalchemy", fake)
    return urls


def _odbc_from_url(url):
    prefix = "mssql+pyodbc:///?odbc_connect="
    assert url.startswith(prefix)
    return parse_odbc(unquote_plus(url[len(prefix):]))


HOSTILE = "p;Trusted_Connection=yes;x}y{z"


@DATABASES
def test_password_with_semicolon_and_brace_stays_one_value(captured_urls, Database):
    db = make(Database, {
        "server_type": "mssql",
        "server": "srv;Encrypt=no",
        "database": "db}name",
        "user": "u;ser",
        "password": HOSTILE,
    })
    db.enable_connection_and_cursor()

    assert db.conn is not None
    pairs = _odbc_from_url(captured_urls[0])
    keys = [k for k, _ in pairs]
    assert keys == ["Driver", "Server", "Database", "Uid", "Pwd",
                    "MultiSubnetFailover"]
    values = dict(pairs)
    assert values["Pwd"] == HOSTILE
    assert values["Uid"] == "u;ser"
    assert values["Server"] == "srv;Encrypt=no"
    assert values["Database"] == "db}name"


@DATABASES
def test_trusted_connection_quotes_server_and_database(captured_urls, monkeypatch,
                                                       Database):
    monkeypatch.setitem(sys.modules, "pyodbc", types.ModuleType("pyodbc"))
    db = make(Database, {"server_type": "mssql", "server": "a;Uid=sa",
                   "database": "d"})
    db.enable_connection_and_cursor()

    pairs = _odbc_from_url(captured_urls[0])
    assert [k for k, _ in pairs] == ["Driver", "Server", "Database",
                                     "Trusted_Connection"]
    assert dict(pairs)["Server"] == "a;Uid=sa"


def test_plain_values_round_trip():
    text = odbc_connection_string(
        [("Driver", "SQL Server"), ("Uid", "user"), ("Pwd", "")])
    assert parse_odbc(text) == [("Driver", "SQL Server"), ("Uid", "user"),
                                ("Pwd", "")]


@pytest.mark.parametrize("bad", [
    None, True, np.bool_(True), np.int32(3), 3, float("nan"), 1.5,
    complex(1, 2), b"bytes", "nul\x00char",
])
def test_refuses_non_text_values(bad):
    with pytest.raises(ValueError):
        odbc_connection_string([("Pwd", bad)])


def test_refuses_bad_keys():
    with pytest.raises(ValueError):
        odbc_connection_string([("Pwd;Uid", "x")])
    with pytest.raises(ValueError):
        odbc_connection_string([("", "x")])


@DATABASES
def test_nul_in_password_is_reported_not_connected(captured_urls, Database):
    db = make(Database, {"server_type": "mssql", "server": "s", "database": "d",
                   "user": "u", "password": "a\x00b"})
    db.enable_connection_and_cursor()  # caught inside, as other failures are
    assert db.conn is None
    assert captured_urls == []


def test_database_manager_mssql_string_quotes_credentials():
    pytest.importorskip("sqlalchemy")  # a core dependency; always present in CI
    from digitalmodel.infrastructure.persistence.database_manager import (
        DatabaseManager,
    )

    manager = DatabaseManager.__new__(DatabaseManager)
    url = manager._build_mssql_string(
        {"server": "s", "database": "d", "user": "u", "password": HOSTILE})
    pairs = _odbc_from_url(url)
    assert [k for k, _ in pairs] == ["Driver", "Server", "Database", "Uid",
                                     "Pwd", "MultiSubnetFailover"]
    assert dict(pairs)["Pwd"] == HOSTILE

    trusted = _odbc_from_url(manager._build_mssql_string(
        {"server": "a;Uid=sa", "database": "d"}))
    assert [k for k, _ in trusted] == ["Driver", "Server", "Database",
                                       "Trusted_Connection"]
