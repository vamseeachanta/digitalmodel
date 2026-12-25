"""MSSQL ODBC connection strings quote every configured value (#620).

A ';' or '}' in a user name or password used to end the value and add
attributes of its own (for example ``Trusted_Connection=yes``).

The strings are read back the way SQLAlchemy hands them to pyodbc
(``make_url`` and then the dialect's ``create_connect_args``), which decodes
``odbc_connect`` twice. A test that decodes once misses ``%7D`` and ``+``
(after-merge read of #7139).
"""

import datetime
import sys
import types

import numpy as np
import pytest
import sqlalchemy
from sqlalchemy.dialects.mssql.pyodbc import MSDialect_pyodbc
from sqlalchemy.engine import make_url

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

    class _Engine:
        def connect(self):
            return object()

    def create_engine(url, **kwargs):
        urls.append(url)
        return _Engine()

    # The classes import create_engine from sqlalchemy at call time.
    monkeypatch.setattr(sqlalchemy, "create_engine", create_engine)
    return urls


def driver_text(url):
    """The connection string pyodbc receives for ``url`` under SQLAlchemy."""
    args, kwargs = MSDialect_pyodbc().create_connect_args(make_url(url))
    assert len(args) == 1 and not kwargs
    return args[0]


def _odbc_from_url(url):
    return parse_odbc(driver_text(url))


HOSTILE = "p;Trusted_Connection=yes;x}y{z"

# Values that a single decode reads correctly but SQLAlchemy's double decode
# changed: '%7D' became '}' after the braces were doubled, '+' became ' '.
PERCENT_HOSTILE = [
    "x%7D;Trusted_Connection=yes;y=",
    "x%3BTrusted_Connection=yes",
    "a+b",
    "100%25",
    "100%",
    "x%257D",
    "ab}",
]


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


@pytest.mark.parametrize("password", PERCENT_HOSTILE)
def test_mssql_odbc_url_survives_sqlalchemy_double_decode(password):
    from digitalmodel.infrastructure.utils.odbc import (
        mssql_odbc_url, odbc_connection_string as build)

    attributes = [("Driver", "SQL Server"), ("Server", "s"),
                  ("Database", "d"), ("Uid", "u"), ("Pwd", password)]
    url = mssql_odbc_url(attributes)
    assert driver_text(url) == build(attributes)
    # A URL object rendered and read again gives the same string.
    again = make_url(url).render_as_string(hide_password=False)
    assert driver_text(again) == build(attributes)
    assert dict(_odbc_from_url(url))["Pwd"] == password


@DATABASES
@pytest.mark.parametrize("password", PERCENT_HOSTILE)
def test_database_classes_send_percent_password_exactly(captured_urls, Database,
                                                        password):
    db = make(Database, {"server_type": "mssql", "server": "s",
                         "database": "d", "user": "u", "password": password})
    db.enable_connection_and_cursor()

    assert db.conn is not None
    pairs = _odbc_from_url(captured_urls[0])
    assert [k for k, _ in pairs] == ["Driver", "Server", "Database", "Uid",
                                     "Pwd", "MultiSubnetFailover"]
    assert dict(pairs)["Pwd"] == password


@pytest.mark.parametrize("password", PERCENT_HOSTILE)
def test_database_manager_sends_percent_password_exactly(password):
    from digitalmodel.infrastructure.persistence.database_manager import (
        DatabaseManager,
    )

    manager = DatabaseManager.__new__(DatabaseManager)
    url = manager._build_mssql_string(
        {"server": "s", "database": "d", "user": "u", "password": password})
    pairs = _odbc_from_url(url)
    assert [k for k, _ in pairs] == ["Driver", "Server", "Database", "Uid",
                                     "Pwd", "MultiSubnetFailover"]
    assert dict(pairs)["Pwd"] == password
    assert dict(pairs)["Driver"] == "ODBC Driver 13 for SQL Server"


def test_database_manager_missing_credentials_use_trusted_string():
    from digitalmodel.infrastructure.persistence.database_manager import (
        DatabaseManager,
    )

    manager = DatabaseManager.__new__(DatabaseManager)
    assert _odbc_from_url(manager._build_mssql_string({})) == [
        ("Driver", "SQL Server"), ("Server", "localhost"),
        ("Database", "master"), ("Trusted_Connection", "yes")]


@pytest.mark.parametrize("bad", [
    np.timedelta64(5), np.datetime64("2026-01-01"), np.int64(7),
    np.float64("nan"), np.ma.masked, datetime.timedelta(days=1),
    datetime.datetime(2026, 1, 1), np.array(["x"]),
], ids=repr)
def test_mssql_odbc_url_refuses_non_text(bad):
    from digitalmodel.infrastructure.utils.odbc import mssql_odbc_url

    with pytest.raises(ValueError):
        mssql_odbc_url([("Pwd", bad)])
