"""ODBC connection strings that quote every value (#620)."""


def odbc_connection_string(attributes):
    """Join (key, value) pairs into an ODBC connection string.

    Every value is wrapped in braces and each '}' in it is doubled, the ODBC
    rule for a value that holds ';', '{' or '}'. So a user name or password
    cannot end its own value and add attributes. Keys are plain names
    (letters, digits, space, '_' and '-'). A value must be ``str`` without a
    NUL character; anything else (None, bool, NumPy and Python numbers,
    bytes) raises ValueError.
    """
    parts = []
    for key, value in attributes:
        if (not isinstance(key, str) or not key
                or not all(c.isalnum() or c in " _-" for c in key)):
            raise ValueError(f"ODBC key must be a plain name, got {key!r}")
        if not isinstance(value, str):
            raise ValueError(
                f"ODBC value for {key} must be text, got {type(value).__name__}")
        if "\x00" in value:
            raise ValueError(f"ODBC value for {key} contains a NUL character")
        parts.append(key + "={" + value.replace("}", "}}") + "};")
    return "".join(parts)


def mssql_odbc_url(attributes):
    """Return a SQLAlchemy ``mssql+pyodbc`` URL that hands the driver the
    string ``odbc_connection_string(attributes)`` exactly.

    SQLAlchemy 2 decodes ``odbc_connect`` twice: ``make_url`` decodes the
    query once and the pyodbc connector runs ``unquote_plus`` again. A URL
    written as ``"...?odbc_connect=" + quote_plus(text)`` therefore turned a
    ``%7D`` in a password into a bare ``}`` after the braces were doubled,
    which ended the value and added attributes, and turned ``+`` into a
    space. ``URL.create`` encodes the query value once more, so after both
    decodes the connector gets ``quote_plus(text)`` back as ``text``.

    The accepted input is the same as for ``odbc_connection_string``: text
    values only, so any other value raises ValueError. ``digitalmodel.common.validate``
    checks only numbers, so it has no check that fits these text values.
    """
    from urllib.parse import quote_plus

    from sqlalchemy.engine import URL

    text = odbc_connection_string(attributes)
    url = URL.create("mssql+pyodbc", query={"odbc_connect": quote_plus(text)})
    return url.render_as_string(hide_password=False)
