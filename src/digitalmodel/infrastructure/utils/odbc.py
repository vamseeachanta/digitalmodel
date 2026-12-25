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
