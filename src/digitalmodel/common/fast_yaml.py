"""Safe YAML reading through libyaml, with the results of ``yaml.safe_load``.

PyYAML's pure-Python parser is several times slower than its libyaml binding,
but the two disagree on a few forms: a byte-order mark inside the text, some
tabs, ``?`` inside a flow collection, a bare ``!``, and ``#`` directly after a
block header or a ``%YAML`` directive. Text that may hold one of these, and text
libyaml rejects, goes to the Python parser, so the data, the accepted input and
the error messages do not change.

Not for dumping: the two emitters format some values differently.
"""

from __future__ import annotations

import re
from typing import IO, Any

import yaml

_C_LOADER = getattr(yaml, "CSafeLoader", None)


# Text with a match goes to the Python parser, whatever the context. The
# form "! 'text'" is common in OrcaFlex files and safe.
_FORMS = r"""[\t\x00?]|!(?! ['"])|[|>][-+0-9]*#|%TAG|%YAML[^\n]*#"""
_PARSERS_MAY_DIFFER = re.compile(_FORMS + "|\ufeff")
_PARSERS_MAY_DIFFER_BYTES = re.compile(_FORMS.encode() + b"|\xef\xbb\xbf")


def _uses_libyaml(text: str | bytes) -> bool:
    if _C_LOADER is None:
        return False
    pattern = _PARSERS_MAY_DIFFER_BYTES if isinstance(text, bytes) else _PARSERS_MAY_DIFFER
    return pattern.search(text) is None


def safe_load(stream: str | bytes | IO) -> Any:
    """Return what ``yaml.safe_load(stream)`` returns, or raise what it raises."""
    if isinstance(stream, (str, bytes)):
        text = stream
    else:
        start = stream.tell()
        text = stream.read()
    if _uses_libyaml(text):
        try:
            return yaml.load(text, Loader=_C_LOADER)  # nosec B506 - CSafeLoader
        except yaml.YAMLError:
            pass  # the Python parser decides, with its own message
    if text is not stream:
        stream.seek(start)  # keeps the file name in the error message
    return yaml.safe_load(stream)
