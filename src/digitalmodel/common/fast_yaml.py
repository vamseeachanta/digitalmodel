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
_FORMS = r"""[\t\x00]|!(?! ['"])|[|>][-+0-9]*#|%TAG|%YAML[^\n]*#"""
_PARSERS_MAY_DIFFER = re.compile(_FORMS + "|\ufeff")
_PARSERS_MAY_DIFFER_BYTES = re.compile(_FORMS.encode() + b"|\xef\xbb\xbf")

# OrcaFlex writes long keys as "? key" at the start of a line. That is safe unless
# a flow collection is still open there, so every line with a bracket must then be
# one closed, flat, unquoted list. Any other "?" is a match.
_QUESTION = r"""[^ \n] *\?|\?(?! )|^(?![^][{}"'#\n]*\[[^][{}"'#\n]*\] *$)[^][{}\n]*[][{}]"""
_QUESTION_MAY_DIFFER = re.compile(_QUESTION, re.MULTILINE)
_QUESTION_MAY_DIFFER_BYTES = re.compile(_QUESTION.encode(), re.MULTILINE)


def _uses_libyaml(text: str | bytes) -> bool:
    if _C_LOADER is None:
        return False
    if isinstance(text, bytes):
        forms, question, has_question = _PARSERS_MAY_DIFFER_BYTES, _QUESTION_MAY_DIFFER_BYTES, b"?" in text
    else:
        forms, question, has_question = _PARSERS_MAY_DIFFER, _QUESTION_MAY_DIFFER, "?" in text
    return forms.search(text) is None and not (has_question and question.search(text))


def compose_all(text: str | bytes) -> list[yaml.Node | None]:
    """Return the nodes of ``list(yaml.compose_all(text, yaml.SafeLoader))``.

    Tags and values are the same. The node positions may not be: libyaml gives no
    source buffer, so do not use this to quote a line.
    """
    if _uses_libyaml(text):
        try:
            return list(yaml.compose_all(text, Loader=_C_LOADER))
        except yaml.YAMLError:
            pass  # the Python parser decides, with its own message
    return list(yaml.compose_all(text, Loader=yaml.SafeLoader))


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


def safe_load_all(text: str | bytes) -> list[Any]:
    """Return ``list(yaml.safe_load_all(text))``, or raise what it raises."""
    if _uses_libyaml(text):
        try:
            return list(yaml.load_all(text, Loader=_C_LOADER))  # nosec B506 - CSafeLoader
        except yaml.YAMLError:
            pass  # the Python parser decides, with its own message
    return list(yaml.safe_load_all(text))
