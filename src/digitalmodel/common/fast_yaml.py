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
from bisect import bisect_left
from functools import lru_cache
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


@lru_cache(maxsize=None)
def _c_twin(loader: type) -> type:
    """libyaml's parser with the constructors and resolvers of a Python safe loader."""
    if loader is yaml.SafeLoader:
        return _C_LOADER
    names = ("yaml_constructors", "yaml_multi_constructors", "yaml_implicit_resolvers", "yaml_path_resolvers")
    return type(f"C{loader.__name__}", (_C_LOADER,), {name: getattr(loader, name) for name in names})


def _flow_holds(node: yaml.Node | None, spots: list[int]) -> bool:
    """True when a flow collection under ``node`` spans one of the sorted positions."""
    stack, seen = [node], set()
    while stack:
        node = stack.pop()
        if not isinstance(node, yaml.CollectionNode) or id(node) in seen:
            continue
        seen.add(id(node))  # an anchor may hold its own alias
        first = bisect_left(spots, node.start_mark.index)
        if node.flow_style:
            if first < len(spots) and spots[first] < node.end_mark.index:
                return True
        elif isinstance(node, yaml.MappingNode):
            for pair in node.value:
                stack.extend(pair)
        else:
            stack.extend(node.value)
    return False


def _libyaml_documents(text: str, loader: type) -> list[Any] | None:
    """The documents of a text whose only doubtful form is "?", or None.

    The parsers read "?" differently only inside a flow collection. They agree up
    to the first such place, so libyaml opens that collection where the Python
    parser does, and its span shows the "?". A comment or a quoted text with a
    bracket, as in OrcaFlex scripts, then no longer needs the Python parser.
    """
    if _C_LOADER is None or not isinstance(text, str) or _PARSERS_MAY_DIFFER.search(text):
        return None
    spots = [match.start() for match in re.finditer(r"\?", text)]
    reader = _c_twin(loader)(text)
    documents = []
    try:
        while reader.check_node():
            node = reader.get_node()
            if _flow_holds(node, spots):
                return None
            documents.append(reader.construct_document(node))
    finally:
        reader.dispose()
    return documents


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


def safe_load(stream: str | bytes | IO, loader: type = yaml.SafeLoader) -> Any:
    """Return what ``yaml.safe_load(stream)`` returns, or raise what it raises.

    ``loader`` may be a subclass of ``yaml.SafeLoader`` that only adds constructors
    or resolvers; the result is then that of ``yaml.load(stream, Loader=loader)``.
    """
    if isinstance(stream, (str, bytes)):
        text = stream
    else:
        start = stream.tell()
        text = stream.read()
    if _uses_libyaml(text):
        try:
            return yaml.load(text, Loader=_c_twin(loader))  # nosec B506 - CSafeLoader
        except yaml.YAMLError:
            pass  # the Python parser decides, with its own message
    else:
        try:
            documents = _libyaml_documents(text, loader)
            if documents is not None and len(documents) < 2:
                return documents[0] if documents else None
        except yaml.YAMLError:
            pass
    if text is not stream:
        stream.seek(start)  # keeps the file name in the error message
    if loader is yaml.SafeLoader:
        return yaml.safe_load(stream)
    return yaml.load(stream, Loader=loader)  # nosec B506 - a SafeLoader subclass


def safe_load_all(text: str | bytes, loader: type = yaml.SafeLoader) -> list[Any]:
    """Return ``list(yaml.safe_load_all(text))``, or raise what it raises.

    ``loader`` is as for :func:`safe_load`.
    """
    if _uses_libyaml(text):
        try:
            return list(yaml.load_all(text, Loader=_c_twin(loader)))  # nosec B506 - CSafeLoader
        except yaml.YAMLError:
            pass  # the Python parser decides, with its own message
    else:
        try:
            documents = _libyaml_documents(text, loader)
            if documents is not None:
                return documents
        except yaml.YAMLError:
            pass
    if loader is yaml.SafeLoader:
        return list(yaml.safe_load_all(text))
    return list(yaml.load_all(text, Loader=loader))  # nosec B506 - a SafeLoader subclass
